//! The scheduler: the tasks of a run, which take turns on the VM's thread.
//!
//! A task is a green thread, a call stack of its own: its frames and their
//! registers. The running task's are kept in [`Vm::regs`](super::Vm) and
//! [`Vm::frames`](super::Vm), so the interpreter loop reads them directly,
//! and are lent to the scheduler when it switches tasks; the other tasks
//! keep theirs here. A switch swaps the vectors, which moves no values.
//! Natives never call back into Aja, so the Rust stack holds no Aja state
//! and a switch can happen between any two instructions.
//!
//! The interpreter offers a switch at each safepoint: after a call, and
//! after a jump back to the start of a loop. Every loop and every recursion
//! passes one, so a task that never blocks still lets the others run. A
//! task's turn lasts [`SLICE`] safepoints, as Erlang counts reductions.
//! Tasks take turns in the order they became ready, so a run goes the same
//! way every time.
//!
//! A task can also wait: for another task to finish (`Task::join`), or for
//! the tasks of a scope to (the end of `task::scope`). The intrinsic that
//! waits leaves the task's `ip` on its call, so once the task is woken the
//! call runs again and finds what it was waiting for.
//!
//! Or a task can sleep (the built-in `sleep`) until a time. The scheduler wakes
//! the tasks whose time has come whenever it picks the next task to run,
//! and when none can run it puts the VM's thread to sleep until the next
//! one is due.
//!
//! For tests, a scheduler can instead [`explore`](Scheduler::explore) a
//! schedule chosen by a seed, as Probabilistic Concurrency Testing does
//! (Burckhardt, Kothari, Musuvathi, Nagarakatte, ASPLOS 2010): every task
//! gets a random priority, the runnable task with the highest runs, at
//! every safepoint, and at a few steps chosen at random the running task's
//! priority drops below every other's. A bug that needs `d` events to
//! happen in a certain order is found by one such schedule with a
//! probability of at least 1 / (n k^(d-1)), for `n` tasks and `k` steps,
//! where running tasks in turn may never find it. Time is then the
//! scheduler's own: it passes a little with each step, and jumps to the
//! next sleeper's wake-up when no task can run, so a run depends on its
//! seed alone, however it sleeps.
//!
//! PCT assumes that every task finishes on its own. An Aja task may
//! instead run until another one cancels it, which a task of lower
//! priority would never get to do, so a task that keeps others waiting
//! for a thousand steps drops below the tasks with random priorities
//! (though above those whose priority a chosen step dropped).
//!
//! A native program runs tasks on several threads, its workers, which
//! share one scheduler under a lock. Each one [`pick`](Scheduler::pick)s a
//! task, runs it for a turn, and puts it back: in the queue
//! ([`requeue`](Scheduler::requeue)), waiting
//! ([`park`](Scheduler::park)), or finished
//! ([`retire`](Scheduler::retire)). The running task, which the
//! scheduler's functions act on, is that of the worker holding the lock,
//! which sets it when it takes the lock.
//!
//! With several workers, a task that a running task wakes or spawns goes
//! in that worker's next slot, as in Go: the worker runs it as soon as
//! its own task waits or its turn ends, so two tasks that hand values back
//! and forth stay on one thread rather than waking another for each. A
//! task the slot held before goes in the queue, for any worker; and an
//! idle worker takes a task from another's slot once it has waited there
//! for [`STEAL_AFTER`].

use std::{
    cmp::Reverse,
    collections::{BinaryHeap, VecDeque},
    sync::Arc,
    time::{Duration, Instant},
};

mod explore;
pub use explore::Schedule;
use explore::{Explore, RunQueue};
mod table;
pub use table::{Cancel, Slot, Table};

use crate::ast::Span;

use super::{
    heap::{Gc, Heap},
    native, net,
    value::Value,
};

/// A task's call stack, however a backend keeps one: the VM's is its
/// registers and frames, and a native program's a machine stack. The
/// running task's is lent to the scheduler when it switches tasks, which
/// leaves an empty one (the default) in its place.
pub trait TaskStack: Default {
    /// Whether the task, which is waiting, waits in deferred code that a
    /// block runs on its way out, so that it mustn't be stopped yet.
    fn waits_in_deferred(&self) -> bool;
}

/// How many safepoints a task's turn lasts.
pub const SLICE: u32 = 2000;

/// How long a task waits in a worker's next slot before an idle worker
/// may take it.
pub const STEAL_AFTER: Duration = Duration::from_micros(20);

/// A task's place in [`Scheduler::tasks`].
pub type TaskId = usize;

/// The functions of `std::task`, and the ones that sleep, which the runtime
/// implements itself.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Intrinsic {
    OpenScope,
    CloseScope,
    Spawn,
    Join,
    // `Scope::cancel`.
    Cancel,
    // `std::channel`: making a channel, sending, receiving, and closing.
    ChannelOpen,
    Send,
    Receive,
    CloseChannel,
    // Whether a task returned rather than being cancelled, once it has
    // finished: `Task::try_join` is written on it.
    Returned,
    // Whether a task has finished, by returning or being cancelled, without
    // waiting: `Task::poll` is written on it.
    Finished,
    // `sleep(ms)`.
    Sleep,
    // `std::native::sleep_nanos(nanos)`, for `std::time`.
    SleepNanos,
    // The TCP functions, for `std::net`.
    Net(net::Op),
}

impl Intrinsic {
    const ALL: [(Intrinsic, &'static str); 13] = [
        (Intrinsic::OpenScope, "std::task::open_scope"),
        (Intrinsic::CloseScope, "std::task::close_scope"),
        (Intrinsic::Spawn, "std::task::Scope::spawn"),
        (Intrinsic::Join, "std::task::Task::join"),
        (Intrinsic::Cancel, "std::task::Scope::cancel"),
        (Intrinsic::Returned, "std::task::returned"),
        (Intrinsic::Finished, "std::task::finished"),
        (Intrinsic::ChannelOpen, "std::channel::open"),
        (Intrinsic::Send, "std::channel::put"),
        (Intrinsic::Receive, "std::channel::take"),
        (Intrinsic::CloseChannel, "std::channel::Sender::close"),
        // The built-in, which sleeps only the task that calls it.
        (Intrinsic::Sleep, "sleep"),
        (Intrinsic::SleepNanos, "std::native::sleep_nanos"),
    ];

    /// The intrinsic declared as the native function `name`, if it is one.
    pub fn named(name: &str) -> Option<Intrinsic> {
        let net = net::Op::ALL.iter().map(|&(op, n)| (Intrinsic::Net(op), n));
        Self::ALL
            .iter()
            .copied()
            .chain(net)
            .find(|(_, n)| *n == name)
            .map(|(i, _)| i)
    }

    pub fn name(self) -> &'static str {
        if let Intrinsic::Net(op) = self {
            return net::Op::ALL.iter().find(|(o, _)| *o == op).unwrap().1;
        }
        Self::ALL.iter().find(|(i, _)| *i == self).unwrap().1
    }
}

/// How a call of an [`Intrinsic`] went.
pub enum Outcome {
    /// It returned this value.
    Value(Value),
    /// The task must wait; the call runs again once it is woken.
    Wait,
    /// It stopped the program with this message.
    Error(String),
}

/// Where the tasks that become runnable go when a native program's
/// workers run them, rather than in the scheduler's queue.
pub trait Ready: Send + Sync {
    /// Give task `id`, just woken or spawned, to worker `worker`, which
    /// holds the scheduler's lock: in its next slot if `next`.
    fn ready(&self, worker: usize, id: TaskId, next: bool);
}

/// Whether there is a task to run after the running one stopped.
pub enum Next {
    /// The next task is running now.
    Switched,
    /// Every task has finished.
    Finished,
    /// Some tasks are waiting, but none can run, so none ever will.
    Deadlock,
}

/// What a waiting task is waiting for, so that only that wakes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Wait {
    /// The `Task` it is joining to finish.
    Join(Gc),
    /// The tasks of the scope it is closing to finish.
    Close(Gc),
    /// The timer it set, by number, to go off.
    Sleep(u64),
    /// A socket to be ready, or a connect to finish.
    Net,
    /// A receiver to take its value from channel `0`, or room in it.
    Send(Gc),
    /// A value to arrive on channel `0`, or it to close.
    Recv(Gc),
}

impl Wait {
    /// What the task is doing, for a deadlock's report.
    fn describe(self) -> &'static str {
        match self {
            Wait::Join(_) => "joining a task",
            Wait::Close(_) => "waiting for the tasks of its scope to finish",
            Wait::Sleep(_) => "sleeping",
            Wait::Net => "waiting on the network",
            Wait::Send(_) => "sending on a channel",
            Wait::Recv(_) => "receiving from a channel",
        }
    }
}

/// What the scheduler keeps of a task under its lock; the rest is in its
/// [`Slot`].
struct Task {
    state: State,
    /// The `Task` that a spawned task's result goes in, and the scope it
    /// was spawned in. `None` for the tasks a run starts with.
    handle: Option<Gc>,
    scope: Option<Gc>,
    /// Where it and the tasks it was spawned from were spawned, outermost
    /// first; empty for the tasks a run starts with.
    origin: Arc<[Span]>,
    /// Its priority, while a schedule is explored: the runnable task with
    /// the highest runs. 0 otherwise.
    priority: u64,
}

enum State {
    /// Running, waiting, or in the run queue for its turn: its slot's
    /// wait word says which.
    Live,
    /// Finished, with the value its function returned. A spawned task's
    /// value goes in its `Task` instead, and its slot is freed.
    Done(Value),
    /// A slot that a new task can use.
    Free,
}

pub struct Scheduler<S> {
    /// Every task of the current run, by id, and their slots.
    tasks: Vec<Task>,
    table: Arc<Table<S>>,
    /// The running task.
    current: TaskId,
    /// The tasks waiting for a turn, in the order they get one.
    run_queue: RunQueue,
    /// The slots of finished spawned tasks, to use for new ones.
    free: Vec<TaskId>,
    /// The sleeping tasks, by when each wakes; earliest first, and those
    /// due at the same time in the order they went to sleep.
    timers: BinaryHeap<Reverse<(Instant, u64, TaskId)>>,
    /// How many timers have been set, to order those due at the same time.
    timers_set: u64,
    /// The sockets, and the tasks waiting on them.
    pub net: net::Net,
    /// End every turn at its first safepoint, to flush out code that
    /// depends on when switches happen. Used by tests.
    pub stress: bool,
    /// The schedule being explored, if one is.
    explore: Option<Explore>,
    /// How many tasks have been spawned in this run.
    spawned: usize,
    /// Whether a worker is waiting on the network.
    polling: bool,
    /// Where the tasks that become runnable go, if workers run them, and
    /// the worker holding the lock, whose running task, if it has one,
    /// gets the tasks it wakes next (see the module's documentation).
    ready_to: Option<Arc<dyn Ready>>,
    worker: usize,
    next: bool,
    /// Each task given a turn, in order.
    #[cfg(any(test, feature = "testing"))]
    pub switches: Vec<TaskId>,
}

impl<S: TaskStack> Scheduler<S> {
    pub fn new() -> Self {
        Scheduler {
            tasks: Vec::new(),
            table: Arc::new(Table::new()),
            current: 0,
            run_queue: RunQueue::Fifo(VecDeque::new()),
            free: Vec::new(),
            timers: BinaryHeap::new(),
            timers_set: 0,
            net: net::Net::new(),
            stress: false,
            explore: None,
            spawned: 0,
            polling: false,
            ready_to: None,
            worker: 0,
            next: false,
            #[cfg(any(test, feature = "testing"))]
            switches: Vec::new(),
        }
    }

    /// Forget every task, to start a new run.
    pub fn clear(&mut self) {
        self.polling = false;
        self.tasks.clear();
        self.table = Arc::new(Table::new());
        self.run_queue.clear();
        self.free.clear();
        self.timers.clear();
        self.net = net::Net::new();
        self.spawned = 0;
        if let Some(explore) = &mut self.explore {
            explore.restart();
        }
    }

    /// From now on, run tasks in the schedule `schedule` chooses, rather
    /// than in turn, with time passing as the scheduler says (see the
    /// module's documentation).
    pub fn explore(&mut self, schedule: Schedule) {
        self.explore = Some(Explore::new(schedule));
        self.run_queue = RunQueue::Priority(BinaryHeap::new());
    }

    /// How many steps the run took, while a schedule is explored: each
    /// safepoint, wait, and finished task is one.
    pub fn steps(&self) -> u64 {
        self.explore.as_ref().map_or(0, |e| e.steps)
    }

    /// How many tasks the run spawned.
    pub fn spawned(&self) -> usize {
        self.spawned
    }

    /// The time now: the system's, or the scheduler's own while a schedule
    /// is explored.
    fn now(&self) -> Instant {
        match &self.explore {
            Some(explore) => explore.now(),
            None => Instant::now(),
        }
    }

    /// The tasks' slots, which workers reach without the lock.
    pub fn table(&self) -> &Arc<Table<S>> {
        &self.table
    }

    fn slot(&self, id: TaskId) -> &Slot<S> {
        self.table.slot(id)
    }

    /// What task `id` waits for, if it waits.
    fn waiting_on(&self, id: TaskId) -> Option<Wait> {
        let slot = self.slot(id);
        // SAFETY: written before its word says it waits, and only by the
        // task, which doesn't run while it waits.
        slot.is_waiting()
            .then(|| unsafe { *slot.waiting_on.get() })
            .flatten()
    }

    /// Task `id`'s stack, which isn't running.
    fn stack(&self, id: TaskId) -> &S {
        // SAFETY: the scheduler has the tasks that aren't running, and
        // changes their stacks only through `&mut self`.
        unsafe { &*self.slot(id).stack.get() }
    }

    /// Count a step of an explored schedule, which is a chance to switch,
    /// and drop the running task's priority if this is one of the steps
    /// chosen to.
    fn step(&mut self) {
        if let Some(explore) = &mut self.explore {
            if let Some(priority) = explore.step() {
                self.tasks[self.current].priority = priority;
            }
        }
    }

    /// Put task `id` in the run queue.
    fn queue(&mut self, id: TaskId) {
        self.run_queue.push(id, self.tasks[id].priority);
    }

    /// Wake the running task once `after` has passed. It still has to
    /// [`wait`](Self::wait).
    pub fn set_timer(&mut self, after: Duration) {
        let at = self.now() + after;
        self.timers_set += 1;
        self.timers
            .push(Reverse((at, self.timers_set, self.current)));
        self.waiting_for(Wait::Sleep(self.timers_set));
    }

    /// The running task starts to wait for `what`. Returns the number of
    /// this wait, by which a channel names it (see [`table`]).
    pub fn waiting_for(&mut self, what: Wait) -> u64 {
        self.table.set_last_waiter(self.current);
        // SAFETY: the running task's worker holds the lock.
        unsafe { self.slot(self.current).start_wait(what) }
    }

    /// Wake task `id` if it is waiting for `what`. A cancelled task stops
    /// waiting early, so a timer or join it was waiting for may come later,
    /// when it is waiting for something else or its slot is another task's.
    pub fn wake_for(&mut self, id: TaskId, what: Wait) -> bool {
        if self.waiting_on(id) != Some(what) {
            return false;
        }
        let n = self.slot(id).number();
        self.wake(id, n, false)
    }

    /// End task `id`'s wait number `n`, if it is still waiting for it, with
    /// what it waited for done for it if `done`; the task, if its stack is
    /// down, goes in the queue. Returns whether it was waiting.
    pub fn wake(&mut self, id: TaskId, n: u64, done: bool) -> bool {
        match self.slot(id).wake(n, done) {
            None => false,
            Some(down) => {
                if down {
                    self.ready(id);
                }
                true
            }
        }
    }

    /// Whether what the running task waited for has just been done for it,
    /// which then counts as over.
    pub fn take_done(&mut self) -> bool {
        self.slot(self.current).take_done()
    }

    /// Stop task `id`, which has been cancelled, waiting for what it waits
    /// for. A channel's record of it is stale once it stops waiting, so a
    /// value it was sending isn't sent.
    fn forget(&mut self, id: TaskId) {
        if self.waiting_on(id) == Some(Wait::Net) {
            self.net.forget(id);
        }
    }

    /// Wake the sleeping tasks whose time has come.
    fn wake_sleepers(&mut self) {
        if self.timers.is_empty() {
            return;
        }
        let now = self.now();
        while let Some(&Reverse((at, _, id))) = self.timers.peek() {
            if at > now {
                break;
            }
            let Reverse((_, n, _)) = self.timers.pop().unwrap();
            if self.waiting_on(id) == Some(Wait::Sleep(n)) {
                let number = self.slot(id).number();
                self.wake(id, number, true);
            }
        }
    }

    /// Wake the tasks whose sockets are ready, waiting up to `timeout`
    /// (forever if `None`) for one to be.
    fn wake_net(&mut self, timeout: Option<Duration>) {
        for id in self.net.poll(timeout) {
            self.wake_for(id, Wait::Net);
        }
    }

    /// Queue the tasks the last network operation woke.
    pub fn wake_net_woken(&mut self) {
        for id in self.net.take_woken() {
            self.wake_for(id, Wait::Net);
        }
    }

    /// Drop the timers at the front that would wake no one: a cancelled
    /// task's timer isn't worth waiting for.
    fn drop_dead_timers(&mut self) {
        while let Some(&Reverse((_, n, id))) = self.timers.peek() {
            if self.waiting_on(id) == Some(Wait::Sleep(n)) {
                break;
            }
            self.timers.pop();
        }
    }

    /// The next task to run, waiting for a sleeping one to wake, or a
    /// socket to be ready, if none can run now. `None` if no task can ever
    /// run.
    fn next_task(&mut self) -> Option<TaskId> {
        loop {
            self.wake_sleepers();
            if let Some(next) = self.run_queue.pop() {
                return Some(next);
            }
            self.drop_dead_timers();
            let now = self.now();
            let until = self
                .timers
                .peek()
                .map(|&Reverse((at, _, _))| at.saturating_duration_since(now));
            if self.net.is_waiting() {
                self.wake_net(until);
                // The time spent waiting passes in an explored schedule
                // too, unless a socket ended the wait early.
                if let (Some(explore), Some(until)) = (&mut self.explore, until) {
                    if self.run_queue.is_empty() {
                        explore.advance(until);
                    }
                }
                continue;
            }
            match &mut self.explore {
                // Nothing can run until the next sleeper wakes, so it is
                // time for it to.
                Some(explore) => explore.advance(until?),
                None => std::thread::sleep(until?),
            }
        }
    }

    /// The running task.
    pub fn current(&self) -> TaskId {
        self.current
    }

    /// Make `id` the running task, as the worker running it takes the lock.
    pub fn set_current(&mut self, id: TaskId) {
        self.current = id;
    }

    /// From now on, give the tasks that become runnable to workers, by
    /// `ready_to`, rather than queueing them here.
    pub fn set_ready(&mut self, ready_to: Arc<dyn Ready>) {
        self.ready_to = Some(ready_to);
    }

    /// Worker `worker` holds the lock: the tasks that become runnable go
    /// to it, and in its next slot if `next`.
    pub fn set_worker(&mut self, worker: usize, next: bool) {
        self.worker = worker;
        self.next = next;
    }

    /// Put task `id`, just woken or spawned, in the queue, or give it to
    /// the worker holding the lock.
    fn ready(&mut self, id: TaskId) {
        match &self.ready_to {
            Some(ready_to) => ready_to.ready(self.worker, id, self.next),
            None => self.queue(id),
        }
    }

    /// Wake the sleepers whose time has come, and the tasks whose sockets
    /// are ready, unless a worker waits on the network and so wakes its
    /// tasks itself. They go to the worker holding the lock, but not in
    /// its next slot.
    pub fn wake_due(&mut self) {
        let next = std::mem::take(&mut self.next);
        self.wake_sleepers();
        if self.net.is_waiting() && !self.polling {
            self.wake_net(Some(Duration::ZERO));
        }
        self.next = next;
    }

    /// How long until the next sleeper wakes, if one sleeps.
    pub fn next_timer(&mut self) -> Option<Duration> {
        self.drop_dead_timers();
        let now = self.now();
        self.timers
            .peek()
            .map(|&Reverse((at, _, _))| at.saturating_duration_since(now))
    }

    /// Whether a task waits on the network.
    pub fn net_waiting(&self) -> bool {
        self.net.is_waiting()
    }

    /// The task that last started to wait, until another finished, for a
    /// deadlock's report.
    pub fn last_waiter(&self) -> Option<TaskId> {
        self.table.last_waiter()
    }

    /// Whether any task waits, so that, with none able to run, none ever
    /// will.
    pub fn deadlocked(&self) -> bool {
        self.any_waiting()
    }

    /// A worker with nothing to run waits on the network, after this,
    /// without the lock; `None` if there is nothing to wait on after all.
    pub fn start_poll(&mut self, timeout: Option<Duration>) -> Option<net::Poll> {
        let poll = self.net.start_poll(timeout)?;
        self.polling = true;
        Some(poll)
    }

    /// Queue the tasks whose sockets are ready, after a worker has waited
    /// on `poll`.
    pub fn end_poll(&mut self, poll: net::Poll) {
        self.polling = false;
        for id in self.net.end_poll(poll) {
            self.wake_for(id, Wait::Net);
        }
    }

    /// Whether a worker is waiting on the network.
    pub fn is_polling(&self) -> bool {
        self.polling
    }

    /// The running task has returned `value` (or stopped, if `None`) from
    /// its outermost frame, so it is done (see [`finish`](Self::finish)).
    pub fn retire(&mut self, value: Option<Value>, heap: &mut Heap, stack: &mut S) {
        self.done(value, heap, stack);
    }

    /// Task `id`, cancelled, has just been put down to wait: wake it, as
    /// [`cancel_scope`](Self::cancel_scope) would have had it been down,
    /// if it still waits for wait `n`.
    pub fn wake_cancelled(&mut self, id: TaskId, n: u64) {
        if self.slot(id).number() == n && self.should_stop_waiting(id) {
            self.forget(id);
            self.wake(id, n, false);
        }
    }

    /// Whether task `id`, cancelled and waiting with its stack down,
    /// stops waiting: unless it waits for the tasks of a scope it opened,
    /// which are stopping too and wake it when they have, or in deferred
    /// code, which runs to its end first.
    fn should_stop_waiting(&self, id: TaskId) -> bool {
        let waiting = self.waiting_on(id);
        self.slot(id).is_parked()
            && waiting.is_some()
            && !matches!(waiting, Some(Wait::Close(_)))
            && !self.slot(id).waits_in_deferred()
    }

    /// The task waiting longest to be told how its wait went, for a
    /// deadlock's report: what it waits for, where it and those it came
    /// from were spawned, and its stack.
    pub fn describe(&self, id: TaskId) -> (&'static str, &[Span], &S) {
        let what = self.waiting_on(id).map_or("waiting", Wait::describe);
        (what, &self.tasks[id].origin[..], self.stack(id))
    }

    /// Whether any task is waiting.
    fn any_waiting(&self) -> bool {
        (0..self.tasks.len())
            .any(|id| matches!(self.tasks[id].state, State::Live) && self.slot(id).is_waiting())
    }

    /// A new task whose call stack is `stack`, set up to call a function
    /// that takes no arguments, in the queue to run. A spawned task has a
    /// `handle` for its result and the `scope` it belongs to.
    pub fn spawn(
        &mut self,
        stack: S,
        handle: Option<Gc>,
        scope: Option<Gc>,
        origin: Arc<[Span]>,
    ) -> TaskId {
        let task = Task {
            state: State::Live,
            handle,
            scope,
            origin,
            priority: self.explore.as_mut().map_or(0, Explore::priority),
        };
        if handle.is_some() {
            self.spawned += 1;
        }
        let id = match self.free.pop() {
            Some(id) => {
                self.tasks[id] = task;
                id
            }
            None => {
                self.tasks.push(task);
                self.tasks.len() - 1
            }
        };
        self.table.make(id);
        let slot = self.table.slot(id);
        // SAFETY: the slot is free, so the scheduler has it.
        unsafe {
            slot.reset();
            *slot.stack.get() = stack;
        }
        self.ready(id);
        id
    }

    /// Start running the first task in the queue, putting its stack in
    /// `stack`, which is empty.
    pub fn start(&mut self, stack: &mut S) {
        let first = self.run_queue.pop().expect("there is a task to run");
        self.current = first;
        self.resume(first, stack);
    }

    /// How many safepoints a turn lasts.
    pub fn slice(&self) -> u32 {
        if self.stress || self.explore.is_some() {
            1
        } else {
            SLICE
        }
    }

    /// End the running task's turn, if another task is waiting for one:
    /// the running task goes to the back of the queue, and the next one's
    /// stack goes in `stack`. In the VM, every frame's `ip` must be up to
    /// date. Returns whether it switched.
    pub fn end_turn(&mut self, stack: &mut S) -> bool {
        self.step();
        if !self.turn_is_wanted() {
            return false;
        }
        // An explored schedule runs the task with the highest priority,
        // which may still be this one, unless it has kept the others
        // waiting too long.
        if let Some(explore) = &mut self.explore {
            if self.run_queue.highest() < Some(self.tasks[self.current].priority) {
                match explore.starving() {
                    Some(priority) => self.tasks[self.current].priority = priority,
                    None => return false,
                }
            }
        }
        let next = self.run_queue.pop().expect("a task wants a turn");
        self.queue(self.current);
        self.switch(next, stack);
        true
    }

    /// Whether another task is waiting for a turn, so that
    /// [`end_turn`](Self::end_turn) would switch to it.
    pub fn turn_is_wanted(&mut self) -> bool {
        // Wake the sleepers whose time has come, and the tasks whose
        // sockets are ready, so they get a turn soon even while other tasks
        // compute without waiting.
        self.wake_due();
        !self.run_queue.is_empty()
    }

    /// Put waiting task `id` back in the run queue.
    /// Where the running task and those it was spawned from were spawned.
    pub fn origin(&self) -> Arc<[Span]> {
        self.tasks[self.current].origin.clone()
    }

    /// Whether the running task has been asked to stop and hasn't started
    /// to. Cheap while no task has been.
    pub fn cancel_requested(&self) -> bool {
        self.table.cancel_requested(self.current)
    }

    /// The running task starts to stop: from now on it runs only its
    /// deferred code, which nothing cancels.
    pub fn start_unwinding(&mut self) {
        self.table.start_unwinding(self.current);
        self.net.forget(self.current);
    }

    /// Cancel scope `s`: each of its tasks, and those in the scopes they
    /// opened, stops at its next safepoint or wait. A task waiting stops
    /// waiting, except one waiting for the tasks of a scope it opened,
    /// which are stopping too and wake it when they have, and one waiting
    /// in deferred code, which runs to its end first.
    pub fn cancel_scope(&mut self, s: Gc, heap: &mut Heap) {
        let mut scopes = vec![s];
        while let Some(s) = scopes.pop() {
            let state = heap.scope(s);
            if state.cancelled {
                continue;
            }
            state.cancelled = true;
            for id in 0..self.tasks.len() {
                let task = &self.tasks[id];
                if task.scope != Some(s)
                    || self.slot(id).cancel() != Cancel::No
                    || matches!(task.state, State::Free | State::Done(_))
                {
                    continue;
                }
                self.table.request_cancel(id);
                // The scopes it opened that still have tasks.
                for other in &self.tasks {
                    if let Some(inner) = other.scope {
                        if heap.scope(inner).owner == id && !scopes.contains(&inner) {
                            scopes.push(inner);
                        }
                    }
                }
                // One still parking is woken by its worker once it is down.
                if self.should_stop_waiting(id) {
                    self.forget(id);
                    let n = self.slot(id).number();
                    self.wake(id, n, false);
                }
            }
        }
    }

    /// Make the running task wait until it is woken, and run the next
    /// task. In the VM, every frame's `ip` must be up to date.
    pub fn wait(&mut self, stack: &mut S) -> Next {
        self.step();
        let waits = stack.waits_in_deferred();
        let slot = self.slot(self.current);
        slot.set_waits_in_deferred(waits);
        let parked = slot.parked();
        debug_assert!(
            parked,
            "nothing wakes a task while it switches away in the VM"
        );
        match self.next_task() {
            Some(next) => {
                self.switch(next, stack);
                Next::Switched
            }
            None => Next::Deadlock,
        }
    }

    /// The running task has returned `value` from its outermost frame, so
    /// it is done: a spawned task's value goes in its `Task`, which wakes
    /// the tasks joining it, and the last task of a scope wakes the task
    /// waiting to end it. Then the next task runs.
    pub fn finish(&mut self, value: Option<Value>, heap: &mut Heap, stack: &mut S) -> Next {
        self.done(value, heap, stack);
        match self.next_task() {
            Some(next) => {
                self.switch(next, stack);
                Next::Switched
            }
            None if self.any_waiting() => Next::Deadlock,
            None => Next::Finished,
        }
    }

    /// The running task is done, as [`finish`](Self::finish) says, and its
    /// stack, in `stack`, is dropped.
    fn done(&mut self, value: Option<Value>, heap: &mut Heap, stack: &mut S) {
        self.step();
        self.table.clear_last_waiter();
        *stack = S::default();
        let task = &mut self.tasks[self.current];
        match task.handle.take() {
            None => {
                task.state =
                    State::Done(value.expect("a task a run starts with can't be cancelled"))
            }
            Some(handle) => {
                task.state = State::Free;
                let scope = task.scope.take().expect("a spawned task has a scope");
                self.free.push(self.current);
                let state = heap.task(handle);
                state.cancelled = value.is_none();
                state.result = value;
                let result = state.result.as_ref().and_then(Value::handle);
                for joiner in std::mem::take(&mut state.joiners) {
                    self.wake_for(joiner, Wait::Join(handle));
                }
                if result.is_some() {
                    heap.remember_write(handle, None, result);
                }
                let state = heap.scope(scope);
                state.live -= 1;
                if state.live == 0 {
                    if let Some(closer) = state.closer.take() {
                        self.wake_for(closer, Wait::Close(scope));
                    }
                }
            }
        }
    }

    /// What each task the run started with returned, once every task has
    /// finished, and forget them.
    pub fn take_results(&mut self) -> Vec<Value> {
        self.run_queue.clear();
        self.free.clear();
        std::mem::take(&mut self.tasks)
            .into_iter()
            .filter_map(|t| match t.state {
                State::Done(v) => Some(v),
                State::Free => None,
                State::Live => unreachable!("every task has finished"),
            })
            .collect()
    }

    /// Each waiting task but the running one: what it waits for, where it
    /// was spawned, and its stack, for a deadlock's report.
    pub fn waiting(&self) -> impl Iterator<Item = (&'static str, &[Span], &S)> {
        self.waiting_but(Some(self.current))
    }

    /// Each waiting task but `but`, as [`waiting`](Self::waiting) gives them.
    pub fn waiting_but(
        &self,
        but: Option<TaskId>,
    ) -> impl Iterator<Item = (&'static str, &[Span], &S)> {
        (0..self.tasks.len())
            .filter(move |&id| {
                Some(id) != but
                    && matches!(self.tasks[id].state, State::Live)
                    && self.slot(id).is_waiting()
            })
            .map(|id| self.describe(id))
    }

    /// What the running task is waiting for, for a deadlock's report.
    pub fn current_wait(&self) -> &'static str {
        self.waiting_on(self.current)
            .map_or("waiting", Wait::describe)
    }

    /// The stack of every task but the running one, for the collector.
    pub fn stacks(&self) -> impl Iterator<Item = &S> {
        (0..self.tasks.len()).map(|id| self.stack(id))
    }

    /// The results of the finished tasks, which the collector keeps.
    pub fn results(&self) -> impl Iterator<Item = &Value> {
        self.tasks.iter().filter_map(|t| match &t.state {
            State::Done(v) => Some(v),
            _ => None,
        })
    }

    /// The `Task` and `Scope` of each spawned task that hasn't finished,
    /// which the collector keeps.
    pub fn held(&self) -> impl Iterator<Item = Gc> + '_ {
        self.tasks
            .iter()
            .flat_map(|t| t.handle.into_iter().chain(t.scope))
    }

    /// Move the running task's stack (from `stack`) and status into its
    /// [`Task`], and run `next` instead.
    fn switch(&mut self, next: TaskId, stack: &mut S) {
        if let Some(explore) = &mut self.explore {
            explore.switched();
        }
        self.put_down(stack);
        self.current = next;
        self.resume(next, stack);
    }

    /// Move the running task's stack (from `stack`) and status into its
    /// [`Task`].
    fn put_down(&mut self, stack: &mut S) {
        let slot = self.table.slot(self.current);
        // SAFETY: the running task's worker holds the lock.
        unsafe {
            std::ptr::swap(slot.stack.get(), stack);
            *slot.status.get() = native::take_status();
        }
    }

    /// Move task `id`'s stack into `stack`, and its status back in place,
    /// to run it.
    fn resume(&mut self, id: TaskId, stack: &mut S) {
        let slot = self.table.slot(id);
        // SAFETY: the task was in the queue, so the scheduler had it.
        unsafe {
            std::ptr::swap(slot.stack.get(), stack);
            native::restore_status(std::mem::take(&mut *slot.status.get()));
        }
        #[cfg(any(test, feature = "testing"))]
        self.switches.push(id);
    }
}

impl<S: TaskStack> Default for Scheduler<S> {
    fn default() -> Self {
        Self::new()
    }
}
