//! The intrinsics: the functions of `std::task`, `std::channel`, and
//! `std::net`, and the ones that sleep, which start, wait for, or wake
//! tasks, and so need the scheduler. Both backends run them through
//! [`call`], each as a [`Host`].

use std::sync::Arc;

use crate::ast::Span;

use super::{
    heap::{Gc, Heap, Table},
    internal_error, native,
    scheduler::{Intrinsic, Outcome, Scheduler, TaskId, TaskStack, Wait},
    value::Value,
};

/// What runs a program: the VM, or a native program's runtime.
pub trait Host {
    type Stack: TaskStack;

    fn parts(&mut self) -> (&mut Heap, &mut Scheduler<Self::Stack>);

    /// Collect garbage if the heap has grown enough to want it. The
    /// intrinsic's arguments are still in their registers, so they stay.
    fn collect_if_wanted(&mut self);

    /// Where in the source the intrinsic is being called.
    fn call_site(&self) -> Span;

    /// The stack of a new task that will call `closure`, which takes no
    /// arguments.
    fn new_stack(&mut self, closure: Gc) -> Self::Stack;

    /// Make what the globals reach old, before the first task is spawned:
    /// every task reads them. Only a native program, whose tasks have heaps
    /// of their own, needs to.
    fn share_globals(&mut self) {}
}

/// Call the intrinsic `f` with `args` for the running task.
pub fn call<H: Host>(host: &mut H, f: Intrinsic, args: &[Value]) -> Outcome {
    let arg = |i: usize| args[i].clone();
    let (heap, scheduler) = host.parts();
    match f {
        Intrinsic::OpenScope => {
            host.collect_if_wanted();
            let (heap, scheduler) = host.parts();
            let owner = scheduler.current();
            Outcome::Value(Value::Scope(heap.alloc_scope(owner)))
        }
        Intrinsic::CloseScope => {
            let Value::Scope(s) = arg(0) else {
                internal_error("Scope", &arg(0));
            };
            let current = scheduler.current();
            let scope = heap.scope(s);
            if scope.live == 0 {
                scope.ended = true;
                Outcome::Value(Value::Void)
            } else {
                scope.closer = Some(current);
                scheduler.waiting_for(Wait::Close(s));
                Outcome::Wait
            }
        }
        Intrinsic::Spawn => {
            let (Value::Scope(s), Value::Fn(f)) = (arg(0), arg(1)) else {
                internal_error("Scope and Fn", &arg(1));
            };
            if heap.scope(s).ended {
                return Outcome::Error(
                    "cannot spawn a task in a scope that has ended: a Scope can only be \
                     used inside the `task::scope` call that made it"
                        .to_string(),
                );
            }
            // What the checker can't see: a function from a parameter,
            // a list, or a call.
            if heap.reaches_cell(&Value::Fn(f)) {
                return Outcome::Error(
                    "cannot spawn this function: it can reach a `var` or a `Buffer` of \
                     the task spawning it, and those belong to one task (give the task \
                     copies of what it needs, made with `let`, or `Buffer::freeze` a \
                     buffer into an `Array`)"
                        .to_string(),
                );
            }
            // The new task sees what the function reaches, and the globals.
            heap.promote(&Value::Fn(f));
            host.share_globals();
            // The scope and the function are still in their registers,
            // so a collection here keeps them.
            host.collect_if_wanted();
            let (heap, _) = host.parts();
            let handle = heap.alloc_task();
            // In a cancelled scope, a task never starts.
            if heap.scope(s).cancelled {
                heap.task(handle).cancelled = true;
                return Outcome::Value(Value::Task(handle));
            }
            heap.scope(s).live += 1;
            let at = host.call_site();
            let stack = host.new_stack(f);
            let (_, scheduler) = host.parts();
            let mut origin = scheduler.origin().to_vec();
            origin.push(at);
            scheduler.spawn(stack, Some(handle), Some(s), Arc::from(origin));
            Outcome::Value(Value::Task(handle))
        }
        Intrinsic::ChannelOpen => {
            let Value::Int(capacity) = arg(0) else {
                internal_error("Int", &arg(0));
            };
            if capacity < 0 {
                return Outcome::Error(format!(
                    "cannot make a channel with capacity {capacity}: it must be 0 or more"
                ));
            }
            host.collect_if_wanted();
            let (heap, _) = host.parts();
            Outcome::Value(Value::Channel(heap.alloc_channel(capacity as usize)))
        }
        Intrinsic::Send | Intrinsic::Receive | Intrinsic::CloseChannel => {
            channel_op(heap, scheduler, f, args)
        }
        Intrinsic::Cancel => {
            let Value::Scope(s) = arg(0) else {
                internal_error("Scope", &arg(0));
            };
            if !heap.scope(s).ended {
                scheduler.cancel_scope(s, heap);
            }
            Outcome::Value(Value::Void)
        }
        Intrinsic::Sleep | Intrinsic::SleepNanos => {
            let Value::Int(n) = arg(0) else {
                internal_error("Int", &arg(0));
            };
            let (unit, duration): (_, fn(u64) -> std::time::Duration) = if f == Intrinsic::Sleep {
                ("milliseconds", std::time::Duration::from_millis)
            } else {
                ("nanoseconds", std::time::Duration::from_nanos)
            };
            if n < 0 {
                return Outcome::Error(format!(
                    "cannot sleep for {n} {unit}: the time must be 0 or more"
                ));
            }
            // The call runs again when the task wakes, and then returns.
            if scheduler.take_done() || n == 0 {
                return Outcome::Value(Value::Void);
            }
            scheduler.set_timer(duration(n as u64));
            Outcome::Wait
        }
        Intrinsic::Net(op) => {
            let args = args[..op.arity()].to_vec();
            let task = scheduler.current();
            let outcome = scheduler.net.call(op, task, heap, &args);
            scheduler.wake_net_woken();
            if let Outcome::Wait = outcome {
                scheduler.waiting_for(Wait::Net);
            }
            outcome
        }
        Intrinsic::Join => {
            let Value::Task(t) = arg(0) else {
                internal_error("Task", &arg(0));
            };
            let current = scheduler.current();
            let task = heap.task(t);
            match &task.result {
                Some(v) => Outcome::Value(v.clone()),
                None if task.cancelled => Outcome::Error(
                    "cannot join a task that was cancelled: it stopped before returning a \
                     value (`try_join` gives `None` for one)"
                        .to_string(),
                ),
                None => {
                    task.joiners.push(current);
                    scheduler.waiting_for(Wait::Join(t));
                    Outcome::Wait
                }
            }
        }
        Intrinsic::Returned => {
            let Value::Task(t) = arg(0) else {
                internal_error("Task", &arg(0));
            };
            let current = scheduler.current();
            let task = heap.task(t);
            if task.result.is_some() || task.cancelled {
                Outcome::Value(Value::Bool(!task.cancelled))
            } else {
                task.joiners.push(current);
                scheduler.waiting_for(Wait::Join(t));
                Outcome::Wait
            }
        }
        Intrinsic::Finished => {
            let Value::Task(t) = arg(0) else {
                internal_error("Task", &arg(0));
            };
            let task = heap.task(t);
            Outcome::Value(Value::Bool(task.result.is_some() || task.cancelled))
        }
    }
}

/// What the channel intrinsics need of the tasks, so that a native
/// program's workers can run them without the scheduler's lock.
pub trait Tasks {
    /// The running task.
    fn current(&self) -> TaskId;
    /// Whether what the running task waited for was done for it.
    fn take_done(&mut self) -> bool;
    /// The running task starts to wait for `what`: returns the number of
    /// the wait.
    fn waiting_for(&mut self, what: Wait) -> u64;
    /// End task `id`'s wait `n`, if it still waits in it: returns whether
    /// it did.
    fn wake(&mut self, id: TaskId, n: u64, done: bool) -> bool;
}

impl<S: TaskStack> Tasks for Scheduler<S> {
    fn current(&self) -> TaskId {
        Scheduler::current(self)
    }

    fn take_done(&mut self) -> bool {
        Scheduler::take_done(self)
    }

    fn waiting_for(&mut self, what: Wait) -> u64 {
        Scheduler::waiting_for(self, what)
    }

    fn wake(&mut self, id: TaskId, n: u64, done: bool) -> bool {
        Scheduler::wake(self, id, n, done)
    }
}

/// Wake the first of `receivers`, tasks by the wait in which each started
/// to receive, that still waits.
fn wake_receiver(
    tasks: &mut impl Tasks,
    receivers: &mut std::collections::VecDeque<(TaskId, u64)>,
) {
    while let Some((id, n)) = receivers.pop_front() {
        if tasks.wake(id, n, false) {
            break;
        }
    }
}

/// Run `f`, which sends on, receives from, or closes a channel, for the
/// running task: under the channel's lock, and nothing else's.
pub fn channel_op(
    heap: &mut Heap,
    tasks: &mut impl Tasks,
    f: Intrinsic,
    args: &[Value],
) -> Outcome {
    // The objects, to lock a channel in while the heap is written.
    let table: Table = **heap;
    let arg = |i: usize| args[i].clone();
    match f {
        Intrinsic::Send => {
            let (Value::Channel(ch), value) = (arg(0), arg(1)) else {
                internal_error("Channel", &arg(0));
            };
            // Run again after a receiver took the value.
            if tasks.take_done() {
                native::set_status(native::OK, String::new());
                return Outcome::Value(Value::Void);
            }
            if heap.reaches_cell(&value) {
                return Outcome::Error(
                    "cannot send this value: it can reach a `var` or a `Buffer` of the \
                     task sending it, and those belong to one task (send a copy, made \
                     with `let`, or `Buffer::freeze` a buffer into an `Array`)"
                        .to_string(),
                );
            }
            // The receiver may be any task, so what the value reaches leaves
            // this task's heap.
            heap.promote(&value);
            let current = tasks.current();
            let new = value.handle();
            let mut c = table.lock_channel(ch);
            if c.closed {
                native::set_status(native::END_OF_INPUT, "the channel is closed".to_string());
                return Outcome::Value(Value::Void);
            }
            native::set_status(native::OK, String::new());
            if c.buffer.len() < c.capacity {
                c.buffer.push_back(value);
                heap.shared_write(ch, None, new);
                wake_receiver(tasks, &mut c.receivers);
                Outcome::Value(Value::Void)
            } else {
                // Waits until a receiver takes it: at once, for a
                // receiver already waiting on a channel that holds none.
                let n = tasks.waiting_for(Wait::Send(ch));
                c.senders.push_back((current, n, value));
                heap.shared_write(ch, None, new);
                wake_receiver(tasks, &mut c.receivers);
                Outcome::Wait
            }
        }
        Intrinsic::Receive => {
            let Value::Channel(ch) = arg(0) else {
                internal_error("Channel", &arg(0));
            };
            let current = tasks.current();
            let c = &mut *table.lock_channel(ch);
            // The value of the first sender still waiting, whose wait this
            // ends, as its value is taken.
            let mut next_sent = || {
                while let Some((sender, n, v)) = c.senders.pop_front() {
                    if tasks.wake(sender, n, true) {
                        return Some(v);
                    }
                }
                None
            };
            let got = match c.buffer.pop_front() {
                // A waiting sender's value takes the room this leaves.
                Some(v) => {
                    if let Some(next) = next_sent() {
                        c.buffer.push_back(next);
                    }
                    Some(v)
                }
                None => next_sent(),
            };
            match got {
                Some(v) => {
                    native::set_status(native::OK, String::new());
                    heap.shared_write(ch, v.handle(), v.handle());
                    Outcome::Value(v)
                }
                None if c.closed || matches!(args[1], Value::Bool(false)) => {
                    native::set_status(native::END_OF_INPUT, String::new());
                    Outcome::Value(Value::Void)
                }
                None => {
                    let n = tasks.waiting_for(Wait::Recv(ch));
                    c.receivers.push_back((current, n));
                    Outcome::Wait
                }
            }
        }
        Intrinsic::CloseChannel => {
            let Value::Channel(ch) = arg(0) else {
                internal_error("Channel", &arg(0));
            };
            let mut c = table.lock_channel(ch);
            c.closed = true;
            // Receivers get what is left, then `None`; senders still
            // waiting find it closed and keep their values.
            for (id, n) in std::mem::take(&mut c.receivers) {
                tasks.wake(id, n, false);
            }
            for (id, n, v) in std::mem::take(&mut c.senders) {
                heap.shared_write(ch, v.handle(), None);
                tasks.wake(id, n, false);
            }
            Outcome::Value(Value::Void)
        }
        _ => unreachable!("{f:?} is not a channel's"),
    }
}
