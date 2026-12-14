//! The runtime of a program compiled ahead of time.
//!
//! A native program is its compiled functions plus this code, linked in
//! from `aja`'s library. It shares the VM's heap, garbage collector, values,
//! native functions, and scheduler, so everything they do is the same in
//! both. What it replaces is the VM's instruction loop: compiled code does
//! the simple instructions itself and calls the `aja_rt_*` functions here
//! for the rest.
//!
//! Registers are as in the VM: an array of [`Value`]s per task, each call
//! using a window of it that starts at its first argument. A function is
//! called with the address of its window, `base`; the slot just below it
//! holds the closure being called, and the function leaves its result
//! there. Calls use the machine's stack too, one native frame per Aja call
//! (and none for a tail call).
//!
//! Each task is a [`Fiber`]: its registers, and a machine stack of its own
//! that its compiled code runs on. [`run`] resumes the running task's
//! fiber, which runs until the task waits, ends its turn, or finishes, and
//! then switches back; the scheduler says which task is next. A task only
//! switches away inside a runtime function ([`aja_rt_call`] or
//! [`aja_rt_safepoint`]), never between two of its own instructions.
//!
//! The collector's roots are each task's registers below the end of the
//! window it is in (`top`, which compiled code passes to every function
//! here that allocates or can switch tasks), the globals, and the string
//! literals.

// What the `aja_rt_*` functions need from their caller is the same for all
// of them, and is said once, above the first.
#![allow(clippy::missing_safety_doc)]

use std::{
    collections::HashMap,
    ffi::{c_char, CStr},
    io::Write,
    mem::size_of,
    sync::{
        atomic::{
            AtomicBool, AtomicPtr, AtomicU64, AtomicU8, AtomicUsize,
            Ordering::{Relaxed, SeqCst},
        },
        Arc, Condvar, Mutex, MutexGuard, PoisonError,
    },
};

use corosensei::{
    stack::{Stack as _, StackPointer},
    Coroutine, CoroutineResult, Yielder,
};

use crate::{
    alarm::Alarm,
    ast::{Id, Source, Span},
    builtins,
    bytecode::{Capture, FieldKind, Layout, Packing, Proto},
    diagnostic::{self, Files},
    heap::{self, Closure, Garbage, Gc, Heap, Table, MAX_STR_LEN},
    internal_error, intrinsics, layout,
    meta::Meta,
    native,
    queues::Queues,
    scheduler::{self, Intrinsic, Outcome, Scheduler, TaskId, TaskStack},
    value::Value,
    vmem::{self, page_size},
    Note, RuntimeError, TraceEntry, DEFAULT_STACK_LIMIT,
};

/// How much of the machine's stack each task gets. Only what is used is
/// ever backed by memory.
const MACHINE_STACK: usize = 256 << 20;
/// How much of its machine stack a task's compiled code leaves free, for
/// the runtime functions it calls.
const MACHINE_STACK_MARGIN: usize = 1 << 20;

/// Why compiled code is stopping the program, for [`aja_rt_error`].
pub const ERR_ADD: i64 = 0;
pub const ERR_SUB: i64 = 1;
pub const ERR_MUL: i64 = 2;
pub const ERR_DIV: i64 = 3;
pub const ERR_NEG: i64 = 4;
pub const ERR_DIV_ZERO: i64 = 5;
pub const ERR_MOD_ZERO: i64 = 6;
pub const ERR_NO_MATCH: i64 = 7;
pub const ERR_STACK: i64 = 8;
pub const ERR_SHL: i64 = 9;
pub const ERR_SHR: i64 = 10;

/// The code for a shift (`ERR_SHL` or `ERR_SHR`) by an amount that isn't
/// from 0 to `bits - 1`, where `bits` is the width of what is shifted.
pub fn shift_error(code: i64, bits: u8) -> i64 {
    code | (bits as i64) << 8
}

/// What stops the program for the reason `code`: one of the codes above,
/// or one [`shift_error`] made. The VM says the same.
pub fn error_message(code: i64) -> String {
    match code & 0xff {
        ERR_ADD => "integer overflow in '+'".to_string(),
        ERR_SUB => "integer overflow in '-'".to_string(),
        ERR_MUL => "integer overflow in '*'".to_string(),
        ERR_DIV => "integer overflow in '/'".to_string(),
        ERR_NEG => "integer overflow in '-'".to_string(),
        ERR_DIV_ZERO => "division by zero".to_string(),
        ERR_MOD_ZERO => "modulo by zero".to_string(),
        shift @ (ERR_SHL | ERR_SHR) => format!(
            "shift amount out of range in '{}': it must be from 0 to {}",
            if shift == ERR_SHL { "<<" } else { ">>" },
            (code >> 8) - 1
        ),
        ERR_NO_MATCH => "internal error: no arm of this match matched".to_string(),
        ERR_STACK => format!(
            "stack overflow: the call stack has grown past {} MB",
            DEFAULT_STACK_LIMIT >> 20
        ),
        _ => panic!("internal error: unknown error code {code}"),
    }
}

/// Compiled code's entry point: calls the function at `code` with its
/// register window at `base`, and returns its status.
type Enter = extern "C" fn(cx: *mut Context, base: *mut Value, code: usize) -> i64;

/// Why a task's fiber switched back to [`run`] before finishing.
enum Yield {
    /// The task waits until it is woken.
    Wait,
    /// Its turn is over, and another task wants one.
    EndTurn,
}

/// A task's registers and machine stack.
struct Fiber {
    /// The task's code, running on its own machine stack: it returns the
    /// status of the task's function.
    coroutine: Option<Coroutine<(), Yield, i64, Memory>>,
    /// How the code switches back, once it has started.
    yielder: *const Yielder<(), Yield>,
    /// The first register, which holds the task's function.
    regs: *mut Value,
    /// How many tasks have used the registers and stack (see [`Reserved`]).
    uses: u32,
    /// What the task's compiled code is given. It stays where it is for
    /// as long as the task runs, since the fiber is boxed.
    context: Context,
    /// While the task isn't running: the end of the window it is in, so
    /// the registers below it are the collector's roots.
    top: *const Value,
    /// While the task waits: the call of the intrinsic it waits in (a
    /// [`layout::site_note`]), the window of the function making it, and
    /// whether the call is in deferred code.
    wait_note: i64,
    wait_base: *const Value,
    waits_in_deferred: bool,
}

impl Fiber {
    /// How many bytes of registers a task gets: the VM's limit.
    const REGISTERS: usize = DEFAULT_STACK_LIMIT;

    /// The registers that can hold live values.
    fn live(&self) -> &[Value] {
        let count = (self.top as usize - self.regs as usize) / size_of::<Value>();
        // SAFETY: `top` is in the registers. Every register holds a valid
        // value, since they start as `Void` (all zero bytes) and compiled
        // code only writes whole values.
        unsafe { std::slice::from_raw_parts(self.regs, count) }
    }
}

impl Drop for Fiber {
    fn drop(&mut self) {
        let uses = self.uses;
        match self.coroutine.take() {
            // The task has finished: the next one can use what it had.
            Some(coroutine) if coroutine.done() => {
                Reserved {
                    memory: coroutine.into_stack(),
                    uses,
                }
                .keep();
            }
            // Dropping code that hasn't finished would unwind its stack,
            // which compiled code can't do, so its memory is left as it
            // is. It only happens as the program ends.
            Some(coroutine) if coroutine.started() => std::mem::forget(coroutine),
            // Code that never started is dropped with its memory.
            _ => {}
        }
    }
}

/// A task's memory: one mapping that holds its machine stack and, right
/// above it, its registers.
///
/// ```text
/// | guard | machine stack ... -> base | registers ... |
/// ```
///
/// The stack grows down from `base`, and the registers grow up from it.
/// `base` is in the middle of a page, so a task that uses little of
/// either (most tasks, while they wait) touches that one page, where two
/// mappings would take a page each. A page is the least the system backs
/// with memory, and 16 KiB on some machines. Compiled code checks both
/// limits itself, so the registers need no guard page; the stack's is for
/// the runtime functions it calls.
///
/// On Windows, which commits what can be written, the stack is committed
/// as it grows, as a thread's is, and the registers on first touch (see
/// [`vmem`]).
struct Memory {
    /// The start of the mapping, which is the guard page.
    start: *mut u8,
    /// Where the system has committed the stack to.
    #[cfg(windows)]
    stack: vmem::Stack,
}

impl Memory {
    /// How many bytes of the page with `base` in it are the stack's.
    fn shared() -> usize {
        page_size() / 2
    }

    /// The whole mapping's length.
    fn len() -> usize {
        let page = page_size();
        (page + MACHINE_STACK + Memory::shared() + Fiber::REGISTERS).next_multiple_of(page)
    }

    /// A new mapping, all of it zero.
    fn new() -> Memory {
        // Fresh pages from the system are zero, which is `Void`, and one
        // that is never touched is never backed by memory, so a task costs
        // only what it uses. (The allocator's zeroed memory isn't as cheap
        // for a block this size.)
        let start = vmem::reserve(Memory::len())
            .unwrap_or_else(|e| panic!("could not reserve memory for a task: {e}"));
        // SAFETY: the reservation just made, which nothing else refers to.
        unsafe { Memory::prepare(start) }
            .unwrap_or_else(|e| panic!("could not set up a task's memory: {e}"))
    }

    /// Make all of the reservation at `start` usable but the guard page.
    ///
    /// # Safety
    ///
    /// `start` must be a reservation of `Memory::len()` bytes that nothing
    /// else uses.
    #[cfg(unix)]
    unsafe fn prepare(start: *mut u8) -> std::io::Result<Memory> {
        let page = page_size();
        vmem::commit(start.add(page), Memory::len() - page)?;
        Ok(Memory { start })
    }

    /// Commit the page `base` is in, and guard pages below it, for the
    /// system to grow the stack into; the registers are committed as
    /// they are touched. The guard page stays reserved.
    ///
    /// # Safety
    ///
    /// As for the Unix version.
    #[cfg(windows)]
    unsafe fn prepare(start: *mut u8) -> std::io::Result<Memory> {
        let page = page_size();
        let shared = start as usize + page + MACHINE_STACK;
        vmem::commit(shared as *mut u8, page)?;
        vmem::lazy(shared + page, start as usize + Memory::len());
        let stack = vmem::Stack::guard(start as usize, shared + Memory::shared(), shared)?;
        Ok(Memory { start, stack })
    }

    /// The top of the machine stack, where the registers start.
    fn base(&self) -> usize {
        self.start as usize + page_size() + MACHINE_STACK + Memory::shared()
    }

    /// The first register.
    fn regs(&self) -> *mut Value {
        self.base() as *mut Value
    }

    /// Give back to the system what the task used of its memory past the
    /// top `KEPT` bytes of the stack and the first `KEPT` bytes of the
    /// registers, so that a task that recursed deeply doesn't hold what it
    /// used for good.
    ///
    /// # Safety
    ///
    /// Nothing may be using the memory, except for the stack's top `KEPT`
    /// bytes and the registers' first `KEPT` bytes.
    unsafe fn trim(&mut self) {
        let page = page_size();
        let base = Memory::base(self);
        let regs = (base + Reserved::KEPT).next_multiple_of(page);
        let end = self.start as usize + Memory::len();
        let high = (base - Reserved::KEPT) / page * page;
        // Giving pages back only makes them zero when next touched.
        vmem::discard(regs as *mut u8, end - regs);
        #[cfg(unix)]
        {
            // Not below the margin, which compiled code never reaches into.
            let low = self.start as usize + MACHINE_STACK_MARGIN;
            vmem::discard(low as *mut u8, high - low);
        }
        // The stack has to stay committed from its limit up, with guard
        // pages below, so it is cut back to `high` and guarded there.
        #[cfg(windows)]
        if self.stack.limit < high {
            let low = self.start as usize + page;
            vmem::discard(low as *mut u8, high - low);
            let (bottom, base) = (self.stack.bottom, self.stack.base);
            self.stack = vmem::Stack::guard(bottom, base, high)
                .unwrap_or_else(|e| panic!("could not guard a task's stack: {e}"));
        }
    }
}

impl Drop for Memory {
    fn drop(&mut self) {
        #[cfg(windows)]
        vmem::unlazy(Memory::base(self) - Memory::shared() + page_size());
        // SAFETY: a mapping of this length, made by `Memory::new`, that
        // nothing uses any more.
        unsafe { vmem::release(self.start, Memory::len()) };
    }
}

// SAFETY: `base` and `limit` are the ends of the stack, both page-aligned
// or half a page past that, so aligned to `STACK_ALIGNMENT`. The limit
// includes the guard page.
unsafe impl corosensei::stack::Stack for Memory {
    fn base(&self) -> StackPointer {
        StackPointer::new(Memory::base(self)).expect("the stack isn't at 0")
    }

    fn limit(&self) -> StackPointer {
        StackPointer::new(self.start as usize).expect("the stack isn't at 0")
    }

    #[cfg(windows)]
    fn teb_fields(&self) -> corosensei::stack::StackTebFields {
        corosensei::stack::StackTebFields {
            StackBase: self.stack.base,
            StackLimit: self.stack.limit,
            DeallocationStack: self.stack.bottom,
            GuaranteedStackBytes: self.stack.guarantee,
        }
    }

    #[cfg(windows)]
    fn update_teb_fields(&mut self, stack_limit: usize, guaranteed_stack_bytes: usize) {
        self.stack.limit = stack_limit;
        self.stack.guarantee = guaranteed_stack_bytes;
    }
}

/// The memory of a finished task, for a new one.
struct Reserved {
    memory: Memory,
    /// How many tasks have used it since its memory was last given back.
    uses: u32,
}

thread_local! {
    /// What finished tasks had reserved, for new tasks to use: reserving
    /// and releasing address space is most of what a short task costs.
    static SPARE: std::cell::RefCell<Vec<Reserved>> = const { std::cell::RefCell::new(Vec::new()) };
}

impl Reserved {
    /// How many finished tasks' reservations are kept.
    const SPARES: usize = 1024;
    /// How much of a kept reservation's registers, and of its stack, stay
    /// backed by memory when the rest is given back to the system, so
    /// that a task that recursed deeply doesn't hold what it used for
    /// good.
    const KEPT: usize = 256 << 10;
    /// How many tasks use a reservation between giving its memory back:
    /// asking the system to costs more than a short task does, so it
    /// isn't done every time.
    const USES: u32 = 64;

    /// Memory for a new task: a finished task's, or newly reserved.
    /// Registers that were used before hold values that are no longer
    /// live, which a call's window may anyway (see `Heap::collect`).
    fn take() -> (Memory, u32) {
        match SPARE.with(|spare| spare.borrow_mut().pop()) {
            Some(spare) => (spare.memory, spare.uses),
            None => (Memory::new(), 0),
        }
    }

    /// Keep the memory for a new task, if there is room for it.
    fn keep(mut self) {
        if SPARE.with(|spare| spare.borrow().len()) >= Reserved::SPARES {
            return;
        }
        self.uses += 1;
        if self.uses >= Reserved::USES {
            self.uses = 0;
            // SAFETY: the task that used it has finished.
            unsafe { self.memory.trim() };
        }
        SPARE.with(|spare| spare.borrow_mut().push(self));
    }
}

/// A task's call stack, as the scheduler keeps it; empty in the place of
/// the running task's, which is in its [`Worker`]'s.
#[derive(Default)]
pub struct Stack(Option<Box<Fiber>>);

// SAFETY: a task's fiber moves to another thread only while the task isn't
// running, switched away inside a runtime function, whose frames on the
// task's machine stack hold nothing tied to a thread: they reach the
// worker running the task through its context, which the next worker
// points at itself before resuming it (see `Context`), and touch nothing
// thread-local once the task has switched (see `call_intrinsic`).
unsafe impl Send for Stack {}

impl TaskStack for Stack {
    fn waits_in_deferred(&self) -> bool {
        self.0.as_ref().is_some_and(|f| f.waits_in_deferred)
    }
}

/// What compiled code is given, and passes to every runtime function: the
/// context of the task it runs in. Compiled code reads and writes the
/// first fields directly (see [`crate::layout`]), so they stay first and
/// in this order.
///
/// It is the task's, not the thread's, because compiled code keeps the
/// pointer in the frames on the task's machine stack, which go wherever
/// the task goes. A task can run on any worker, and its context is
/// pointed at the worker running it when each of its turns starts.
#[repr(C)]
pub struct Context {
    /// The end of the task's registers: a window may not reach past it.
    regs_limit: *mut Value,
    /// The lowest address the machine's stack pointer may have when a
    /// function starts.
    stack_limit: usize,
    /// The first global.
    globals_ptr: *mut Value,
    /// The first string literal.
    literals_ptr: *mut Value,
    /// How many safepoints the task has before its turn ends. Compiled
    /// code counts it down at each one, and calls [`aja_rt_safepoint`]
    /// when it runs out.
    budget: i64,
    /// How many of the task's calls in progress were made by deferred
    /// code, which a cancelled task finishes before it stops.
    deferred_calls: i64,

    /// The worker running the task, set when each of its turns starts.
    worker: *mut Worker,
    /// While the task has been asked to stop but can't yet (it is in
    /// deferred code): `budget` is kept at 1, so that every safepoint asks
    /// again, and this is what it would be otherwise.
    turn_left: Option<i64>,
    /// Whether the task, which has been asked to stop, has yet to start:
    /// the safepoint at the start of its function isn't one, since no call
    /// led there.
    at_start: bool,
}

impl Context {
    /// The task has been asked to stop: make its next safepoint call the
    /// runtime, whatever is left of its turn.
    fn ask_at_every_safepoint(&mut self) {
        if self.turn_left.is_none() {
            self.turn_left = Some(self.budget);
            self.budget = 1;
        }
    }

    /// If the task has been asked to stop, and isn't in deferred code,
    /// which always runs to its end, start stopping it: returns whether it
    /// did. `in_deferred` is whether the instruction asking is in deferred
    /// code.
    fn stopped(&mut self, scheduler: &mut Scheduler<Stack>, in_deferred: bool) -> bool {
        if !scheduler.cancel_requested() {
            return false;
        }
        if in_deferred || self.deferred_calls > 0 {
            self.ask_at_every_safepoint();
            return false;
        }
        scheduler.start_unwinding();
        if let Some(left) = self.turn_left.take() {
            self.budget = left;
        }
        true
    }
}

/// A worker that may be using the heap: running its task's code.
const RUNNING: u8 = 0;
/// A worker that uses no object: it has no task, waits for one or for a
/// collection, or is in a call that may block (see [`Blocker`]). Its
/// task's registers, if it has one, are noted in its fiber.
const STOPPED: u8 = 1;

/// What the other workers can see of a worker: on cache lines of its own
/// (128 bytes on Apple's chips), since the worker changes it at every
/// switch, and others look at it only now and then.
#[repr(align(128))]
struct Seat {
    /// [`RUNNING`] or [`STOPPED`].
    state: AtomicU8,
    /// Counts each time the worker starts to take a task from a queue,
    /// and each time it is done with one (puts it back, or it waits or
    /// ends): odd while it has one, so that a task that can run is always
    /// in a queue or with a worker whose count is odd. The worker looking
    /// for a deadlock reads every count before and after it looks in the
    /// queues, as they change one at a time (see [`idle`]).
    busy: AtomicU64,
    /// The task that last started to wait on this worker, until one
    /// ended on it, plus one; 0 for none. For a deadlock's report.
    last_waiter: AtomicUsize,
    /// The fiber of the task it runs; null while it runs none. Changed
    /// only under the lock, and read by a collection while it is stopped.
    fiber: AtomicPtr<Fiber>,
}

/// What the workers share under the lock.
struct Shared {
    scheduler: Scheduler<Stack>,
    /// How many workers wait for a task to be queued.
    /// Whether a worker is collecting, or waiting for the others to stop
    /// so that it can.
    collecting: bool,
    /// How the program ended, until the main thread takes it.
    outcome: Option<Result<Value, RuntimeError>>,
    /// Whether the program has ended, which stops every worker for good.
    over: bool,
}

/// The mark a stopped worker can help with while a collection runs.
struct MarkSlot {
    /// The collection's mark, once published.
    job: Option<Arc<heap::MarkJob>>,
    /// Whether a mark phase is under way, from the stop until it ends.
    active: bool,
}

/// What one OS thread needs to run tasks: its view of the heap, the task
/// it is running, the lock while it holds it, and the error that is
/// stopping the program, if one is.
pub struct Worker {
    /// What every worker shares.
    runtime: &'static Runtime,
    /// Its place in [`Runtime::seats`].
    seat: usize,
    heap: Heap,
    /// The flattened `Array` arguments of the latest direct C call, kept
    /// until the next one.
    c_arrays: Vec<Vec<crate::foreign::Word>>,
    /// The running task's stack, and the task.
    stack: Stack,
    task: TaskId,
    /// The lock, while the worker holds it.
    locked: Option<MutexGuard<'static, Shared>>,
    /// What its last collection freed, to drop once it lets go of the
    /// lock and the others go on.
    garbage: Option<Garbage>,
    /// The error that is stopping the program, while compiled code returns
    /// to where it was entered.
    error: Option<RuntimeError>,
    /// The call the last entry of the error's trace is for.
    last_call: Option<(u32, u32)>,
    /// The call of the intrinsic that is running (a [`layout::site_note`]),
    /// and the window of the function making it and that window's end.
    call_note: i64,
    call_base: *const Value,
    call_top: *const Value,
}

/// Reports how a program ended, and gives the process's exit status.
type Epilogue = Box<dyn Fn(&Runtime, Result<Value, RuntimeError>) -> i32>;

/// What the workers share: the program's code, globals, and literals,
/// which don't change once it starts, and under the lock its tasks and
/// the state of its scopes, tasks, and channels.
pub struct Runtime {
    shared: Mutex<Shared>,
    /// Signalled when a task is queued, for idle workers, and when the
    /// program ends.
    work: Condvar,
    /// Signalled when a worker stops for a collection, when a collection
    /// ends, and when the program does.
    changed: Condvar,
    /// The mark stopped workers can help with, and its changes.
    mark: Mutex<MarkSlot>,
    mark_cv: Condvar,
    /// Notified once the program is over, for the thread that waits for
    /// its outcome: apart from `changed`, so that every collection and
    /// stop doesn't wake it.
    finished: Condvar,
    /// Set while every worker must stop: for a collection, or for good
    /// once the program has ended. A worker looks at it at each safepoint
    /// that ends a turn, each allocation, and each time it takes the lock.
    stop: AtomicBool,
    seats: Box<[Seat]>,
    /// The workers' queues, and the tasks' slots, which a worker reaches
    /// without the lock.
    queues: Queues,
    tasks: Arc<scheduler::Table<Stack>>,
    /// How many workers wait on `work` for a task.
    idle: AtomicUsize,
    /// How many safepoints a turn lasts.
    slice: u32,
    /// The heap's objects, to read.
    table: Table,
    globals: Vec<Value>,
    literals: Vec<Value>,
    /// The program's functions, in the order of the code table.
    protos: Vec<Arc<Proto>>,
    layouts: Vec<&'static Layout>,
    /// Each function's fallible instructions and call names.
    sites: Vec<FnSites>,
    /// The source files of the standard library.
    library: Vec<Source>,
    enter: Enter,
    /// What the thread that started the program does with how it ended:
    /// report it, and give the process's exit status.
    epilogue: Option<Epilogue>,
    /// Wakes the timer thread early, when a task starts to sleep: its
    /// timer may be due sooner than the one the thread waits for.
    alarm: Alarm,
}

// SAFETY: what isn't behind the lock or atomic doesn't change once the
// program starts, but for the globals, which compiled code sets before it
// starts a second task.
unsafe impl Sync for Runtime {}
unsafe impl Send for Runtime {}

#[derive(Default)]
struct FnSites {
    spans: HashMap<u32, Span>,
    call_names: HashMap<u32, Id>,
}

/// The worker running the task whose context is `cx`.
///
/// # Safety
///
/// `cx` must be the context of the running task, as compiled code passes
/// it, and no other reference to the worker may be live.
unsafe fn worker<'a>(cx: *mut Context) -> &'a mut Worker {
    &mut *(*cx).worker
}

impl Worker {
    fn seat(&self) -> &Seat {
        &self.runtime.seats[self.seat]
    }

    /// Note that the running task's live registers end at `top`, for a
    /// collection that runs while this worker is stopped.
    fn note_top(&mut self, top: *const Value) {
        if let Some(fiber) = self.stack.0.as_mut() {
            fiber.top = top;
        }
    }

    /// What the workers share, taking the lock if this one doesn't hold
    /// it, once any collection is over. A running task's registers must be
    /// noted (see [`note_top`](Worker::note_top)), since it may stop here.
    /// The scheduler's running task is this worker's.
    fn shared(&mut self) -> &mut Shared {
        if self.locked.is_none() {
            let mut shared = self.runtime.lock();
            if shared.collecting || shared.over {
                shared = self.runtime.wait_out(self.seat, shared);
            }
            shared.scheduler.set_current(self.task);
            self.locked = Some(shared);
            self.hand_out();
        }
        self.locked.as_mut().expect("just locked")
    }

    /// Have the tasks the running task wakes go in this worker's next slot,
    /// if it is running one and there are other workers to take them.
    fn hand_out(&mut self) {
        let next = self.stack.0.is_some() && self.runtime.seats.len() > 1;
        let shared = self.locked.as_mut().expect("the lock is held");
        shared.scheduler.set_worker(self.seat, next);
    }

    /// Let go of the lock, if this worker holds it.
    fn unlock(&mut self) {
        if self.locked.take().is_none() {
            return;
        }
        self.garbage = None;
    }

    /// Put the running task's stack and status back in its slot, as it
    /// switches away.
    fn put_down(&mut self) {
        self.seat().fiber.store(std::ptr::null_mut(), Relaxed);
        let slot = self.runtime.tasks.slot(self.task);
        // SAFETY: the worker has the task until it queues it or it waits.
        unsafe {
            std::ptr::swap(slot.stack.get(), &mut self.stack);
            *slot.status.get() = native::take_status();
        }
    }

    /// Take task `id`, from a queue, to run: its stack and status.
    fn take_up(&mut self, id: TaskId) {
        self.task = id;
        let slot = self.runtime.tasks.slot(id);
        // SAFETY: taken from a queue, the task is this worker's.
        unsafe {
            std::ptr::swap(slot.stack.get(), &mut self.stack);
            native::restore_status(std::mem::take(&mut *slot.status.get()));
        }
    }

    /// Collect garbage if the heap has grown enough to want it, counting
    /// `extra` bytes about to be allocated, or stop while another worker
    /// collects. Every live value must be in a register below `top` or of
    /// another task, a global, or a literal.
    fn collect_if_wanted(&mut self, extra: usize, top: *const Value) {
        if !self.heap.wants_collection(extra) && !self.runtime.stop.load(Relaxed) {
            return;
        }
        self.note_top(top);
        let held = self.locked.is_some();
        let rt = self.runtime;
        let mut shared = self.locked.take().unwrap_or_else(|| rt.lock());
        if shared.collecting || shared.over {
            shared = rt.wait_out(self.seat, shared);
        }
        // Another worker may have collected meanwhile.
        if self.heap.wants_collection(extra) {
            shared = self.collect(shared, top);
        }
        shared.scheduler.set_current(self.task);
        self.locked = Some(shared);
        self.hand_out();
        if !held {
            self.unlock();
        }
    }

    /// Stop every other worker, and collect. Every live value of this
    /// worker's task must be in a register below `top`.
    fn collect(
        &mut self,
        mut shared: MutexGuard<'static, Shared>,
        top: *const Value,
    ) -> MutexGuard<'static, Shared> {
        let rt = self.runtime;
        shared.collecting = true;
        rt.begin_mark();
        rt.stop.store(true, SeqCst);
        while !rt.others_stopped(self.seat) {
            shared = rt
                .changed
                .wait(shared)
                .unwrap_or_else(PoisonError::into_inner);
        }
        let running: &[Value] = match &self.stack.0 {
            Some(fiber) => {
                let live = (top as usize - fiber.regs as usize) / size_of::<Value>();
                // SAFETY: `top` is the end of a function's window, which
                // the function checked is inside the registers when it
                // started.
                unsafe { std::slice::from_raw_parts(fiber.regs, live) }
            }
            None => &[],
        };
        // SAFETY: the other workers are stopped, with their tasks'
        // registers noted, and their fibers stay while they are.
        let others = rt
            .seats
            .iter()
            .enumerate()
            .filter(|&(i, _)| i != self.seat)
            .filter_map(|(_, seat)| unsafe { seat.fiber.load(SeqCst).as_ref() })
            .flat_map(Fiber::live);
        let scheduler = &shared.scheduler;
        let waiting = scheduler
            .stacks()
            .filter_map(|s| s.0.as_ref())
            .flat_map(|f| f.live());
        self.garbage = Some(
            self.heap.collect_with(
                running
                    .iter()
                    .chain(others)
                    .chain(waiting)
                    .chain(scheduler.results())
                    .chain(&rt.globals)
                    .chain(&rt.literals),
                scheduler.held(),
                |job| rt.publish_mark(job),
            ),
        );
        rt.end_mark();
        shared.collecting = false;
        rt.stop.store(shared.over, SeqCst);
        rt.changed.notify_all();
        shared
    }

    /// End the program with `outcome`, unless another worker has already
    /// ended it, and stop every worker for good.
    fn end_program(&mut self, outcome: Result<Value, RuntimeError>) {
        let rt = self.runtime;
        let mut shared = self.locked.take().unwrap_or_else(|| rt.lock());
        if !shared.over {
            shared.over = true;
            shared.outcome = Some(outcome);
        }
        rt.stop.store(true, SeqCst);
        self.seat().fiber.store(std::ptr::null_mut(), SeqCst);
        self.seat().state.store(STOPPED, SeqCst);
        drop(shared);
        rt.changed.notify_all();
        rt.finished.notify_all();
        rt.work.notify_all();
    }

    fn fail(&mut self, message: String) {
        self.error = Some(RuntimeError {
            message,
            span: None,
            trace: Vec::new(),
            notes: Vec::new(),
        });
        self.last_call = None;
    }

    /// Add a call to the error's trace: the tail call that last replaced
    /// the frame of the callee in `slot`, if one did, as in the VM, and
    /// otherwise `call`, the call that put the callee there.
    ///
    /// # Safety
    ///
    /// `slot` must hold an Aja function that was called.
    unsafe fn trace(&mut self, slot: *const Value, call: Option<(u32, u32)>) {
        let note = slot
            .cast::<u8>()
            .add(layout::TAIL_NOTE_OFFSET as usize)
            .cast::<i64>()
            .read();
        let Some((function, ip)) = layout::site_of(note).or(call) else {
            return;
        };
        let rt = self.runtime;
        let Some(site) = rt.span(function, ip) else {
            return;
        };
        let name = rt.sites[function as usize].call_names.get(&ip).cloned();
        let repeated = self.last_call == Some((function, ip));
        let Some(error) = &mut self.error else { return };
        if repeated {
            if let Some(last) = error.trace.last_mut() {
                last.count += 1;
                return;
            }
        }
        error.trace.push(TraceEntry {
            function: match name {
                Some(name) => format!("function '{name}'"),
                None => "an anonymous function".to_string(),
            },
            site,
            count: 1,
        });
        self.last_call = Some((function, ip));
    }

    /// Give the running task a new turn on this worker, which holds the
    /// lock: point its context here, and start its budget.
    fn begin_turn(&mut self) {
        let this: *mut Worker = self;
        let (slice, cancel) = (
            self.runtime.slice,
            self.runtime.tasks.cancel_requested(self.task),
        );
        let fiber = self.stack.0.as_mut().expect("a task is running");
        // The safepoint at the start of a task's function isn't one of
        // its turn's, since no call led there.
        let starting = !fiber.coroutine.as_ref().is_some_and(|c| c.started());
        let cx = &mut fiber.context;
        cx.worker = this;
        cx.budget = slice as i64 + starting as i64;
        cx.turn_left = None;
        cx.at_start = false;
        if cancel {
            cx.ask_at_every_safepoint();
            cx.at_start = starting;
        }
    }
}

impl Runtime {
    fn lock(&self) -> MutexGuard<'_, Shared> {
        self.shared.lock().unwrap_or_else(PoisonError::into_inner)
    }

    /// The worker in `seat`, stopped, starts to use the heap and the
    /// tasks, once any collection is over. Either a collection that
    /// started before sees this worker running and waits for it, or this
    /// sees it starting, and waits.
    fn enter(&self, seat: usize) {
        self.seats[seat].state.store(RUNNING, SeqCst);
        if self.stop.load(SeqCst) {
            let shared = self.lock();
            if shared.collecting || shared.over {
                drop(self.wait_out(seat, shared));
            }
        }
    }

    /// Queue task `id`, just woken by the task worker `seat` runs: in the
    /// worker's next slot if there are others to take the one there.
    fn ready(&self, seat: usize, id: TaskId) {
        if self.queues.is_pinned(id) {
            self.queues.push(0, id);
            self.wake_pinned();
            return;
        }
        let queued = if self.seats.len() > 1 {
            self.queues.put_next(seat, id)
        } else {
            Some(id)
        };
        // A task in a next slot runs there next, and isn't worth waking a
        // worker for, as in Go: the worker would find it too new to take.
        if let Some(id) = queued {
            self.queues.push(seat, id);
            self.wake_idle();
        }
    }

    /// Wake an idle worker, if one waits, for a task just queued.
    fn wake_idle(&self) {
        if self.idle.load(SeqCst) > 0 {
            let _shared = self.lock();
            self.work.notify_one();
        }
    }

    /// Wake worker 0, if it is idle, for the pinned task, just made
    /// runnable. Waiting workers can't be woken one by one, so every one
    /// is, and the others find nothing for them and wait again.
    fn wake_pinned(&self) {
        if self.idle.load(SeqCst) > 0 {
            let _shared = self.lock();
            self.work.notify_all();
        }
    }

    /// Whether every worker but the one in `seat` is stopped.
    fn others_stopped(&self, seat: usize) -> bool {
        self.seats
            .iter()
            .enumerate()
            .all(|(i, s)| i == seat || s.state.load(SeqCst) == STOPPED)
    }

    /// Stop the worker in `seat`, which holds the lock, until the
    /// collection that is running is over: forever, if the program is.
    fn wait_out<'a>(
        &'a self,
        seat: usize,
        mut shared: MutexGuard<'a, Shared>,
    ) -> MutexGuard<'a, Shared> {
        let state = &self.seats[seat].state;
        let was = state.swap(STOPPED, SeqCst);
        self.changed.notify_all();
        loop {
            // Worker 0 is on the process's main thread when it has a
            // pinned task, and that thread reports how the program ended.
            if shared.over && seat == 0 && self.queues.has_pinned() {
                let outcome = shared
                    .outcome
                    .take()
                    .expect("an ended program has its outcome");
                drop(shared);
                let epilogue = self
                    .epilogue
                    .as_ref()
                    .expect("a program with a pinned task reports itself");
                std::process::exit(epilogue(self, outcome));
            }
            if !shared.collecting && !shared.over {
                state.store(was, SeqCst);
                return shared;
            }
            if shared.collecting {
                drop(shared);
                self.help_mark();
                shared = self.lock();
            } else {
                shared = self
                    .changed
                    .wait(shared)
                    .unwrap_or_else(PoisonError::into_inner);
            }
        }
    }

    fn begin_mark(&self) {
        let mut slot = self.mark.lock().unwrap_or_else(PoisonError::into_inner);
        slot.job = None;
        slot.active = true;
    }

    fn publish_mark(&self, job: &Arc<heap::MarkJob>) {
        let mut slot = self.mark.lock().unwrap_or_else(PoisonError::into_inner);
        slot.job = Some(job.clone());
        self.mark_cv.notify_all();
    }

    fn end_mark(&self) {
        let mut slot = self.mark.lock().unwrap_or_else(PoisonError::into_inner);
        slot.job = None;
        slot.active = false;
        drop(slot);
        self.mark_cv.notify_all();
    }

    /// Help with the collection's mark while this worker is stopped, until
    /// the mark phase ends.
    fn help_mark(&self) {
        let mut slot = self.mark.lock().unwrap_or_else(PoisonError::into_inner);
        loop {
            if let Some(job) = slot.job.clone() {
                drop(slot);
                job.help();
                slot = self.mark.lock().unwrap_or_else(PoisonError::into_inner);
                while slot.active && slot.job.as_ref().is_some_and(|j| Arc::ptr_eq(j, &job)) {
                    slot = self
                        .mark_cv
                        .wait(slot)
                        .unwrap_or_else(PoisonError::into_inner);
                }
            } else if slot.active {
                slot = self
                    .mark_cv
                    .wait(slot)
                    .unwrap_or_else(PoisonError::into_inner);
            } else {
                return;
            }
        }
    }

    fn span(&self, function: u32, ip: u32) -> Option<Span> {
        self.sites[function as usize].spans.get(&ip).copied()
    }

    /// A stack for a new task that will call `closure`.
    fn fiber(&self, closure: Gc) -> Stack {
        let (stack, uses) = Reserved::take();
        let regs = stack.regs();
        let stack_limit = stack.limit().get() + MACHINE_STACK_MARGIN;
        // SAFETY: the registers hold far more than two values.
        let (base, regs_limit) = unsafe {
            regs.write(Value::Fn(closure));
            // No call put the task's function there (see `layout`), and
            // writing a value leaves the bytes it doesn't use unset.
            let words = regs.cast::<u8>();
            for offset in [
                layout::CALL_NOTE_OFFSET,
                layout::CALLER_OFFSET,
                layout::TAIL_NOTE_OFFSET,
            ] {
                words.add(offset as usize).cast::<i64>().write(0);
            }
            (regs.add(1), regs.add(Fiber::REGISTERS / size_of::<Value>()))
        };
        let mut fiber = Box::new(Fiber {
            coroutine: None,
            yielder: std::ptr::null(),
            regs,
            uses,
            context: Context {
                regs_limit,
                stack_limit,
                // Compiled code only writes globals before any task is
                // spawned.
                globals_ptr: self.globals.as_ptr().cast_mut(),
                literals_ptr: self.literals.as_ptr().cast_mut(),
                budget: 0,
                deferred_calls: 0,
                worker: std::ptr::null_mut(),
                turn_left: None,
                at_start: false,
            },
            top: base,
            wait_note: 0,
            wait_base: std::ptr::null(),
            waits_in_deferred: false,
        });
        let enter = self.enter;
        let code = self.table.closure(closure).proto.native;
        let this: *mut Fiber = &mut *fiber;
        // SAFETY: the fiber is boxed, so its context stays where it is.
        let cx: *mut Context = unsafe { &mut (*this).context };
        fiber.coroutine = Some(Coroutine::with_stack(stack, move |yielder, ()| {
            // SAFETY: the fiber outlives its code, and nothing else uses
            // it while its code runs.
            unsafe { (*this).yielder = yielder };
            enter(cx, base, code)
        }));
        Stack(Some(fiber))
    }

    /// The calls in progress, innermost first, as function number and
    /// instruction, starting from the call `note` is of, which a function
    /// whose window is `base` is making.
    ///
    /// # Safety
    ///
    /// The task making the call must not have returned from it.
    unsafe fn calls(mut note: i64, mut base: *const Value) -> Vec<(u32, u32)> {
        let word = |slot: *const Value, offset: i32| {
            slot.cast::<u8>().add(offset as usize).cast::<i64>().read()
        };
        let mut calls = Vec::new();
        while let Some(call) = layout::site_of(note) {
            calls.push(call);
            // Beside the function making the call is the call of it.
            let slot = base.sub(1);
            note = word(slot, layout::CALL_NOTE_OFFSET);
            base = word(slot, layout::CALLER_OFFSET) as *const Value;
        }
        calls
    }

    /// Where a waiting task is waiting, in the program's own code: the
    /// call it waits in, or the call into the standard library that led
    /// there.
    fn waiting_at(&self, fiber: &Fiber) -> Option<Span> {
        // SAFETY: a waiting task is still in the call it waits in.
        let calls = unsafe { Runtime::calls(fiber.wait_note, fiber.wait_base) };
        let spans: Vec<Span> = calls
            .into_iter()
            .filter_map(|(function, ip)| self.span(function, ip))
            .collect();
        let mine = |s: &&Span| {
            !matches!(s.start.source, Source::Prelude) && !self.library.contains(&s.start.source)
        };
        spans.iter().find(mine).or(spans.first()).copied()
    }

    /// The error when every task is waiting for another, as the VM reports
    /// it: found when task `last` started to wait, or when one finished.
    fn deadlock(&self, scheduler: &Scheduler<Stack>, last: Option<TaskId>) -> RuntimeError {
        let mut notes = Vec::new();
        let mut describe = |what: &str, origin: &[Span], stack: &Stack| {
            let (who, mut places) = match origin.last() {
                Some(&at) => ("the task spawned at {}", vec![at]),
                None => ("the main task", vec![]),
            };
            match stack.0.as_ref().and_then(|f| self.waiting_at(f)) {
                Some(at) => {
                    places.push(at);
                    notes.push(Note {
                        text: format!("{who} is {what}, at {{}}"),
                        places,
                    });
                }
                None => notes.push(Note {
                    text: format!("{who} is {what}"),
                    places,
                }),
            }
        };
        let mut span = None;
        if let Some(id) = last {
            let (what, origin, stack) = scheduler.describe(id);
            describe(what, origin, stack);
            span = stack.0.as_ref().and_then(|f| self.waiting_at(f));
        }
        for (what, origin, stack) in scheduler.waiting_but(last) {
            describe(what, origin, stack);
        }
        RuntimeError {
            message: "deadlock: every task is waiting for another task, so none can go on"
                .to_string(),
            span,
            trace: Vec::new(),
            notes,
        }
    }
}

/// What a worker's thread does around a call that may block, such as one
/// that reads a file: it counts as stopped meanwhile, so another worker
/// can collect without waiting for the call to return, and waits for that
/// collection to end before it goes on.
struct Blocker {
    runtime: &'static Runtime,
    seat: usize,
}

/// What a channel's operations need of the tasks, for a worker that runs
/// them without the scheduler's lock.
struct Free {
    rt: &'static Runtime,
    seat: usize,
    task: TaskId,
}

impl intrinsics::Tasks for Free {
    fn current(&self) -> TaskId {
        self.task
    }

    fn take_done(&mut self) -> bool {
        self.rt.tasks.slot(self.task).take_done()
    }

    fn waiting_for(&mut self, what: scheduler::Wait) -> u64 {
        // SAFETY: this is the running task, on this worker.
        unsafe { self.rt.tasks.slot(self.task).start_wait(what) }
    }

    fn wake(&mut self, id: TaskId, n: u64, done: bool) -> bool {
        match self.rt.tasks.slot(id).wake(n, done) {
            None => false,
            Some(down) => {
                // One still switching away is queued by its worker.
                if down {
                    self.rt.ready(self.seat, id);
                }
                true
            }
        }
    }
}

/// Gives the tasks that become runnable under the lock to the workers.
struct Readier(&'static Runtime);

impl scheduler::Ready for Readier {
    fn ready(&self, worker: usize, id: TaskId, next: bool) {
        let rt = self.0;
        if rt.queues.is_pinned(id) {
            rt.queues.push(0, id);
            // The lock is held, so an idle worker is waiting on `work`.
            if rt.idle.load(SeqCst) > 0 {
                rt.work.notify_all();
            }
            return;
        }
        let queued = if next {
            rt.queues.put_next(worker, id)
        } else {
            Some(id)
        };
        if let Some(id) = queued {
            rt.queues.push(worker, id);
            // The lock is held, so an idle worker is waiting on `work`.
            if rt.idle.load(SeqCst) > 0 {
                rt.work.notify_one();
            }
        }
    }
}

impl heap::Blocking for Blocker {
    fn start(&self) {
        let rt = self.runtime;
        rt.seats[self.seat].state.store(STOPPED, SeqCst);
        // A worker waiting for the others to stop looks again.
        if rt.stop.load(SeqCst) {
            let _shared = rt.lock();
            rt.changed.notify_all();
        }
    }

    fn end(&self) {
        self.runtime.enter(self.seat);
    }
}

impl intrinsics::Host for Worker {
    type Stack = Stack;

    fn parts(&mut self) -> (&mut Heap, &mut Scheduler<Stack>) {
        let shared = self.locked.as_mut().expect("intrinsics run under the lock");
        (&mut self.heap, &mut shared.scheduler)
    }

    fn collect_if_wanted(&mut self) {
        self.collect_if_wanted(0, self.call_top);
    }

    fn call_site(&self) -> Span {
        // SAFETY: the intrinsic's call is in progress.
        let calls = unsafe { Runtime::calls(self.call_note, self.call_base) };
        calls
            .first()
            .and_then(|&(function, ip)| self.runtime.span(function, ip))
            .expect("compiled code notes every call")
    }

    fn new_stack(&mut self, closure: Gc) -> Stack {
        self.runtime.fiber(closure)
    }
}

// ---- Called by compiled code ------------------------------------------------
//
// Each takes the running task's context and pointers to the registers it
// reads and writes. One that can fail returns a status (see `layout`); one
// that allocates, or can switch tasks, takes `top`.
//
// SAFETY, for all of them: compiled code passes the context of the task it
// runs in, whose worker is the one running it, and pointers into the
// registers of the running function's window (or its closure's slot, just
// below it), which no Rust reference covers.
//
// The context is in the task's fiber, which the worker holds, so no
// reference to the context is held while the worker's running task is
// used. The two that can switch tasks borrow the worker only between
// switches: while a task is switched away, the others use it, and once it
// is switched back, the worker may be another. Each lets go of the lock
// before it returns, unless it switches away, which it does holding the
// lock, so that the worker puts the task back before any other can wake it.

/// Start stopping the program for the reason `code`, found at instruction
/// `ip` of `function` (`u32::MAX` for none: the call that led here is
/// reported instead).
#[no_mangle]
pub unsafe extern "C" fn aja_rt_error(cx: *mut Context, code: i64, function: u32, ip: u32) {
    worker(cx).fail(error_message(code));
    aja_rt_at(cx, function, ip);
}

/// Say where the error a runtime function just reported happened.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_at(cx: *mut Context, function: u32, ip: u32) {
    let w = worker(cx);
    let span = w.runtime.span(function, ip);
    if let Some(error) = &mut w.error {
        error.span = error.span.or(span);
    }
}

/// Add the call at instruction `ip` of `function`, which the error is
/// passing through, to the error's trace. `slot` is where the callee was
/// put: if a tail call replaced the frame since, that call is what the
/// trace shows instead, as in the VM.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_trace(
    cx: *mut Context,
    function: u32,
    ip: u32,
    slot: *const Value,
) {
    let w = worker(cx);
    // An error with no place yet came from starting the call itself.
    if w.error.as_ref().is_some_and(|e| e.span.is_none()) {
        let span = w.runtime.span(function, ip);
        w.error.as_mut().expect("checked above").span = span;
        return;
    }
    w.trace(slot, Some((function, ip)));
}

/// Switch from the running task back to its worker, which runs others
/// until this one's next turn, on whichever worker that is. `top` is the
/// end of the window the task is in. The worker doesn't hold the lock.
unsafe fn switch_away(cx: *mut Context, why: Yield, top: *const Value) {
    let fiber: *mut Fiber = &mut **worker(cx).stack.0.as_mut().expect("a task is running");
    (*fiber).top = top;
    (*(*fiber).yielder).suspend(why);
}

/// A safepoint whose count has run out: stop the running task if it has
/// been cancelled, or else end its turn if another task wants one.
unsafe fn safepoint(cx: *mut Context, top: *const Value, in_deferred: bool) -> i64 {
    {
        let cx = &mut *cx;
        if std::mem::take(&mut cx.at_start) {
            cx.turn_left = cx.turn_left.map(|left| left - 1);
            cx.budget = 1;
            return layout::STATUS_OK;
        }
    }
    {
        let w = worker(cx);
        w.note_top(top);
        let shared: *mut Shared = w.shared();
        let scheduler = &mut (*shared).scheduler;
        let cx = &mut *cx;
        // The count ran out for real, or was kept at 1 to get here.
        let before = cx.turn_left.unwrap_or(1);
        if cx.stopped(scheduler, in_deferred) {
            cx.budget = cx.budget.max(1);
            w.unlock();
            return layout::STATUS_STOPPED;
        }
        let asked = cx.turn_left.take().is_some();
        if before > 1 {
            cx.budget = before - 1;
            if asked {
                cx.ask_at_every_safepoint();
            }
            w.unlock();
            return layout::STATUS_OK;
        }
        // Wake the sleepers whose time has come, and the tasks whose
        // sockets are ready, so they get a turn soon even while tasks
        // compute without waiting.
        scheduler.wake_due();
        let wanted = w.runtime.queues.has_own(w.seat);
        if !wanted {
            cx.budget = w.runtime.slice as i64;
            if asked {
                cx.ask_at_every_safepoint();
            }
        }
        w.unlock();
        if !wanted {
            return layout::STATUS_OK;
        }
    }
    // The next turn starts with a new budget.
    switch_away(cx, Yield::EndTurn, top);
    layout::STATUS_OK
}

/// What compiled code calls at a safepoint (a function's start, or a jump
/// back to a loop's start) once the running task's budget has run out.
/// `flags` has [`layout::IN_DEFERRED`] set if the safepoint is in deferred
/// code. Returns a status: OK, or stopped if the task was cancelled.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_safepoint(cx: *mut Context, top: *const Value, flags: u64) -> i64 {
    safepoint(cx, top, flags as i64 & layout::IN_DEFERRED != 0)
}

/// Copy the fields of the struct in `obj` to `dst`, for a direct C call to
/// read. The copies hold no references the call keeps: no GC happens
/// before it returns.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_c_fields(cx: *mut Context, obj: *const Value, dst: *mut Value) {
    let w = worker(cx);
    match &*obj {
        Value::Data(gc) => {
            for (i, field) in w.heap.data(*gc).1.iter().enumerate() {
                dst.add(i).write(field.clone());
            }
        }
        Value::Inline(shape, words) => {
            for (i, field) in shape.fields(words).enumerate() {
                dst.add(i).write(field);
            }
        }
        _ => internal_error("Data", &*obj),
    }
}

/// The elements of the array in `obj`, flattened for a direct C call, with
/// their number in `count`. The first array of a call (`first`) reuses the
/// worker's scratch space; the call's other arrays get their own.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_c_array(
    cx: *mut Context,
    obj: *const Value,
    first: i64,
    count: *mut i64,
) -> *const crate::foreign::Word {
    let Value::Array(gc) = &*obj else {
        internal_error("Array", &*obj)
    };
    let w = worker(cx);
    if first != 0 {
        w.c_arrays.clear();
    }
    let mut scratch = Vec::new();
    match crate::foreign::array_words(&w.heap, *gc, &mut scratch) {
        Ok((ptr, n)) => {
            w.c_arrays.push(scratch);
            count.write(n as i64);
            ptr
        }
        Err(message) => {
            w.fail(message);
            std::ptr::null()
        }
    }
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_c_string(cx: *mut Context, obj: *const Value) -> *const c_char {
    let Value::Str(gc) = &*obj else {
        internal_error("Str", &*obj)
    };
    let w = worker(cx);
    match w.heap.c_string(*gc) {
        Ok(ptr) => ptr,
        Err(message) => {
            w.fail(message);
            std::ptr::null()
        }
    }
}

/// Reconstruct a direct C call's struct result and root it before collecting.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_c_result(
    cx: *mut Context,
    slot: *mut Value,
    words: *const crate::foreign::Word,
    top: *const Value,
) -> i64 {
    let Value::Foreign(_, Some(plan)) = &*slot else {
        internal_error("Foreign", &*slot)
    };
    let w = worker(cx);
    match plan.finish(&mut w.heap, words) {
        Ok(value) => {
            slot.write(value);
            w.collect_if_wanted(0, top);
            0
        }
        Err(message) => {
            w.fail(message);
            1
        }
    }
}

/// Start a call of the value in `slot`, whose arguments are in the
/// registers after it; `argc` is how many, with [`layout::IN_DEFERRED`]
/// set if the call is in deferred code and [`layout::IS_TAIL_CALL`] if it
/// is a tail call. `note` is the call (a [`layout::site_note`]), and
/// `base` the window of the function making it. For an Aja function,
/// notes the call beside it (see [`layout`]) and returns the address of
/// its code, for the caller to call. A native function is run
/// here: returns a status, with its result in `slot` if that is OK.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_call(
    cx: *mut Context,
    slot: *mut Value,
    argc: u64,
    top: *const Value,
    note: i64,
    base: *const Value,
) -> usize {
    let in_deferred = argc as i64 & layout::IN_DEFERRED != 0;
    let is_tail_call = argc as i64 & layout::IS_TAIL_CALL != 0;
    let argc = (argc & 0xff) as usize;
    let f = match &*slot {
        Value::Fn(f) => {
            let code = worker(cx).heap.closure(*f).proto.native;
            let words = slot.cast::<u8>();
            let word = |offset: i32| words.add(offset as usize).cast::<i64>();
            word(layout::CALL_NOTE_OFFSET).write(note);
            word(layout::CALLER_OFFSET).write(base as i64);
            word(layout::TAIL_NOTE_OFFSET).write(0);
            return code;
        }
        callee @ (Value::Native(..) | Value::Foreign(..)) => {
            {
                let w = worker(cx);
                // A native may block, and other workers collect meanwhile.
                w.note_top(top);
                let args = std::slice::from_raw_parts(slot.add(1), argc);
                let result = match callee {
                    Value::Native(_, f) => f(&mut w.heap, args),
                    Value::Foreign(f, plan) => crate::foreign::call(*f, *plan, &mut w.heap, args),
                    _ => unreachable!(),
                };
                match result {
                    Ok(v) => slot.write(v),
                    Err(message) => {
                        w.fail(message);
                        return layout::STATUS_ERROR as usize;
                    }
                }
                // The result is in a register by now.
                w.collect_if_wanted(0, top);
                // A call is a safepoint, unless its result is returned.
                if is_tail_call {
                    return layout::STATUS_OK as usize;
                }
                (*cx).budget -= 1;
                if (*cx).budget > 0 {
                    return layout::STATUS_OK as usize;
                }
            }
            return safepoint(cx, top, in_deferred) as usize;
        }
        Value::Runtime(f) => *f,
        v => internal_error("Fn", v),
    };
    // An intrinsic that makes the task wait runs again once the task is
    // woken, and then finds what it waited for.
    loop {
        if let Some(status) = call_intrinsic(cx, f, slot, argc, top, note, base, in_deferred) {
            return status;
        }
        switch_away(cx, Yield::Wait, top);
    }
}

/// Call intrinsic `f` for [`aja_rt_call`], under the lock: returns its
/// status, or `None` if the task must wait.
///
/// It isn't inlined, so that what it reads of its thread (the status of
/// the last call, say) it reads afresh each time it is called: the call
/// that runs again once the task is woken may be on another thread.
#[inline(never)]
#[allow(clippy::too_many_arguments)]
unsafe fn call_intrinsic(
    cx: *mut Context,
    f: Intrinsic,
    slot: *mut Value,
    argc: usize,
    top: *const Value,
    note: i64,
    base: *const Value,
    in_deferred: bool,
) -> Option<usize> {
    let w = worker(cx);
    w.note_top(top);
    w.call_note = note;
    w.call_base = base;
    w.call_top = top;
    let rt = w.runtime;
    // The arguments are read where they are: nothing writes the task's
    // registers while it is in the call, and nothing moves them.
    let args = std::slice::from_raw_parts(slot.add(1), argc);
    // A channel's operations take only its lock, unless the task has been
    // asked to stop.
    let free = matches!(
        f,
        Intrinsic::Send | Intrinsic::Receive | Intrinsic::CloseChannel
    ) && !rt.tasks.cancel_requested(w.task);
    let outcome = if free {
        let mut tasks = Free {
            rt,
            seat: w.seat,
            task: w.task,
        };
        intrinsics::channel_op(&w.heap, &mut tasks, f, args)
    } else {
        let shared: *mut Shared = w.shared();
        // A cancelled task stops before an intrinsic, which may be one it
        // was woken from, except before ending a scope, which waits for
        // the scope's tasks to stop first.
        if f != Intrinsic::CloseScope && (*cx).stopped(&mut (*shared).scheduler, in_deferred) {
            w.unlock();
            return Some(layout::STATUS_STOPPED as usize);
        }
        intrinsics::call(w, f, args)
    };
    match outcome {
        Outcome::Value(v) => {
            slot.write(v);
            // Asked to stop meanwhile, it stops now.
            if free && !rt.tasks.cancel_requested(w.task) {
                return Some(layout::STATUS_OK as usize);
            }
            w.collect_if_wanted(0, top);
            let shared: *mut Shared = w.shared();
            let stopped = (*cx).stopped(&mut (*shared).scheduler, in_deferred);
            w.unlock();
            Some(if stopped {
                layout::STATUS_STOPPED
            } else {
                layout::STATUS_OK
            } as usize)
        }
        Outcome::Error(message) => {
            w.unlock();
            w.fail(message);
            Some(layout::STATUS_ERROR as usize)
        }
        Outcome::Wait => {
            let in_deferred = in_deferred || (*cx).deferred_calls > 0;
            let fiber = w.stack.0.as_mut().expect("a task is running");
            fiber.wait_note = note;
            fiber.wait_base = base;
            fiber.waits_in_deferred = in_deferred;
            rt.tasks.slot(w.task).set_waits_in_deferred(in_deferred);
            w.seat().last_waiter.store(w.task + 1, Relaxed);
            // Its worker puts it down once it has switched away, and a
            // waker that comes first leaves it to be queued then.
            w.unlock();
            // A new timer, which may be due before the one the timer
            // thread waits for.
            if matches!(f, Intrinsic::Sleep | Intrinsic::SleepNanos) {
                rt.alarm.ring();
            }
            None
        }
    }
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_new_cell(
    cx: *mut Context,
    dst: *mut Value,
    src: *const Value,
    top: *const Value,
) {
    let w = worker(cx);
    w.collect_if_wanted(0, top);
    let cell = w.heap.alloc_cell((*src).clone());
    dst.write(Value::Cell(cell));
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_get_cell(cx: *mut Context, dst: *mut Value, cell: *const Value) {
    let Value::Cell(cell) = &*cell else {
        internal_error("Cell", &*cell);
    };
    dst.write(worker(cx).heap.cell(*cell).clone());
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_set_cell(cx: *mut Context, cell: *const Value, src: *const Value) {
    let Value::Cell(cell) = &*cell else {
        internal_error("Cell", &*cell);
    };
    worker(cx).heap.set_cell(*cell, (*src).clone());
}

/// The value the closure in `closure` captured as number `index`.
unsafe fn upvalue(heap: &Heap, closure: *const Value, index: u64) -> Value {
    let Value::Fn(f) = &*closure else {
        internal_error("Fn", &*closure);
    };
    heap.closure(*f).upvalues[index as usize].clone()
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_get_upvalue(
    cx: *mut Context,
    dst: *mut Value,
    closure: *const Value,
    index: u64,
) {
    dst.write(upvalue(&worker(cx).heap, closure, index));
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_get_upvalue_cell(
    cx: *mut Context,
    dst: *mut Value,
    closure: *const Value,
    index: u64,
) {
    let heap = &worker(cx).heap;
    let Value::Cell(cell) = upvalue(heap, closure, index) else {
        unreachable!("upvalue {index} is not a cell")
    };
    dst.write(heap.cell(cell).clone());
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_set_upvalue_cell(
    cx: *mut Context,
    closure: *const Value,
    index: u64,
    src: *const Value,
) {
    let heap = &mut worker(cx).heap;
    let Value::Cell(cell) = upvalue(heap, closure, index) else {
        unreachable!("upvalue {index} is not a cell")
    };
    heap.set_cell(cell, (*src).clone());
}

/// Make a closure of `function`, capturing from the registers at `base`
/// and from the running closure, which is in the slot below them.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_closure(
    cx: *mut Context,
    dst: *mut Value,
    base: *const Value,
    function: u32,
    top: *const Value,
) {
    let w = worker(cx);
    let proto = w.runtime.protos[function as usize].clone();
    let upvalues: Box<[Value]> = proto
        .captures
        .iter()
        .map(|c| match c {
            Capture::Local(r) => (*base.add(*r as usize)).clone(),
            Capture::Upvalue(i) => upvalue(&w.heap, base.sub(1), *i as u64),
            // Filled in below, once the closure exists.
            Capture::Itself => Value::Void,
        })
        .collect();
    let itself = proto.captures.iter().position(|c| *c == Capture::Itself);
    // What is captured is still in a register, or in the running closure.
    w.collect_if_wanted(upvalues.len() * size_of::<Value>(), top);
    let heap = &mut w.heap;
    let f = heap.alloc_closure(Closure { proto, upvalues });
    if let Some(i) = itself {
        heap.set_upvalue(f, i, Value::Fn(f));
    }
    dst.write(Value::Fn(f));
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_new_data(
    cx: *mut Context,
    dst: *mut Value,
    start: *const Value,
    count: u64,
    layout: u32,
    top: *const Value,
) {
    let w = worker(cx);
    let layout = w.runtime.layouts[layout as usize];
    let fields = std::slice::from_raw_parts(start, count as usize);
    if let Some(value) = Value::inline(layout, fields) {
        dst.write(value);
        return;
    }
    let fields: Box<[Value]> = fields.into();
    w.collect_if_wanted(fields.len() * size_of::<Value>(), top);
    dst.write(Value::Data(w.heap.alloc_data(layout, fields)));
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_new_list(
    cx: *mut Context,
    dst: *mut Value,
    start: *const Value,
    count: u64,
    top: *const Value,
) {
    let w = worker(cx);
    let items = std::slice::from_raw_parts(start, count as usize);
    w.collect_if_wanted(std::mem::size_of_val(items), top);
    let list = items.iter().cloned().collect();
    dst.write(Value::List(w.heap.alloc_list(list)));
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_index(
    cx: *mut Context,
    dst: *mut Value,
    list: *const Value,
    index: *const Value,
) -> i64 {
    let Value::Int(i) = &*index else {
        internal_error("Int", &*index);
    };
    let w = worker(cx);
    match native::index(&w.heap, &*list, *i) {
        Ok(v) => {
            dst.write(v);
            0
        }
        Err(message) => {
            w.fail(message);
            1
        }
    }
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_get_field(
    cx: *mut Context,
    dst: *mut Value,
    obj: *const Value,
    index: u64,
) {
    dst.write((*obj).field(&worker(cx).heap, index as usize));
}

/// Whether the enum value in `obj` is the variant numbered `tag`: 1 or 0.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_test_tag(cx: *mut Context, obj: *const Value, tag: u32) -> i64 {
    let Value::Data(data) = &*obj else {
        internal_error("Data", &*obj);
    };
    (worker(cx).heap.data(*data).0.tag == tag) as i64
}

#[no_mangle]
pub unsafe extern "C" fn aja_rt_add_str(
    cx: *mut Context,
    dst: *mut Value,
    a: *const Value,
    b: *const Value,
    top: *const Value,
) -> i64 {
    let (Value::Str(a), Value::Str(b)) = (&*a, &*b) else {
        internal_error("Str", &*a);
    };
    let w = worker(cx);
    let heap = &w.heap;
    let (a, b) = (heap.str(*a), heap.str(*b));
    if a.len() + b.len() > MAX_STR_LEN {
        let message = format!(
            "string too long: '+' would make a string of {} bytes, but the most is {MAX_STR_LEN}",
            a.len() + b.len()
        );
        w.fail(message);
        return 1;
    }
    let mut s = String::with_capacity(a.len() + b.len() + 1);
    s.push_str(a);
    s.push_str(b);
    // The operands are still in their registers.
    w.collect_if_wanted(s.len(), top);
    dst.write(Value::Str(w.heap.alloc_str(s)));
    0
}

/// Whether `a` and `b` are equal: 1 or 0.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_equal(cx: *mut Context, a: *const Value, b: *const Value) -> i64 {
    worker(cx).heap.equal(&*a, &*b) as i64
}

/// Whether `a` comes before `b`: 1 or 0.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_less(cx: *mut Context, a: *const Value, b: *const Value) -> i64 {
    worker(cx).heap.compare(&*a, &*b).is_lt() as i64
}

/// Whether `a` comes before `b` or is equal to it: 1 or 0.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_less_or_equal(
    cx: *mut Context,
    a: *const Value,
    b: *const Value,
) -> i64 {
    worker(cx).heap.compare(&*a, &*b).is_le() as i64
}

/// `a % b` for floats.
#[no_mangle]
pub extern "C" fn aja_rt_rem_float(a: f64, b: f64) -> f64 {
    a % b
}

// ---- Starting the program ---------------------------------------------------

/// What a native program's `main` calls: run the program whose metadata is
/// the `meta_len` bytes at `meta` and whose functions' code addresses are
/// the table at `code`, and return the process's exit status.
///
/// # Safety
///
/// The arguments must be what `aja build` generates.
#[no_mangle]
pub unsafe extern "C" fn aja_rt_main(
    argc: i32,
    argv: *const *const c_char,
    meta: *const u8,
    meta_len: usize,
    code: *const usize,
    enter: Enter,
) -> i32 {
    let args = (1..argc.max(0) as usize)
        .map(|i| CStr::from_ptr(*argv.add(i)).to_string_lossy().into_owned())
        .collect();
    native::set_args(args);

    let meta = Meta::decode(std::slice::from_raw_parts(meta, meta_len));
    // Error messages can point into the prelude.
    diagnostic::set_prelude(String::leak(meta.prelude.clone()));
    let code = std::slice::from_raw_parts(code, meta.functions.len() + meta.foreign.len());
    let mut files = Files::default();
    for (path, text) in &meta.files {
        files.add(path.as_str(), text.as_str());
    }
    let main_result = meta.main_result;
    let main = meta.main as usize;
    // Window systems such as Cocoa require calls on the process main thread.
    // In a program with C bindings, `main` runs only there, on worker 0,
    // while the tasks it spawns run on every worker.
    let pin = !meta.foreign.is_empty();
    let threads = threads();
    let (mut rt, mut heap) = load(meta, code, enter, threads);
    if pin {
        // `main` is the first task, so its id is 0, and as it isn't spawned
        // its id is never given to another.
        rt.queues.pin(0);
    }
    rt.epilogue = Some(Box::new(move |rt, outcome| {
        let result = outcome.and_then(|value| {
            // Every worker has stopped for good, so nothing changes objects.
            let heap = &rt.table;
            match (main_result, &value) {
                // `Result::Err` is the second variant.
                (Some(span), Value::Data(gc)) if heap.data(*gc).0.tag == 1 => {
                    let (_, fields) = heap.data(*gc);
                    Err(RuntimeError {
                        message: format!("main returned an error: {}", heap.repr(&fields[0])),
                        span: Some(span),
                        trace: Vec::new(),
                        notes: Vec::new(),
                    })
                }
                _ => Ok(()),
            }
        });
        // `main` isn't Rust's, so nothing else flushes what was printed.
        let _ = std::io::stdout().flush();
        match result {
            Ok(()) => 0,
            // As when the VM runs the program: whoever was reading has all
            // they wanted, and the status is that of a program stopped by
            // SIGPIPE.
            Err(error) if error.message == native::OUTPUT_CLOSED => 141,
            Err(error) => {
                let diagnostic = error.to_diagnostic_in(&files);
                eprint!("{}", diagnostic.render_in(&files, diagnostic::use_color()));
                1
            }
        }
    }));
    // Each collection stops every worker, so with several it is worth
    // letting more pile up first, as Go does.
    if threads > 1 {
        heap.set_min_threshold(MIN_SHARED_THRESHOLD);
    }
    // For `aja`'s own tests: collect at every allocation and end every
    // turn at its first safepoint, to flush out code that depends on when
    // either happens.
    if std::env::var_os("AJA_STRESS").is_some_and(|v| !v.is_empty()) {
        heap.stress = true;
        rt.slice = 1;
        rt.shared
            .get_mut()
            .unwrap_or_else(PoisonError::into_inner)
            .scheduler
            .stress = true;
    }
    // The runtime is never freed: the workers' threads use it until the
    // process exits.
    let rt: &'static Runtime = Box::leak(Box::new(rt));

    let outcome = run(rt, heap, main, threads);
    let epilogue = rt.epilogue.as_ref().expect("set above");
    epilogue(rt, outcome)
}

/// The least the heap grows to between collections, with several workers.
const MIN_SHARED_THRESHOLD: usize = 4 << 20;

/// How many workers run tasks: `AJA_THREADS`, or one for each of the
/// machine's cores.
fn threads() -> usize {
    std::env::var("AJA_THREADS")
        .ok()
        .and_then(|n| n.trim().parse().ok())
        .filter(|&n| n > 0)
        .unwrap_or_else(|| std::thread::available_parallelism().map_or(1, |n| n.get()))
}

/// Run the function in global `main` as the first task, and every task it
/// starts, on `threads` workers, until all have finished: returns what it
/// returned, or the error that stopped the program.
///
/// `heap` is the view of the heap the program was loaded with. Once the
/// program is over, every worker is stopped for good: when it ends with
/// tasks still waiting, their stacks can't be unwound, and the process is
/// about to exit anyway.
unsafe fn run(
    rt: &'static Runtime,
    heap: Heap,
    main: usize,
    threads: usize,
) -> Result<Value, RuntimeError> {
    {
        let Value::Fn(f) = rt.globals[main] else {
            unreachable!("'main' is a function");
        };
        let stack = rt.fiber(f);
        let mut shared = rt.lock();
        shared.scheduler.set_ready(Arc::new(Readier(rt)));
        shared.scheduler.set_worker(0, false);
        shared
            .scheduler
            .spawn(stack, None, None, Arc::from(Vec::new()));
    }
    std::thread::Builder::new()
        .name("aja timers".to_string())
        .spawn(move || keep_time(rt))
        .unwrap_or_else(|e| panic!("could not start the timer thread: {e}"));
    // Worker 0 starts last: when it runs on this thread, it runs until the
    // program ends.
    let on_this_thread = threads == 1 || rt.queues.has_pinned();
    for seat in (0..threads).rev() {
        let mut view = heap.share();
        view.set_blocking(Arc::new(Blocker { runtime: rt, seat }));
        let start = move || {
            let worker = Box::into_raw(Box::new(Worker {
                runtime: rt,
                seat,
                heap: view,
                c_arrays: Vec::new(),
                stack: Stack::default(),
                task: 0,
                locked: None,
                garbage: None,
                error: None,
                last_call: None,
                call_note: 0,
                call_base: std::ptr::null(),
                call_top: std::ptr::null(),
            }));
            // SAFETY: the worker is this thread's alone, and never
            // freed, since the tasks it ran may refer to it.
            unsafe { work(worker) }
        };
        if seat == 0 && on_this_thread {
            start();
        } else {
            std::thread::Builder::new()
                .name(format!("aja worker {seat}"))
                .spawn(start)
                .unwrap_or_else(|e| panic!("could not start a worker thread: {e}"));
        }
    }
    drop(heap);
    let mut shared = rt.lock();
    loop {
        if let Some(outcome) = shared.outcome.take() {
            return outcome;
        }
        shared = rt
            .finished
            .wait(shared)
            .unwrap_or_else(PoisonError::into_inner);
    }
}

/// What the timer thread does: wake the sleeping tasks whose time has come,
/// then wait precisely until the next is due, or until a task starts to
/// sleep, which may be sooner.
///
/// Busy workers wake sleepers too, at the end of each turn, but idle ones
/// wait on a condition variable, whose timeout is only as fine as the
/// system's timer: about 15 ms on Windows. So without this thread a short
/// sleep in an otherwise idle program would wake that late.
fn keep_time(rt: &'static Runtime) {
    loop {
        let next = {
            let mut shared = rt.lock();
            while shared.collecting && !shared.over {
                shared = rt
                    .changed
                    .wait(shared)
                    .unwrap_or_else(PoisonError::into_inner);
            }
            if shared.over {
                return;
            }
            // The tasks it wakes go to worker 0's queue, which the others
            // take from, but not to its next slot.
            shared.scheduler.set_worker(0, false);
            shared.scheduler.wake_due();
            shared.scheduler.next_timer()
        };
        rt.alarm.wait(next);
    }
}

/// What a worker's thread does: take a task from its queue, or another's,
/// run it for a turn, put it back, and again, until the program is over.
unsafe fn work(worker: *mut Worker) {
    let mut picks = 0u32;
    loop {
        let w = &mut *worker;
        let rt = w.runtime;
        rt.enter(w.seat);
        // Now and then, as Go does, wake the sleepers whose time has come
        // and the tasks whose sockets are ready, for a worker that never
        // runs out of tasks or ends a turn.
        picks = picks.wrapping_add(1);
        if picks.is_multiple_of(61) {
            w.shared().scheduler.wake_due();
            w.unlock();
        }
        w.seat().busy.fetch_add(1, SeqCst);
        let found = rt.queues.pop(w.seat).or_else(|| rt.queues.steal(w.seat));
        match found {
            Some(id) => {
                w.take_up(id);
                let fiber: *mut Fiber = &mut **w.stack.0.as_mut().expect("a task has a stack");
                w.seat().fiber.store(fiber, Relaxed);
                w.begin_turn();
                if !run_turn(worker, fiber) {
                    return;
                }
            }
            None => {
                w.seat().busy.fetch_add(1, SeqCst);
                w.seat().state.store(STOPPED, SeqCst);
                if !idle(worker) {
                    return;
                }
            }
        }
    }
}

/// What a worker that found no task does: wake the sleepers whose time
/// has come, and wait for a task, or for the network, or end the program
/// if no task will ever run again. Returns whether it goes on.
unsafe fn idle(worker: *mut Worker) -> bool {
    let w = &mut *worker;
    let rt = w.runtime;
    w.shared().scheduler.wake_due();
    // A task that can run is always in a queue or with a busy worker, and
    // none is queued without the lock but by a busy worker: so with no
    // worker busy, none in any queue, and no worker having become busy
    // meanwhile, none ever will be. The workers' counts are read one at a
    // time, so a worker could become busy just after its count is read,
    // and another just after taking a task, idle by the time its count is;
    // reading them all again shows the first.
    if rt.queues.any_for(w.seat) {
        w.unlock();
        return true;
    }
    let shared = w.locked.as_mut().expect("the lock is held");
    let until = shared.scheduler.next_timer();
    // A task in another's next slot, too new to take, runs there next:
    // waiting for it to be old enough would only spin.
    if let Some(id) = rt.queues.steal(w.seat) {
        // Taken: in its own queue, for the loop to run.
        rt.queues.push(w.seat, id);
        w.unlock();
        return true;
    }
    let net = shared.scheduler.net_waiting();
    let counts = || rt.seats.iter().map(|seat| seat.busy.load(SeqCst));
    let before: Vec<u64> = counts().collect();
    let idle = before.iter().all(|count| count % 2 == 0)
        && !rt.queues.any()
        && counts().eq(before.iter().copied());
    if idle && until.is_none() && !net {
        let outcome = if shared.scheduler.deadlocked() {
            // The task that last started to wait, if it still does.
            let last = rt.seats.iter().find_map(|seat| {
                let id = seat.last_waiter.load(Relaxed).checked_sub(1)?;
                rt.tasks.slot(id).is_waiting().then_some(id)
            });
            Err(rt.deadlock(&shared.scheduler, last))
        } else {
            Ok(shared.scheduler.take_results().swap_remove(0))
        };
        w.end_program(outcome);
        return false;
    }
    // Worker 0 doesn't wait on the network while others could, when it
    // has a pinned task: that task may be woken by others meanwhile, and
    // the program may end, and only a wait on `work` hears of either.
    let may_poll = !rt.queues.has_pinned() || rt.seats.len() == 1 || w.seat != 0;
    if net && may_poll && !shared.scheduler.is_polling() {
        let poll = shared.scheduler.start_poll(until);
        w.unlock();
        if let Some(mut poll) = poll {
            poll.wait();
            w.shared().scheduler.end_poll(poll);
            w.unlock();
        }
        return true;
    }
    // Another worker waits on the network instead: one that is idle, woken
    // for it, or one that is busy, which looks at the network now and then.
    if net && !may_poll && !shared.scheduler.is_polling() {
        rt.work.notify_one();
    }
    // Counted as idle before looking again, so that a worker queueing a
    // task after this looks sees it, and wakes this one.
    rt.idle.fetch_add(1, SeqCst);
    if rt.queues.any_for(w.seat) {
        rt.idle.fetch_sub(1, SeqCst);
        w.unlock();
        return true;
    }
    let shared = w.locked.take().expect("the lock is held");
    let shared = match until {
        Some(d) => {
            rt.work
                .wait_timeout(shared, d)
                .unwrap_or_else(PoisonError::into_inner)
                .0
        }
        None => rt.work.wait(shared).unwrap_or_else(PoisonError::into_inner),
    };
    rt.idle.fetch_sub(1, SeqCst);
    // A collection may have started while it waited.
    if shared.collecting || shared.over {
        drop(rt.wait_out(w.seat, shared));
    }
    true
}

/// Run the task whose fiber is `fiber`, the worker's, for a turn, and put
/// it back when it waits, ends its turn, or finishes. Returns whether the
/// program goes on.
unsafe fn run_turn(worker: *mut Worker, fiber: *mut Fiber) -> bool {
    // No reference to the worker is held while the task runs.
    let coroutine: *mut Coroutine<(), Yield, i64, Memory> =
        (*fiber).coroutine.as_mut().expect("a fiber has its code");
    let outcome = (*coroutine).resume(());

    let w = &mut *worker;
    let rt = w.runtime;
    let id = w.task;
    match outcome {
        CoroutineResult::Yield(Yield::EndTurn) => {
            w.put_down();
            rt.queues.push(w.seat, id);
            w.seat().busy.fetch_add(1, SeqCst);
            rt.wake_idle();
        }
        CoroutineResult::Yield(Yield::Wait) => {
            let slot = rt.tasks.slot(id);
            let n = slot.number();
            w.put_down();
            if !slot.parked() {
                // Woken as it switched away.
                rt.queues.push(w.seat, id);
                w.seat().busy.fetch_add(1, SeqCst);
                rt.wake_idle();
            } else {
                // Cancelled as it switched away: what cancelling it would
                // have done had it been down. Still busy
                // meanwhile, so that no worker finds every task waiting.
                if slot.cancel() == scheduler::Cancel::Requested {
                    w.shared().scheduler.wake_cancelled(id, n);
                    w.unlock();
                }
                w.seat().busy.fetch_add(1, SeqCst);
            }
        }
        CoroutineResult::Return(status @ (layout::STATUS_OK | layout::STATUS_STOPPED)) => {
            // The task's result is still in its first register meanwhile.
            let shared: *mut Shared = w.shared();
            // A cancelled task has left its last frame.
            let value = (status == layout::STATUS_OK).then(|| (*(*fiber).regs).clone());
            w.seat().fiber.store(std::ptr::null_mut(), Relaxed);
            (*shared).scheduler.retire(value, &mut w.heap, &mut w.stack);
            w.seat().last_waiter.store(0, Relaxed);
            w.seat().busy.fetch_add(1, SeqCst);
            w.unlock();
        }
        CoroutineResult::Return(_) => {
            let shared: *mut Shared = w.shared();
            let scheduler = &mut (*shared).scheduler;
            // No call led to the task's function, but a tail call may
            // have replaced it.
            w.trace((*fiber).regs, None);
            let mut error = w.error.take().expect("a failed task left its error");
            // Where the task was spawned, and the tasks it came from, lead
            // back to `main`.
            error.notes = scheduler
                .origin()
                .iter()
                .rev()
                .map(|&at| Note {
                    text: "in a task spawned at {}".to_string(),
                    places: vec![at],
                })
                .collect();
            w.end_program(Err(error));
            return false;
        }
    }
    w.seat().fiber.store(std::ptr::null_mut(), Relaxed);
    w.seat().state.store(STOPPED, SeqCst);
    true
}

/// Set up the runtime for the program `meta` describes: its globals (the
/// built-ins, native functions, and top-level functions) and string
/// literals.
fn load(meta: Meta, code: &[usize], enter: Enter, threads: usize) -> (Runtime, Heap) {
    let mut heap = Heap::new();
    // A packed struct's fields come before it, so each layout can point
    // at theirs. Compiled code writes the inline id of a packed struct as
    // its layout's number, so they are registered in order, before any
    // other layout can be.
    let mut made: Vec<Arc<Layout>> = Vec::with_capacity(meta.layouts.len());
    for l in meta.layouts {
        let packing = l.packing.map(|kinds| {
            let kinds = kinds
                .into_iter()
                .map(|k| match k {
                    crate::meta::FieldMeta::Leaf(leaf) => FieldKind::Leaf(leaf),
                    crate::meta::FieldMeta::Struct(n) => {
                        FieldKind::Struct(made[n as usize].clone())
                    }
                })
                .collect();
            Packing::new(kinds).expect("the compiler packed this struct")
        });
        made.push(Arc::new(Layout {
            name: l.name,
            tag: l.tag,
            packing,
            inline_id: Default::default(),
            fields: l
                .fields
                .map(|fields| fields.into_iter().map(Id::from).collect()),
        }));
    }
    let layouts: Vec<&'static Layout> = made.iter().map(Layout::pin).collect();
    for (n, layout) in layouts.iter().enumerate() {
        assert_eq!(
            layout.inline_id(),
            n as u32,
            "internal error: layouts were registered before the program's"
        );
    }

    let native = |name: &str| {
        if let Some(f) = Intrinsic::named(name) {
            return Value::Runtime(f);
        }
        let (name, f) = native::implementation(name)
            .unwrap_or_else(|| panic!("native function '{name}' has no implementation"));
        Value::Native(name, f)
    };
    let mut globals = vec![Value::Void; (meta.globals as usize).max(builtins::NAMES.len())];
    for (slot, name) in builtins::NAMES.iter().enumerate() {
        globals[slot] = native(name);
    }
    for (slot, name) in &meta.natives {
        globals[*slot as usize] = native(name);
    }
    let (code, bridges) = code.split_at(meta.functions.len());
    for ((slot, result), &address) in meta.foreign.into_iter().zip(bridges) {
        // SAFETY: codegen appends the generated C bridges in metadata order.
        let bridge = unsafe { std::mem::transmute::<usize, crate::foreign::Bridge>(address) };
        globals[slot as usize] =
            Value::Foreign(bridge, crate::foreign::Plan::load(result, &layouts));
    }

    let mut protos = Vec::new();
    let mut sites = Vec::new();
    for (f, &native) in meta.functions.into_iter().zip(code) {
        let proto = Arc::new(Proto {
            name: f.name.map(Id::from),
            signature: f.signature,
            arity: f.arity,
            num_regs: f.num_regs,
            code: Vec::new(),
            spans: Vec::new(),
            protos: Vec::new(),
            layouts: Vec::new(),
            captures: f.captures,
            call_names: HashMap::new(),
            cleanups: Vec::new(),
            deferred: Vec::new(),
            native,
        });
        if let Some(slot) = f.slot {
            let closure = heap.alloc_closure(Closure {
                proto: proto.clone(),
                upvalues: Box::new([]),
            });
            globals[slot as usize] = Value::Fn(closure);
        }
        protos.push(proto);
        sites.push(FnSites {
            spans: f.sites.into_iter().collect(),
            call_names: f
                .call_names
                .into_iter()
                .map(|(ip, name)| (ip, Id::from(name)))
                .collect(),
        });
    }

    let mut literals = Vec::new();
    for (n, s) in meta.literals {
        let n = n as usize;
        if n >= literals.len() {
            literals.resize(n + 1, Value::Void);
        }
        literals[n] = Value::Str(heap.alloc_str(s));
    }

    let scheduler = Scheduler::new();
    let tasks = scheduler.table().clone();
    let runtime = Runtime {
        shared: Mutex::new(Shared {
            scheduler,
            collecting: false,
            outcome: None,
            over: false,
        }),
        work: Condvar::new(),
        changed: Condvar::new(),
        mark: Mutex::new(MarkSlot {
            job: None,
            active: false,
        }),
        mark_cv: Condvar::new(),
        finished: Condvar::new(),
        stop: AtomicBool::new(false),
        seats: (0..threads)
            .map(|_| Seat {
                state: AtomicU8::new(STOPPED),
                busy: AtomicU64::new(0),
                last_waiter: AtomicUsize::new(0),
                fiber: AtomicPtr::new(std::ptr::null_mut()),
            })
            .collect(),
        queues: Queues::new(threads),
        tasks,
        idle: AtomicUsize::new(0),
        slice: scheduler::SLICE,
        table: *heap,
        globals,
        literals,
        protos,
        layouts,
        sites,
        library: meta
            .library
            .into_iter()
            .map(|id| Source::File(id as u16))
            .collect(),
        enter,
        epilogue: None,
        alarm: Alarm::new(),
    };
    (runtime, heap)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::mem::offset_of;

    #[test]
    fn the_context_is_laid_out_as_compiled_code_expects() {
        assert_eq!(
            offset_of!(Context, regs_limit),
            layout::RT_REGS_LIMIT as usize
        );
        assert_eq!(
            offset_of!(Context, stack_limit),
            layout::RT_STACK_LIMIT as usize
        );
        assert_eq!(
            offset_of!(Context, globals_ptr),
            layout::RT_GLOBALS as usize
        );
        assert_eq!(
            offset_of!(Context, literals_ptr),
            layout::RT_LITERALS as usize
        );
        assert_eq!(offset_of!(Context, budget), layout::RT_BUDGET as usize);
        assert_eq!(
            offset_of!(Context, deferred_calls),
            layout::RT_DEFERRED_CALLS as usize
        );
    }
}
