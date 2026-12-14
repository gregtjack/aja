//! The tasks' slots, which any worker can reach without the scheduler's
//! lock: a slot never moves once made, as the heap's objects don't, and
//! what changes in one while other threads look is in its wait word.
//!
//! A task's *wait word* says where it is:
//! - **runnable**: running, or in a queue for its turn;
//! - **parking**: it has started to wait, and its worker hasn't yet put
//!   its stack down;
//! - **waiting**: its stack is down, and a waker must queue it.
//!
//! It also holds a flag that what the task waited for was done for it (a
//! receiver took the value it was sending, say), and how many times the
//! task has started to wait: its *wait number*. A waker names the wait it
//! ends by that number, so a stale one (a channel's record of a waiter
//! that was cancelled, or of a slot since given to another task) wakes
//! nothing. Only the waker whose compare-and-swap ends a wait queues the
//! task, and then only if its stack is down: a task woken while parking is
//! queued by its own worker once it has put its stack down, so no lock
//! need be held while a task switches away.
//!
//! The rest of a slot (the stack, the status of the last call, what the
//! task waits for) belongs to whoever has the task: the worker running
//! it, from the time it takes the task from a queue until it puts it back
//! or the task waits, and otherwise the scheduler, under its lock. What a
//! task waits for is written before its word says it is parking, so a
//! waker that sees that may read it.

use std::{
    cell::UnsafeCell,
    ptr,
    sync::atomic::{
        AtomicBool, AtomicPtr, AtomicU64, AtomicU8, AtomicUsize,
        Ordering::{AcqRel, Acquire, Relaxed, Release, SeqCst},
    },
};

use super::{TaskId, TaskStack, Wait};

/// How many slots are made at once, and the most chunks of them: at most
/// 2^24 tasks at once.
const CHUNK: usize = 1 << 10;
const CHUNKS: usize = 1 << 14;

const STATE: u64 = 0b11;
const RUNNABLE: u64 = 0;
const PARKING: u64 = 1;
const WAITING: u64 = 2;
const DONE: u64 = 0b100;
const NUMBER_SHIFT: u32 = 3;

fn number(word: u64) -> u64 {
    word >> NUMBER_SHIFT
}

/// Whether a task is cancelled (see `Scheduler::cancel_scope`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
#[repr(u8)]
pub enum Cancel {
    No = 0,
    /// Its scope was cancelled; it stops at its next safepoint or wait.
    Requested = 1,
    /// It is running its deferred code on the way out of its frames.
    Unwinding = 2,
}

/// One task's slot.
#[repr(align(128))]
pub struct Slot<S> {
    word: AtomicU64,
    cancel: AtomicU8,
    /// Whether its current wait is in deferred code, set before its word
    /// says it waits.
    deferred: AtomicBool,
    /// Its call stack, while it isn't running.
    pub(crate) stack: UnsafeCell<S>,
    /// How its last intrinsic that can fail went (see
    /// `std::native::status`), while it isn't running.
    pub(crate) status: UnsafeCell<(i64, String)>,
    /// What it is waiting for, while it waits.
    pub(super) waiting_on: UnsafeCell<Option<Wait>>,
}

impl<S: TaskStack> Slot<S> {
    fn new() -> Slot<S> {
        Slot {
            word: AtomicU64::new(0),
            cancel: AtomicU8::new(Cancel::No as u8),
            deferred: AtomicBool::new(false),
            stack: UnsafeCell::new(S::default()),
            status: UnsafeCell::new((0, String::new())),
            waiting_on: UnsafeCell::new(None),
        }
    }
}

impl<S> Slot<S> {
    /// The task's wait number.
    pub fn number(&self) -> u64 {
        number(self.word.load(Acquire))
    }

    /// Whether the task is waiting, or parking to.
    pub fn is_waiting(&self) -> bool {
        self.word.load(SeqCst) & STATE != RUNNABLE
    }

    /// Whether the task is waiting with its stack down.
    pub fn is_parked(&self) -> bool {
        self.word.load(SeqCst) & STATE == WAITING
    }

    /// The running task starts to wait for `what`: its next wait. Returns
    /// that wait's number, for its wakers.
    ///
    /// # Safety
    ///
    /// The caller has the task.
    pub unsafe fn start_wait(&self, what: Wait) -> u64 {
        *self.waiting_on.get() = Some(what);
        let n = self.number() + 1;
        // SeqCst, as `Scheduler::cancel_scope` must see this or be seen.
        self.word.store(n << NUMBER_SHIFT | PARKING, SeqCst);
        n
    }

    /// Note that the task's current wait is, or isn't, in deferred code.
    pub fn set_waits_in_deferred(&self, waits: bool) {
        self.deferred.store(waits, Relaxed);
    }

    /// Whether the task's current wait is in deferred code.
    pub fn waits_in_deferred(&self) -> bool {
        self.deferred.load(Relaxed)
    }

    /// The task's stack is down after it started to wait. Returns whether
    /// it still waits; if not, it was woken meanwhile, and the caller
    /// queues it.
    pub fn parked(&self) -> bool {
        let word = self.word.load(Acquire);
        if word & STATE != PARKING {
            return false;
        }
        // SeqCst, as `Scheduler::cancel_scope` must see this or be seen.
        self.word
            .compare_exchange(word, word & !STATE | WAITING, SeqCst, Acquire)
            .is_ok()
    }

    /// End the task's wait number `n`, if it is still waiting for it,
    /// marking what it waited for as done for it if `done`. Returns
    /// `None` if it wasn't waiting, or else whether its stack was down,
    /// so that the waker must queue it.
    pub fn wake(&self, n: u64, done: bool) -> Option<bool> {
        let mut word = self.word.load(Acquire);
        loop {
            let state = word & STATE;
            if number(word) != n || state == RUNNABLE {
                return None;
            }
            let woken = n << NUMBER_SHIFT | RUNNABLE | if done { DONE } else { 0 };
            match self.word.compare_exchange(word, woken, AcqRel, Acquire) {
                Ok(_) => return Some(state == WAITING),
                Err(now) => word = now,
            }
        }
    }

    /// Whether what the running task waited for was done for it, which
    /// then counts as over.
    pub fn take_done(&self) -> bool {
        let word = self.word.load(Acquire);
        if word & DONE == 0 {
            return false;
        }
        self.word.store(word & !DONE, Release);
        true
    }

    pub fn cancel(&self) -> Cancel {
        match self.cancel.load(SeqCst) {
            0 => Cancel::No,
            1 => Cancel::Requested,
            _ => Cancel::Unwinding,
        }
    }

    pub fn set_cancel(&self, cancel: Cancel) {
        self.cancel.store(cancel as u8, SeqCst);
    }

    /// Make the slot ready for a new task, keeping its wait number, so a
    /// waker of the task that had it finds it stale.
    ///
    /// # Safety
    ///
    /// The scheduler has the slot: no task is in it.
    pub(super) unsafe fn reset(&self) {
        let n = self.number() + 1;
        self.word.store(n << NUMBER_SHIFT | RUNNABLE, Release);
        self.cancel.store(Cancel::No as u8, Release);
        self.deferred.store(false, Relaxed);
        *self.waiting_on.get() = None;
        *self.status.get() = (0, String::new());
    }
}

/// Every task's slot, by [`TaskId`].
pub struct Table<S> {
    chunks: Box<[AtomicPtr<Slot<S>>]>,
    /// How many slots have been made: whole chunks.
    made: AtomicUsize,
    /// How many tasks have been asked to stop but haven't started to, so
    /// that checking for one costs nothing while there are none.
    requested: AtomicUsize,
    /// The task that last started to wait, until another finished, plus
    /// one; 0 for none.
    last_waiter: AtomicUsize,
}

// SAFETY: the slots are shared as the module's documentation says.
unsafe impl<S: Send> Send for Table<S> {}
unsafe impl<S: Send> Sync for Table<S> {}

impl<S: TaskStack> Table<S> {
    pub fn new() -> Table<S> {
        Table {
            chunks: (0..CHUNKS)
                .map(|_| AtomicPtr::new(ptr::null_mut()))
                .collect(),
            made: AtomicUsize::new(0),
            requested: AtomicUsize::new(0),
            last_waiter: AtomicUsize::new(0),
        }
    }

    /// Make sure task `id` has a slot. Only the scheduler, under its
    /// lock, makes slots.
    pub fn make(&self, id: TaskId) {
        while self.made.load(Relaxed) <= id {
            let chunk = self.made.load(Relaxed) / CHUNK;
            assert!(chunk < CHUNKS, "too many tasks at once");
            let slots: Box<[Slot<S>]> = (0..CHUNK).map(|_| Slot::new()).collect();
            self.chunks[chunk].store(Box::into_raw(slots).cast(), Release);
            self.made.fetch_add(CHUNK, Release);
        }
    }
}

impl<S> Table<S> {
    /// Task `id`'s slot, which must have been made.
    pub fn slot(&self, id: TaskId) -> &Slot<S> {
        let chunk = self.chunks[id / CHUNK].load(Acquire);
        debug_assert!(!chunk.is_null(), "task {id} has no slot");
        // SAFETY: a chunk, once made, stays until the table is dropped.
        unsafe { &*chunk.add(id % CHUNK) }
    }
}

impl<S> Table<S> {
    pub fn set_last_waiter(&self, id: TaskId) {
        self.last_waiter.store(id + 1, Relaxed);
    }

    pub fn clear_last_waiter(&self) {
        self.last_waiter.store(0, Relaxed);
    }

    pub fn last_waiter(&self) -> Option<TaskId> {
        self.last_waiter.load(Relaxed).checked_sub(1)
    }

    /// Whether task `id` has been asked to stop and hasn't started to.
    pub fn cancel_requested(&self, id: TaskId) -> bool {
        self.requested.load(Acquire) > 0 && self.slot(id).cancel() == Cancel::Requested
    }

    /// Ask task `id`, which hasn't been, to stop.
    pub fn request_cancel(&self, id: TaskId) {
        self.requested.fetch_add(1, SeqCst);
        self.slot(id).set_cancel(Cancel::Requested);
    }

    /// Task `id`, which was asked to, starts to stop: from now on it runs
    /// only its deferred code, which nothing cancels.
    pub fn start_unwinding(&self, id: TaskId) {
        let slot = self.slot(id);
        debug_assert_eq!(slot.cancel(), Cancel::Requested);
        slot.set_cancel(Cancel::Unwinding);
        // It may have been woken, then cancelled before its turn: the call
        // it was woken from never ran again, so what that call left to be
        // picked up must not reach the next call the deferred code makes.
        slot.take_done();
        self.requested.fetch_sub(1, SeqCst);
    }
}

impl<S: TaskStack> Default for Table<S> {
    fn default() -> Self {
        Self::new()
    }
}

impl<S> Drop for Table<S> {
    fn drop(&mut self) {
        for chunk in self.chunks.iter() {
            let chunk = chunk.load(Relaxed);
            if !chunk.is_null() {
                // SAFETY: made by `make` from a boxed slice of CHUNK slots.
                drop(unsafe { Box::from_raw(ptr::slice_from_raw_parts_mut(chunk, CHUNK)) });
            }
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[derive(Default)]
    struct NoStack;
    impl TaskStack for NoStack {
        fn waits_in_deferred(&self) -> bool {
            false
        }
    }

    #[test]
    fn a_waker_queues_a_task_only_once_its_stack_is_down() {
        let table = Table::<NoStack>::new();
        table.make(0);
        let slot = table.slot(0);
        // Woken while parking: its own worker queues it.
        let n = unsafe { slot.start_wait(Wait::Net) };
        assert_eq!(slot.wake(n, true), Some(false));
        assert!(!slot.parked());
        assert!(slot.take_done());
        assert!(!slot.take_done());
        // Woken once waiting: the waker queues it, and no other.
        let n = unsafe { slot.start_wait(Wait::Net) };
        assert!(slot.parked());
        assert_eq!(slot.wake(n, false), Some(true));
        assert_eq!(slot.wake(n, false), None);
        assert!(!slot.take_done());
    }

    #[test]
    fn a_stale_wake_wakes_nothing() {
        let table = Table::<NoStack>::new();
        table.make(CHUNK);
        let slot = table.slot(CHUNK);
        let old = unsafe { slot.start_wait(Wait::Net) };
        assert!(slot.parked());
        assert_eq!(slot.wake(old, false), Some(true));
        // It waits again, so the old record of it is stale.
        let n = unsafe { slot.start_wait(Wait::Net) };
        assert!(slot.parked());
        assert_eq!(slot.wake(old, false), None);
        // And so is one of a task that had the slot before.
        unsafe { slot.reset() };
        assert_eq!(slot.wake(n, false), None);
    }
}
