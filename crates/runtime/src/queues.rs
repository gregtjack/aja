//! The workers' run queues, as in Go: each worker has a queue of its own
//! and a next slot, and one with nothing to run takes from the others'.
//!
//! A task that a running task wakes or spawns goes in its worker's next
//! slot, to run as soon as the running task waits or its turn ends; the
//! task the slot held before goes to the back of the worker's queue. So
//! two tasks that hand values back and forth stay on one thread rather
//! than waking another for each. Another worker takes a task from a next
//! slot only once it has waited there for [`STEAL_AFTER`], and takes half
//! of a queue at once, from its front.
//!
//! With one worker there is no next slot, and every task that becomes
//! runnable goes to the back of the one queue, so tasks run in the order
//! the VM runs them.
//!
//! One task can be pinned to worker 0, which a program with C bindings
//! runs on the process's main thread, since window systems want their
//! calls there. Once runnable, it waits in worker 0's held slot, which no
//! other worker takes from, and worker 0 runs it before anything else.

use std::{
    collections::VecDeque,
    sync::{
        atomic::{
            AtomicU64, AtomicUsize,
            Ordering::{AcqRel, Acquire, Relaxed, Release, SeqCst},
        },
        Mutex, PoisonError,
    },
    time::{Duration, Instant},
};

use crate::scheduler::{TaskId, STEAL_AFTER};

/// A worker's queue and next slot, on cache lines of their own (128 bytes
/// on Apple's chips), so that workers using their own don't slow others.
#[repr(align(128))]
struct Local {
    /// The task in the next slot, plus one; 0 for none.
    next: AtomicUsize,
    /// When it went there, in nanoseconds since the queues were made.
    next_at: AtomicU64,
    queue: Mutex<VecDeque<TaskId>>,
    /// How long `queue` is, to look at without its lock.
    len: AtomicUsize,
}

pub struct Queues {
    locals: Box<[Local]>,
    /// The task pinned to worker 0, plus one; 0 for none.
    pinned: usize,
    /// The pinned task, plus one, while it waits for worker 0; 0 while it
    /// runs or waits for something else.
    held: AtomicUsize,
    epoch: Instant,
    /// How long a task waits in a next slot before another worker may
    /// take it: [`STEAL_AFTER`], but for tests.
    steal_after: Duration,
}

impl Queues {
    pub fn new(workers: usize) -> Queues {
        Queues::with_steal_after(workers, STEAL_AFTER)
    }

    fn with_steal_after(workers: usize, steal_after: Duration) -> Queues {
        Queues {
            locals: (0..workers)
                .map(|_| Local {
                    next: AtomicUsize::new(0),
                    next_at: AtomicU64::new(0),
                    queue: Mutex::new(VecDeque::new()),
                    len: AtomicUsize::new(0),
                })
                .collect(),
            pinned: 0,
            held: AtomicUsize::new(0),
            epoch: Instant::now(),
            steal_after,
        }
    }

    /// Run task `id` only on worker 0, from now on.
    pub fn pin(&mut self, id: TaskId) {
        self.pinned = id + 1;
    }

    /// Whether a task is pinned to worker 0.
    pub fn has_pinned(&self) -> bool {
        self.pinned != 0
    }

    /// Whether task `id` is the one pinned to worker 0.
    pub fn is_pinned(&self, id: TaskId) -> bool {
        self.pinned == id + 1
    }

    fn nanos(&self) -> u64 {
        self.epoch.elapsed().as_nanos() as u64
    }

    /// Put task `id` in worker `worker`'s next slot. Returns the task that
    /// was there, which the caller queues. The pinned task goes in worker
    /// 0's held slot instead.
    pub fn put_next(&self, worker: usize, id: TaskId) -> Option<TaskId> {
        if self.is_pinned(id) {
            self.held.store(id + 1, SeqCst);
            return None;
        }
        let local = &self.locals[worker];
        local.next_at.store(self.nanos(), Relaxed);
        local.next.swap(id + 1, AcqRel).checked_sub(1)
    }

    /// Put task `id` at the back of worker `worker`'s queue; the pinned
    /// task in worker 0's held slot instead.
    pub fn push(&self, worker: usize, id: TaskId) {
        if self.is_pinned(id) {
            self.held.store(id + 1, SeqCst);
            return;
        }
        let local = &self.locals[worker];
        let mut queue = local.queue.lock().unwrap_or_else(PoisonError::into_inner);
        queue.push_back(id);
        local.len.store(queue.len(), SeqCst);
    }

    /// Take the next task of worker `worker`'s own: for worker 0 the
    /// pinned task first, then its next slot's, or the first in its queue.
    pub fn pop(&self, worker: usize) -> Option<TaskId> {
        if worker == 0 {
            if let Some(id) = self.held.swap(0, AcqRel).checked_sub(1) {
                return Some(id);
            }
        }
        let local = &self.locals[worker];
        if let Some(id) = local.next.swap(0, AcqRel).checked_sub(1) {
            return Some(id);
        }
        if local.len.load(Acquire) == 0 {
            return None;
        }
        let mut queue = local.queue.lock().unwrap_or_else(PoisonError::into_inner);
        let id = queue.pop_front();
        local.len.store(queue.len(), Release);
        id
    }

    /// Take a task for worker `worker` from another's queue, with half of
    /// the rest of that queue, which go in its own; or from another's next
    /// slot, once the task has waited there long enough.
    pub fn steal(&self, worker: usize) -> Option<TaskId> {
        let n = self.locals.len();
        for i in 1..n {
            let victim = &self.locals[(worker + i) % n];
            if victim.len.load(Acquire) > 0 {
                let taken: Vec<TaskId> = {
                    let mut queue = victim.queue.lock().unwrap_or_else(PoisonError::into_inner);
                    let half = queue.len().div_ceil(2);
                    let taken = queue.drain(..half).collect();
                    victim.len.store(queue.len(), Release);
                    taken
                };
                if let Some((&first, rest)) = taken.split_first() {
                    if !rest.is_empty() {
                        let local = &self.locals[worker];
                        let mut queue = local.queue.lock().unwrap_or_else(PoisonError::into_inner);
                        queue.extend(rest);
                        local.len.store(queue.len(), SeqCst);
                    }
                    return Some(first);
                }
            }
            let next = victim.next.load(Acquire);
            if next != 0 {
                let age = self.nanos().saturating_sub(victim.next_at.load(Relaxed));
                if Duration::from_nanos(age) >= self.steal_after
                    && victim
                        .next
                        .compare_exchange(next, 0, AcqRel, Acquire)
                        .is_ok()
                {
                    return Some(next - 1);
                }
            }
        }
        None
    }

    /// Whether worker `worker` has a task of its own to run.
    pub fn has_own(&self, worker: usize) -> bool {
        (worker == 0 && self.held.load(SeqCst) != 0) || self.has_shared(worker)
    }

    /// Whether worker `worker` has a task to run that another may take.
    fn has_shared(&self, worker: usize) -> bool {
        let local = &self.locals[worker];
        local.next.load(SeqCst) != 0 || local.len.load(SeqCst) != 0
    }

    /// Whether any worker has a task to run.
    pub fn any(&self) -> bool {
        (0..self.locals.len()).any(|w| self.has_own(w))
    }

    /// Whether there is a task that worker `worker` could run: one of its
    /// own, or one it could take from another, but not another's pinned
    /// task.
    pub fn any_for(&self, worker: usize) -> bool {
        (0..self.locals.len()).any(|w| {
            if w == worker {
                self.has_own(w)
            } else {
                self.has_shared(w)
            }
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_worker_takes_its_next_task_then_its_queue_in_order() {
        let queues = Queues::new(1);
        queues.push(0, 1);
        queues.push(0, 2);
        assert_eq!(queues.put_next(0, 3), None);
        assert_eq!(queues.put_next(0, 4), Some(3));
        assert_eq!(queues.pop(0), Some(4));
        assert_eq!(queues.pop(0), Some(1));
        assert_eq!(queues.pop(0), Some(2));
        assert_eq!(queues.pop(0), None);
        assert!(!queues.any());
    }

    #[test]
    fn an_idle_worker_takes_half_of_another_queue() {
        let queues = Queues::new(2);
        for id in 0..5 {
            queues.push(0, id);
        }
        assert_eq!(queues.steal(1), Some(0));
        assert_eq!(queues.pop(1), Some(1));
        assert_eq!(queues.pop(1), Some(2));
        assert_eq!(queues.pop(1), None);
        assert_eq!(queues.pop(0), Some(3));
    }

    #[test]
    fn a_task_in_a_next_slot_is_taken_only_once_it_has_waited() {
        let queues = Queues::with_steal_after(2, Duration::from_secs(3600));
        queues.put_next(0, 7);
        assert_eq!(queues.steal(1), None);
        assert_eq!(queues.pop(0), Some(7));
        let queues = Queues::with_steal_after(2, Duration::ZERO);
        queues.put_next(0, 7);
        assert_eq!(queues.steal(1), Some(7));
        assert!(!queues.any());
    }

    #[test]
    fn only_worker_0_takes_the_pinned_task_and_takes_it_first() {
        let mut queues = Queues::with_steal_after(2, Duration::ZERO);
        queues.pin(5);
        queues.push(0, 1);
        queues.push(1, 5);
        assert_eq!(queues.put_next(1, 5), None);
        assert!(queues.any() && queues.has_own(0) && !queues.has_own(1));
        assert!(queues.any_for(1));
        assert_eq!(queues.steal(1), Some(1));
        assert_eq!(queues.steal(1), None);
        assert!(!queues.any_for(1));
        assert_eq!(queues.pop(1), None);
        assert_eq!(queues.pop(0), Some(5));
        assert!(!queues.any());
    }
}
