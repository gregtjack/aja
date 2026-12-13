//! Exploring schedules, for tests: what decides which task runs, and when
//! time passes, while a [`Schedule`] is followed. See the scheduler's
//! documentation for the method.

use std::{
    cmp::Reverse,
    collections::{BinaryHeap, VecDeque},
    time::{Duration, Instant},
};

use super::TaskId;

/// How much time passes with each step of an explored schedule: about
/// what a turn of a few safepoints takes, so a task that sleeps while
/// another computes wakes after a similar amount of work as it would
/// otherwise.
const STEP_TIME: Duration = Duration::from_micros(10);

/// How many steps in a row the running task can keep other tasks waiting
/// before its priority drops, so that every task gets to run.
const FAIR_STEPS: u64 = 1000;

/// A schedule to explore, chosen by a seed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub struct Schedule {
    /// What the random choices are made from: each task's priority, and
    /// the steps at which priorities change.
    pub seed: u64,
    /// How many times the running task's priority drops below every
    /// other's: one less than the depth of the bugs to look for.
    pub changes: u32,
    /// How many steps the run is expected to take, so that the changes
    /// can be spread over them; the steps a run of the same seed without
    /// changes took.
    pub steps: u64,
}

/// A schedule being followed.
pub(super) struct Explore {
    schedule: Schedule,
    /// For the tasks' priorities.
    rng: Rng,
    /// The steps at which the running task's priority drops, latest first.
    changes: Vec<u64>,
    /// How many steps the run has taken.
    pub steps: u64,
    /// The time when the run started, and how much has passed since.
    start: Instant,
    elapsed: Duration,
    /// How many steps in a row the running task has kept another waiting.
    streak: u64,
    /// The priority the last task to keep others waiting too long was
    /// given: below every random one, and above any a change gives.
    demoted: u64,
}

impl Explore {
    pub fn new(schedule: Schedule) -> Explore {
        // The changes are drawn from a stream of their own, so the tasks
        // have the same priorities with and without them.
        let mut rng = Rng(schedule.seed ^ 0x6a09_e667_f3bc_c909);
        let mut changes = Vec::new();
        let wanted = (schedule.changes as u64).min(schedule.steps);
        while (changes.len() as u64) < wanted {
            let at = 1 + rng.next() % schedule.steps;
            if !changes.contains(&at) {
                changes.push(at);
            }
        }
        changes.sort_unstable_by(|a, b| b.cmp(a));
        Explore {
            schedule,
            rng: Rng(schedule.seed),
            changes,
            steps: 0,
            start: Instant::now(),
            elapsed: Duration::ZERO,
            streak: 0,
            demoted: 1 << 63,
        }
    }

    /// Start the schedule again from its beginning, for a new run.
    pub fn restart(&mut self) {
        *self = Explore::new(self.schedule);
    }

    /// The priority of a new task: random, and above any that a change
    /// gives.
    pub fn priority(&mut self) -> u64 {
        self.rng.next() | 1 << 63
    }

    /// Take a step. Returns the running task's new priority, if this is a
    /// step at which it changes: lower than every task's so far, and than
    /// any later change gives.
    pub fn step(&mut self) -> Option<u64> {
        self.steps += 1;
        self.elapsed += STEP_TIME;
        if self.changes.last() == Some(&self.steps) {
            self.changes.pop();
            return Some(self.changes.len() as u64 + 1);
        }
        None
    }

    /// The running task has kept another waiting for one more step.
    /// Returns its new priority, if it has done so too long.
    pub fn starving(&mut self) -> Option<u64> {
        self.streak += 1;
        if self.streak < FAIR_STEPS {
            return None;
        }
        self.streak = 0;
        self.demoted -= 1;
        Some(self.demoted)
    }

    /// Another task is running now.
    pub fn switched(&mut self) {
        self.streak = 0;
    }

    /// The time now, as far as the run can tell.
    pub fn now(&self) -> Instant {
        self.start + self.elapsed
    }

    /// Let `time` pass.
    pub fn advance(&mut self, time: Duration) {
        self.elapsed += time;
    }
}

/// The tasks waiting for a turn.
pub(super) enum RunQueue {
    /// In the order they get one: the order they became ready.
    Fifo(VecDeque<TaskId>),
    /// By priority, highest first, while a schedule is explored. A task's
    /// priority doesn't change while it is in the queue, since only the
    /// running task's does.
    Priority(BinaryHeap<(u64, Reverse<TaskId>)>),
}

impl RunQueue {
    pub fn push(&mut self, id: TaskId, priority: u64) {
        match self {
            RunQueue::Fifo(queue) => queue.push_back(id),
            RunQueue::Priority(queue) => queue.push((priority, Reverse(id))),
        }
    }

    pub fn pop(&mut self) -> Option<TaskId> {
        match self {
            RunQueue::Fifo(queue) => queue.pop_front(),
            RunQueue::Priority(queue) => queue.pop().map(|(_, Reverse(id))| id),
        }
    }

    /// The highest priority of a task in the queue; `None` if it is empty,
    /// or isn't ordered by priority.
    pub fn highest(&self) -> Option<u64> {
        match self {
            RunQueue::Fifo(_) => None,
            RunQueue::Priority(queue) => queue.peek().map(|&(p, _)| p),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    pub fn len(&self) -> usize {
        match self {
            RunQueue::Fifo(queue) => queue.len(),
            RunQueue::Priority(queue) => queue.len(),
        }
    }

    pub fn clear(&mut self) {
        match self {
            RunQueue::Fifo(queue) => queue.clear(),
            RunQueue::Priority(queue) => queue.clear(),
        }
    }
}

/// A small, fast generator of random numbers (SplitMix64), the same for a
/// seed on every machine.
struct Rng(u64);

impl Rng {
    fn next(&mut self) -> u64 {
        self.0 = self.0.wrapping_add(0x9e37_79b9_7f4a_7c15);
        let mut z = self.0;
        z = (z ^ (z >> 30)).wrapping_mul(0xbf58_476d_1ce4_e5b9);
        z = (z ^ (z >> 27)).wrapping_mul(0x94d0_49bb_1331_11eb);
        z ^ (z >> 31)
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_seed_gives_the_same_schedule_every_time() {
        let schedule = Schedule {
            seed: 42,
            changes: 2,
            steps: 100,
        };
        let (mut a, mut b) = (Explore::new(schedule), Explore::new(schedule));
        for _ in 0..100 {
            assert_eq!(a.priority(), b.priority());
            assert_eq!(a.step(), b.step());
        }
    }

    #[test]
    fn changes_come_once_each_lowest_last() {
        let mut explore = Explore::new(Schedule {
            seed: 7,
            changes: 2,
            steps: 50,
        });
        let changes: Vec<u64> = (0..50).filter_map(|_| explore.step()).collect();
        assert_eq!(changes, [2, 1]);
    }

    #[test]
    fn changes_dont_change_priorities() {
        let with = |changes| {
            let mut explore = Explore::new(Schedule {
                seed: 3,
                changes,
                steps: 10,
            });
            (0..5).map(|_| explore.priority()).collect::<Vec<_>>()
        };
        assert_eq!(with(0), with(2));
    }

    #[test]
    fn a_task_that_keeps_others_waiting_drops_below_the_rest() {
        let mut explore = Explore::new(Schedule {
            seed: 1,
            changes: 1,
            steps: 1,
        });
        let random = explore.priority();
        let changed = explore.step().unwrap();
        let first = (0..FAIR_STEPS).find_map(|_| explore.starving()).unwrap();
        explore.switched();
        let second = (0..FAIR_STEPS).find_map(|_| explore.starving()).unwrap();
        assert!(changed < second && second < first && first < random);
    }

    #[test]
    fn time_passes_with_steps_and_waits() {
        let mut explore = Explore::new(Schedule {
            seed: 0,
            changes: 0,
            steps: 0,
        });
        let start = explore.now();
        explore.step();
        explore.advance(Duration::from_millis(5));
        assert_eq!(explore.now() - start, STEP_TIME + Duration::from_millis(5));
    }
}
