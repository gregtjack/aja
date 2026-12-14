//! A precise wait that another thread can cut short, for the thread that
//! wakes a native program's sleeping tasks on time.
//!
//! A condition variable's timeout is only as fine as the system's timer:
//! on Windows that ticks every 15.6 ms unless a program asks for more, so
//! a task sleeping 3 ms there would wake about 12 ms late. So the wait uses
//! a high-resolution waitable timer on Windows, and a condition variable
//! elsewhere, whose timeouts are already fine.

use std::time::{Duration, Instant};

pub struct Alarm {
    imp: imp::Alarm,
}

impl Alarm {
    pub fn new() -> Alarm {
        Alarm {
            imp: imp::Alarm::new(),
        }
    }

    /// Wait for `timeout` to pass, or forever if it is `None`, unless
    /// [`ring`](Alarm::ring) is called first, or was since the last wait.
    pub fn wait(&self, timeout: Option<Duration>) {
        self.imp.wait(timeout.map(|d| Instant::now() + d));
    }

    /// End the current or next wait now.
    pub fn ring(&self) {
        self.imp.ring();
    }
}

impl Default for Alarm {
    fn default() -> Self {
        Alarm::new()
    }
}

#[cfg(windows)]
mod imp {
    use std::time::Instant;

    use windows_sys::Win32::{
        Foundation::{CloseHandle, HANDLE, WAIT_FAILED},
        System::Threading::{
            CancelWaitableTimer, CreateEventW, CreateWaitableTimerExW, SetEvent, SetWaitableTimer,
            WaitForMultipleObjects, WaitForSingleObject, CREATE_WAITABLE_TIMER_HIGH_RESOLUTION,
            INFINITE, TIMER_ALL_ACCESS,
        },
    };

    pub struct Alarm {
        timer: HANDLE,
        /// Auto-reset, so each ring ends one wait.
        rung: HANDLE,
    }

    // SAFETY: the handles are the kernel's, usable from any thread.
    unsafe impl Send for Alarm {}
    unsafe impl Sync for Alarm {}

    impl Alarm {
        pub fn new() -> Alarm {
            // SAFETY: plain calls with no pointers but null ones.
            unsafe {
                let mut timer = CreateWaitableTimerExW(
                    std::ptr::null(),
                    std::ptr::null(),
                    CREATE_WAITABLE_TIMER_HIGH_RESOLUTION,
                    TIMER_ALL_ACCESS,
                );
                // Before Windows 10 1803, only the ordinary kind exists.
                if timer.is_null() {
                    timer = CreateWaitableTimerExW(
                        std::ptr::null(),
                        std::ptr::null(),
                        0,
                        TIMER_ALL_ACCESS,
                    );
                }
                let rung = CreateEventW(std::ptr::null(), 0, 0, std::ptr::null());
                assert!(
                    !timer.is_null() && !rung.is_null(),
                    "could not create the runtime's timer: {}",
                    std::io::Error::last_os_error()
                );
                Alarm { timer, rung }
            }
        }

        pub fn wait(&self, deadline: Option<Instant>) {
            // SAFETY: the handles are open for as long as `self` is.
            unsafe {
                let Some(deadline) = deadline else {
                    WaitForSingleObject(self.rung, INFINITE);
                    return;
                };
                let left = deadline.saturating_duration_since(Instant::now());
                if left.is_zero() {
                    return;
                }
                // Negative: relative, in units of 100 ns.
                let due = -((left.as_nanos() / 100).max(1) as i64);
                if SetWaitableTimer(self.timer, &due, 0, None, std::ptr::null(), 0) == 0 {
                    // Without the timer, wait as coarsely as the system can.
                    let ms = left.as_millis().clamp(1, u32::MAX as u128 - 1) as u32;
                    WaitForSingleObject(self.rung, ms);
                    return;
                }
                let handles = [self.timer, self.rung];
                let woke = WaitForMultipleObjects(2, handles.as_ptr(), 0, INFINITE);
                debug_assert!(woke != WAIT_FAILED);
                CancelWaitableTimer(self.timer);
            }
        }

        pub fn ring(&self) {
            // SAFETY: the handle is open for as long as `self` is.
            unsafe {
                SetEvent(self.rung);
            }
        }
    }

    impl Drop for Alarm {
        fn drop(&mut self) {
            // SAFETY: the handles are this alarm's, and no wait uses them
            // once it is dropped.
            unsafe {
                CloseHandle(self.timer);
                CloseHandle(self.rung);
            }
        }
    }
}

#[cfg(not(windows))]
mod imp {
    use std::{
        sync::{Condvar, Mutex, PoisonError},
        time::Instant,
    };

    #[derive(Default)]
    pub struct Alarm {
        rung: Mutex<bool>,
        changed: Condvar,
    }

    impl Alarm {
        pub fn new() -> Alarm {
            Alarm::default()
        }

        pub fn wait(&self, deadline: Option<Instant>) {
            let mut rung = self.rung.lock().unwrap_or_else(PoisonError::into_inner);
            while !*rung {
                match deadline {
                    None => {
                        rung = self
                            .changed
                            .wait(rung)
                            .unwrap_or_else(PoisonError::into_inner);
                    }
                    Some(deadline) => {
                        let now = Instant::now();
                        if now >= deadline {
                            break;
                        }
                        rung = self
                            .changed
                            .wait_timeout(rung, deadline - now)
                            .unwrap_or_else(PoisonError::into_inner)
                            .0;
                    }
                }
            }
            *rung = false;
        }

        pub fn ring(&self) {
            *self.rung.lock().unwrap_or_else(PoisonError::into_inner) = true;
            self.changed.notify_one();
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::sync::Arc;

    #[test]
    fn a_wait_ends_on_time_and_not_much_later() {
        let alarm = Alarm::new();
        let mut late = Vec::new();
        for _ in 0..20 {
            let start = Instant::now();
            alarm.wait(Some(Duration::from_millis(3)));
            let took = start.elapsed();
            assert!(took >= Duration::from_millis(3), "woke early: {took:?}");
            late.push(took - Duration::from_millis(3));
        }
        late.sort();
        // Generous, for a loaded machine: the coarse timer would be ~12 ms.
        assert!(
            late[10] < Duration::from_millis(4),
            "median lateness {:?}",
            late[10]
        );
    }

    #[test]
    fn a_ring_ends_a_wait_early_even_one_not_started_yet() {
        let alarm = Arc::new(Alarm::new());
        alarm.ring();
        let start = Instant::now();
        alarm.wait(None);
        assert!(start.elapsed() < Duration::from_secs(1));
        let ringer = Arc::clone(&alarm);
        let t = std::thread::spawn(move || {
            std::thread::sleep(Duration::from_millis(20));
            ringer.ring();
        });
        let start = Instant::now();
        alarm.wait(Some(Duration::from_secs(30)));
        assert!(start.elapsed() < Duration::from_secs(10));
        t.join().unwrap();
    }
}
