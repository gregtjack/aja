//! Asking the system for memory by the page, for what the allocator
//! isn't good at: the heap's table of objects, which reserves far more
//! address space than it uses, and tasks' stacks and registers, which are
//! large but mostly never touched.
//!
//! On Unix a page that is never touched is never backed by memory, so
//! [`commit`] can make a whole region usable straight away. Windows counts
//! every page that can be written (it "commits" it) against what memory
//! and the page file can hold, so there memory is made usable as it is
//! needed: by [`commit`], by the system as a stack grows into its guard
//! pages (see `Stack`), and, for a region set up with `lazy`, on the
//! first touch of each page.

use std::io;

/// The size of a page of memory, as the system gives it out.
pub fn page_size() -> usize {
    thread_local! {
        static PAGE: usize = sys::page_size();
    }
    PAGE.with(|page| *page)
}

/// `len` bytes of address space, none of it usable yet.
pub fn reserve(len: usize) -> io::Result<*mut u8> {
    sys::reserve(len)
}

/// Make the `len` bytes at `at`, in a reservation, readable and writable.
/// Pages that weren't usable before are zero.
///
/// # Safety
///
/// `at` and `len` must be page-aligned and inside a reservation.
pub unsafe fn commit(at: *mut u8, len: usize) -> io::Result<()> {
    sys::commit(at, len)
}

/// Give the `len` bytes at `at` back to the system: they read as zero
/// when next touched, where they are usable at all.
///
/// # Safety
///
/// `at` and `len` must be page-aligned and inside a reservation, and
/// nothing may be using that memory.
pub unsafe fn discard(at: *mut u8, len: usize) {
    sys::discard(at, len)
}

/// Give back the reservation of `len` bytes at `at`.
///
/// # Safety
///
/// `at` and `len` must be a whole reservation, made by [`reserve`], that
/// nothing uses any more.
pub unsafe fn release(at: *mut u8, len: usize) {
    sys::release(at, len)
}

#[cfg(unix)]
mod sys {
    use std::io;

    pub fn page_size() -> usize {
        // SAFETY: `sysconf` only reads.
        let page = unsafe { libc::sysconf(libc::_SC_PAGESIZE) } as usize;
        assert!(page.is_power_of_two() && page >= 4096);
        page
    }

    pub fn reserve(len: usize) -> io::Result<*mut u8> {
        // SAFETY: an anonymous mapping that nothing else refers to, with no
        // access: the system only counts what is made usable.
        let start = unsafe {
            libc::mmap(
                std::ptr::null_mut(),
                len,
                libc::PROT_NONE,
                libc::MAP_PRIVATE | libc::MAP_ANON,
                -1,
                0,
            )
        };
        if start == libc::MAP_FAILED {
            return Err(io::Error::last_os_error());
        }
        Ok(start.cast())
    }

    pub unsafe fn commit(at: *mut u8, len: usize) -> io::Result<()> {
        if libc::mprotect(at.cast(), len, libc::PROT_READ | libc::PROT_WRITE) != 0 {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    pub unsafe fn discard(at: *mut u8, len: usize) {
        libc::madvise(at.cast(), len, libc::MADV_DONTNEED);
    }

    pub unsafe fn release(at: *mut u8, len: usize) {
        libc::munmap(at.cast(), len);
    }
}

#[cfg(windows)]
mod sys {
    use std::io;

    use windows_sys::Win32::System::{
        Memory::{VirtualAlloc, VirtualFree, MEM_COMMIT, MEM_DECOMMIT, MEM_RELEASE, MEM_RESERVE},
        Memory::{PAGE_NOACCESS, PAGE_READWRITE},
        SystemInformation::{GetSystemInfo, SYSTEM_INFO},
    };

    pub fn page_size() -> usize {
        // SAFETY: `GetSystemInfo` only writes the struct it is given.
        let page = unsafe {
            let mut info: SYSTEM_INFO = std::mem::zeroed();
            GetSystemInfo(&mut info);
            info.dwPageSize as usize
        };
        assert!(page.is_power_of_two() && page >= 4096);
        page
    }

    pub fn reserve(len: usize) -> io::Result<*mut u8> {
        // SAFETY: a new reservation, which nothing else refers to.
        let start = unsafe { VirtualAlloc(std::ptr::null(), len, MEM_RESERVE, PAGE_NOACCESS) };
        if start.is_null() {
            return Err(io::Error::last_os_error());
        }
        Ok(start.cast())
    }

    pub unsafe fn commit(at: *mut u8, len: usize) -> io::Result<()> {
        if VirtualAlloc(at.cast(), len, MEM_COMMIT, PAGE_READWRITE).is_null() {
            return Err(io::Error::last_os_error());
        }
        Ok(())
    }

    pub unsafe fn discard(at: *mut u8, len: usize) {
        // Decommitted pages are zero when committed again. Pages in the
        // range that weren't committed are left as they are.
        VirtualFree(at.cast(), len, MEM_DECOMMIT);
    }

    pub unsafe fn release(at: *mut u8, _len: usize) {
        VirtualFree(at.cast(), 0, MEM_RELEASE);
    }
}

#[cfg(windows)]
pub use windows::{lazy, unlazy, Stack};

#[cfg(windows)]
mod windows {
    //! Windows has no overcommit, so what Unix gets from a mapping that is
    //! backed only where it is touched, Windows gets two ways:
    //!
    //! - A stack: the system grows a thread's stack into the guard pages
    //!   below what it has committed, if the thread's TEB says where the
    //!   stack is. Corosensei puts [`Stack`]'s fields in the TEB while a
    //!   task runs.
    //! - Anything else ([`lazy`]): an exception handler commits a page
    //!   of the region on the first access to it.

    use std::{
        collections::BTreeMap,
        sync::{Once, RwLock},
    };

    use windows_sys::Win32::{
        Foundation::EXCEPTION_ACCESS_VIOLATION,
        System::{
            Diagnostics::Debug::{
                AddVectoredExceptionHandler, EXCEPTION_CONTINUE_EXECUTION,
                EXCEPTION_CONTINUE_SEARCH, EXCEPTION_POINTERS,
            },
            Memory::{VirtualAlloc, MEM_COMMIT, PAGE_GUARD, PAGE_READWRITE},
            Threading::SetThreadStackGuarantee,
        },
    };

    use super::page_size;

    /// The regions set up with [`lazy`], by start, with their ends.
    static LAZY: RwLock<BTreeMap<usize, usize>> = RwLock::new(BTreeMap::new());

    /// Have the pages of `[start, end)`, which is reserved, committed as
    /// they are first touched.
    pub fn lazy(start: usize, end: usize) {
        static HANDLER: Once = Once::new();
        HANDLER.call_once(|| {
            // SAFETY: `commit_on_touch` is a handler that lives as long as
            // the program.
            let handle = unsafe { AddVectoredExceptionHandler(1, Some(commit_on_touch)) };
            assert!(!handle.is_null(), "could not add an exception handler");
        });
        LAZY.write()
            .unwrap_or_else(|e| e.into_inner())
            .insert(start, end);
    }

    /// Undo [`lazy`] for the region starting at `start`.
    pub fn unlazy(start: usize) {
        LAZY.write()
            .unwrap_or_else(|e| e.into_inner())
            .remove(&start);
    }

    /// Commit the page an access violation was in, if it is in a region
    /// set up with [`lazy`], and try the access again.
    unsafe extern "system" fn commit_on_touch(info: *mut EXCEPTION_POINTERS) -> i32 {
        let record = &*(*info).ExceptionRecord;
        if record.ExceptionCode != EXCEPTION_ACCESS_VIOLATION || record.NumberParameters < 2 {
            return EXCEPTION_CONTINUE_SEARCH;
        }
        let address = record.ExceptionInformation[1];
        let inside = {
            // Nothing touches a lazy region while holding the lock for
            // writing, so this can't wait on its own thread.
            let regions = LAZY.read().unwrap_or_else(|e| e.into_inner());
            regions
                .range(..=address)
                .next_back()
                .is_some_and(|(_, &end)| address < end)
        };
        if !inside {
            return EXCEPTION_CONTINUE_SEARCH;
        }
        let page = address & !(page_size() - 1);
        if VirtualAlloc(page as *const _, page_size(), MEM_COMMIT, PAGE_READWRITE).is_null() {
            return EXCEPTION_CONTINUE_SEARCH;
        }
        EXCEPTION_CONTINUE_EXECUTION
    }

    /// Where a stack in a reservation is, as the system wants to know it
    /// to grow the stack: the stack's committed pages are those from
    /// `limit` up to `base`, with guard pages below them.
    pub struct Stack {
        /// The lowest address of the reservation. The page there is never
        /// committed, so what overflows the stack faults.
        pub bottom: usize,
        pub base: usize,
        pub limit: usize,
        pub guarantee: usize,
    }

    impl Stack {
        /// Commit the stack's guard pages below `limit`, which must be
        /// page-aligned, with what is above it committed already.
        ///
        /// # Safety
        ///
        /// `bottom` to `base` must be a reserved region that nothing else
        /// uses.
        pub unsafe fn guard(bottom: usize, base: usize, limit: usize) -> std::io::Result<Stack> {
            let page = page_size();
            let guarantee = {
                // Passing 0 asks for the current value.
                let mut bytes = 0;
                SetThreadStackGuarantee(&mut bytes);
                (bytes as usize).max(page).next_multiple_of(page)
            };
            // Two pages, since a fault may be most of a page into one.
            let guard = 2 * page + guarantee;
            assert!(limit - guard > bottom, "the stack has room for its guard pages");
            let at = (limit - guard) as *const _;
            if VirtualAlloc(at, guard, MEM_COMMIT, PAGE_READWRITE | PAGE_GUARD).is_null() {
                return Err(std::io::Error::last_os_error());
            }
            Ok(Stack {
                bottom,
                base,
                limit,
                guarantee,
            })
        }
    }
}
