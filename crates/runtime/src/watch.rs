//! Watching files for `std::fs::watch`.
//!
//! Each watcher has a thread that looks over the file or directory tree
//! it watches every [`INTERVAL`], comparing each path's modification time
//! and size with what it saw last time. It sends what changed to the
//! [`Net`](super::net::Net) that owns the watcher, and wakes the poller, as
//! a connect's thread does; the scheduler then wakes the tasks waiting in
//! `watch_next`. So a task waiting for changes blocks only itself.
//!
//! Looking rather than asking the operating system to report changes
//! (inotify, kqueue, FSEvents, ReadDirectoryChangesW) works the same way
//! everywhere, and needs nothing linked into a native program beyond the C
//! library. It costs a look at each file a few times a second, and a change
//! takes up to [`INTERVAL`] to be seen. The operating systems' own reports
//! can replace it without changing what `std::fs` gives.

use std::{
    collections::{BTreeMap, HashMap},
    fs, io,
    path::{Path, PathBuf},
    sync::{
        atomic::{AtomicBool, Ordering},
        mpsc::Sender,
        Arc,
    },
    time::{Duration, SystemTime},
};

use polling::Poller;

use super::scheduler::TaskId;

/// How often a watcher looks for changes.
pub const INTERVAL: Duration = Duration::from_millis(200);

/// How a path changed.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Change {
    Created,
    Modified,
    Removed,
}

impl Change {
    /// The character `std::fs` reads a change's kind from, before its path.
    fn mark(self) -> char {
        match self {
            Change::Created => '+',
            Change::Modified => '~',
            Change::Removed => '-',
        }
    }

    /// One change after another to the same path, as one.
    fn then(self, next: Change) -> Option<Change> {
        match (self, next) {
            // It wasn't there before, and isn't now.
            (Change::Created, Change::Removed) => None,
            (Change::Created, _) => Some(Change::Created),
            (Change::Removed, Change::Created) => Some(Change::Modified),
            (_, next) => Some(next),
        }
    }
}

/// What a watcher's thread found, for watcher `id`.
pub type Found = (i64, Vec<(String, Change)>);

/// A watcher, in the [`Net`](super::net::Net)'s table.
pub struct Watch {
    /// Tells the thread to stop.
    stop: Arc<AtomicBool>,
    /// The changes not yet given to the program, by path.
    changes: BTreeMap<String, Change>,
    /// The tasks waiting for changes.
    pub waiters: Vec<TaskId>,
}

impl Watch {
    /// Start watching `root`, a file or a directory and everything under
    /// it, as watcher `id`. What changes from now on is sent on `found`.
    /// Fails if there is nothing at `root`.
    pub fn start(
        id: i64,
        root: &str,
        poller: Arc<Poller>,
        found: Sender<Found>,
    ) -> io::Result<Watch> {
        let root = PathBuf::from(root);
        // Taken now, so a change made as soon as this returns is seen.
        let mut seen = snapshot(&root)?;
        let stop = Arc::new(AtomicBool::new(false));
        let stopped = stop.clone();
        std::thread::Builder::new()
            .name(format!("aja watch {}", root.display()))
            .spawn(move || loop {
                std::thread::sleep(INTERVAL);
                if stopped.load(Ordering::Relaxed) {
                    return;
                }
                // A root that has gone has nothing under it, so everything
                // was removed; it comes back as created.
                let now = snapshot(&root).unwrap_or_default();
                let changes = diff(&seen, &now);
                seen = now;
                if changes.is_empty() {
                    continue;
                }
                // The program may have ended, and these with it.
                if found.send((id, changes)).is_err() {
                    return;
                }
                let _ = poller.notify();
            })?;
        Ok(Watch {
            stop,
            changes: BTreeMap::new(),
            waiters: Vec::new(),
        })
    }

    /// Add changes the thread found to those waiting to be given.
    pub fn add(&mut self, found: Vec<(String, Change)>) {
        for (path, change) in found {
            let merged = match self.changes.get(&path) {
                Some(&before) => before.then(change),
                None => Some(change),
            };
            match merged {
                Some(c) => self.changes.insert(path, c),
                None => self.changes.remove(&path),
            };
        }
    }

    pub fn has_changes(&self) -> bool {
        !self.changes.is_empty()
    }

    /// The changes waiting, each as its mark and path ("+docs/a.md"), in
    /// order of path; there are none waiting afterwards.
    pub fn take(&mut self) -> Vec<String> {
        std::mem::take(&mut self.changes)
            .into_iter()
            .map(|(path, change)| format!("{}{path}", change.mark()))
            .collect()
    }

    /// Stop the thread. It finishes within an [`INTERVAL`].
    pub fn stop(&self) {
        self.stop.store(true, Ordering::Relaxed);
    }
}

impl Drop for Watch {
    fn drop(&mut self) {
        self.stop();
    }
}

/// What a path looked like.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
struct Stamp {
    modified: Option<SystemTime>,
    len: u64,
    dir: bool,
}

/// Every path at or under `root`, and what it looked like. Fails only if
/// there is nothing at `root`; a path that can't be read under it, or that
/// goes while this looks, is left out. Symbolic links to directories aren't
/// followed, so a link back up the tree can't make this go on forever.
fn snapshot(root: &Path) -> io::Result<HashMap<PathBuf, Stamp>> {
    let mut seen = HashMap::new();
    let meta = fs::metadata(root)?;
    seen.insert(root.to_path_buf(), stamp(&meta));
    if meta.is_dir() {
        walk(root, &mut seen);
    }
    Ok(seen)
}

fn walk(dir: &Path, seen: &mut HashMap<PathBuf, Stamp>) {
    let Ok(entries) = fs::read_dir(dir) else {
        return;
    };
    for entry in entries.flatten() {
        let path = entry.path();
        let Ok(link) = entry.file_type() else {
            continue;
        };
        let Ok(meta) = fs::metadata(&path) else {
            continue;
        };
        seen.insert(path.clone(), stamp(&meta));
        if meta.is_dir() && !link.is_symlink() {
            walk(&path, seen);
        }
    }
}

fn stamp(meta: &fs::Metadata) -> Stamp {
    Stamp {
        modified: meta.modified().ok(),
        len: meta.len(),
        dir: meta.is_dir(),
    }
}

/// What changed between two snapshots, in order of path. A directory whose
/// entries change has a new modification time, but that is reported as the
/// entries' changes, not as the directory's.
fn diff(
    before: &HashMap<PathBuf, Stamp>,
    after: &HashMap<PathBuf, Stamp>,
) -> Vec<(String, Change)> {
    let name = |p: &Path| p.to_string_lossy().into_owned();
    let mut changes = Vec::new();
    for (path, now) in after {
        match before.get(path) {
            None => changes.push((name(path), Change::Created)),
            Some(then) if then.dir && now.dir => {}
            Some(then) if then != now => changes.push((name(path), Change::Modified)),
            Some(_) => {}
        }
    }
    for path in before.keys() {
        if !after.contains_key(path) {
            changes.push((name(path), Change::Removed));
        }
    }
    changes.sort_by(|a, b| a.0.cmp(&b.0));
    changes
}

#[cfg(test)]
mod tests {
    use super::*;

    fn stamp(len: u64, dir: bool) -> Stamp {
        Stamp {
            modified: None,
            len,
            dir,
        }
    }

    #[test]
    fn diff_finds_what_was_created_modified_and_removed() {
        let before = HashMap::from([
            (PathBuf::from("d"), stamp(0, true)),
            (PathBuf::from("d/same"), stamp(1, false)),
            (PathBuf::from("d/grew"), stamp(1, false)),
            (PathBuf::from("d/gone"), stamp(1, false)),
        ]);
        let after = HashMap::from([
            (PathBuf::from("d"), stamp(64, true)),
            (PathBuf::from("d/same"), stamp(1, false)),
            (PathBuf::from("d/grew"), stamp(2, false)),
            (PathBuf::from("d/new"), stamp(1, false)),
        ]);
        assert_eq!(
            diff(&before, &after),
            vec![
                ("d/gone".to_string(), Change::Removed),
                ("d/grew".to_string(), Change::Modified),
                ("d/new".to_string(), Change::Created),
            ]
        );
    }

    #[test]
    fn changes_to_one_path_merge() {
        let mut w = Watch {
            stop: Arc::new(AtomicBool::new(true)),
            changes: BTreeMap::new(),
            waiters: Vec::new(),
        };
        w.add(vec![
            ("a".into(), Change::Created),
            ("b".into(), Change::Removed),
        ]);
        w.add(vec![
            ("a".into(), Change::Modified),
            ("b".into(), Change::Created),
        ]);
        w.add(vec![("c".into(), Change::Created)]);
        w.add(vec![("c".into(), Change::Removed)]);
        assert_eq!(w.take(), vec!["+a", "~b"]);
        assert!(!w.has_changes());
    }
}
