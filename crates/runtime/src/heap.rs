//! The VM's garbage-collected heap.
//!
//! Values that aren't scalars or inline structs (closures, the cells that hold
//! captured variables, boxed structs, enums, and strings) live here and are
//! referred to by a [`Gc`] handle. The collector is a precise, non-moving mark-and-sweep: the VM
//! knows exactly where every value is (registers, globals, call frames), so
//! it marks everything reachable from those roots and frees the rest,
//! cycles included.
//!
//! Strings are heap objects like any other, though they refer to nothing.
//! String literals are allocated once, when the code that uses them is
//! loaded, and stay alive as roots; strings built at runtime (by `+`) are
//! freed once unreachable.
//!
//! The collector is generational, without moving anything. New objects are
//! young, in a [`TaskHeap`]: a native program gives each task one, which
//! nothing outside the task points into, so the task collects it alone
//! ([`Heap::minor`]) without stopping any other thread, and frees what it
//! can't reach at once. Values that cross to another task (at `spawn`, a
//! `send`, or as a task's result) are promoted first, to the old
//! generation, as are survivors of a minor collection. The VM runs every
//! task on one thread, and uses one young heap for all of them.
//!
//! The old generation is marked incrementally, from a snapshot taken at a
//! short stop of every thread, in slices at later stops, with a barrier on
//! the few writes into objects that exist ([`Heap::major_step`]), and is
//! swept lazily as views take free slots.
//!
//! The collector runs only when the program allocates, at points where
//! every live value is in a register, global, or frame.
//!
//! The objects are in a [`Table`], in memory reserved once for as many as
//! the heap can hold, so an object never moves while it lives. Several
//! threads can use one heap, each through a [`Heap`] of its own, a view of
//! it ([`Heap::share`]): a view makes objects in slots it has taken from
//! the heap for itself, without a lock, and reads any object, which never
//! changes once made, and isn't freed while anything can reach it. The
//! objects that do change are changed by one thread at a time, which those
//! using them arrange: a cell by the task whose `var` it is, the state of a
//! scope, task, or channel under the lock of the scheduler that runs them.
//! A minor collection runs on the thread of the task whose heap it is,
//! while others run; major work runs only while every other view is
//! stopped. Either runs at a point where the program keeps no value
//! outside the roots it is given.

use std::{
    cell::UnsafeCell,
    cmp::Ordering,
    collections::{HashMap, HashSet},
    hash::{BuildHasher, DefaultHasher, Hash, Hasher, RandomState},
    ops::Deref,
    ptr::NonNull,
    sync::{
        atomic::{AtomicBool, AtomicIsize, AtomicU32, AtomicU64, AtomicUsize, Ordering::Relaxed},
        Arc, Mutex, MutexGuard, OnceLock, PoisonError,
    },
    time::{Duration, Instant},
};

use super::{
    buffer::Elements,
    bytecode::{Layout, Proto},
    hamt::Hamt,
    list::List,
    scheduler::TaskId,
    sorted::Tree,
    value::Value,
    vmem,
};

/// A handle to an object on the heap.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
#[repr(transparent)]
pub struct Gc(u32);

impl std::fmt::Display for Gc {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "#{}", self.0)
    }
}

/// A function value: compiled code plus the values it captured (a cell, for
/// a captured `var`).
pub struct Closure {
    pub proto: Arc<Proto>,
    pub upvalues: Box<[Value]>,
}

/// Both Aja and C borrow the same immutable bytes. Only strings passed to
/// C need to be checked for interior NULs, once across all workers.
struct HeapString {
    terminated: Box<str>,
    has_nul: OnceLock<bool>,
}

impl HeapString {
    fn text(&self) -> &str {
        &self.terminated[..self.terminated.len() - 1]
    }
}

enum Obj {
    Closure(Closure),
    /// A captured variable.
    Cell(Value),
    /// A struct or enum value. Its fields never change after it is made.
    Data(&'static Layout, Box<[Value]>),
    /// A string. Its contents never change after it is made.
    Str(HeapString),
    /// A list. It never changes after it is made, but shares parts with
    /// the lists made from it.
    List(List),
    /// A `Buffer`: elements that change in place. Only the task that made
    /// it uses it, until it finishes (see [`Table::reaches_cell`]).
    Buffer(Elements),
    /// An `Array`: a frozen buffer, which never changes.
    Array(Elements),
    /// A `std::collections::Map`, which never changes after it is made.
    Map(Hamt),
    /// A `std::collections::Set`: a map whose values are all `void`.
    Set(Hamt),
    /// A `std::collections::SortedMap`, which never changes after it is made.
    SortedMap(Tree),
    /// A `std::collections::SortedSet`: a sorted map whose values are all `void`.
    SortedSet(Tree),
    /// A `std::task::Scope`. Boxed, like the two below, so that every
    /// other object, and the slot each is in, isn't as big.
    Scope(Box<ScopeState>),
    /// A `std::task::Task`.
    Task(Box<TaskState>),
    /// A `std::channel` channel, behind a lock of its own: a native
    /// program's workers send and receive without the scheduler's.
    Channel(Box<Mutex<ChannelState>>),
}

/// What a `std::task::Scope` keeps track of.
#[derive(Debug, Default)]
pub struct ScopeState {
    /// How many of the tasks spawned in it haven't finished.
    pub live: usize,
    /// Whether its `scope` call has ended, so no more tasks can be spawned
    /// in it.
    pub ended: bool,
    /// The task waiting for the scope's tasks to finish, so it can end it.
    pub closer: Option<TaskId>,
    /// The task that opened it, whose `scope` call it is in.
    pub owner: TaskId,
    /// Whether it has been cancelled, so its tasks stop and any spawned in
    /// it from now on never start.
    pub cancelled: bool,
}

/// What a `std::channel` channel holds.
#[derive(Debug, Default)]
#[repr(align(128))]
pub struct ChannelState {
    /// How many values it holds before a send waits; 0 for one where each
    /// send waits for a receiver to take its value.
    pub capacity: usize,
    /// The values sent and not yet received, oldest first.
    pub buffer: std::collections::VecDeque<Value>,
    /// The tasks waiting to send, oldest first, each by the wait in which
    /// it started to (see `scheduler::table`), with what it is sending. A
    /// task that has stopped waiting since is stale, and skipped.
    pub senders: std::collections::VecDeque<(TaskId, u64, Value)>,
    /// The tasks waiting to receive, oldest first, as `senders` has them.
    pub receivers: std::collections::VecDeque<(TaskId, u64)>,
    /// Whether it has been closed, so nothing more can be sent.
    pub closed: bool,
}

/// What a `std::task::Task` keeps track of.
#[derive(Debug, Default)]
pub struct TaskState {
    /// What the task returned, once it has finished.
    pub result: Option<Value>,
    /// The tasks waiting for it to finish.
    pub joiners: Vec<TaskId>,
    /// Whether it was cancelled, and so finished without a result.
    pub cancelled: bool,
}

impl Obj {
    /// Roughly how many bytes making the object took, for deciding when to
    /// collect. For a list, that is the nodes it doesn't share with another
    /// list (usually the one it was made from), since a new version of a
    /// list costs only the few nodes it changed.
    fn size(&self) -> usize {
        size_of::<Option<Obj>>()
            + match self {
                Obj::Closure(c) => c.upvalues.len() * size_of::<Value>(),
                Obj::Cell(_) => 0,
                Obj::Data(_, fields) => fields.len() * size_of::<Value>(),
                Obj::Str(s) => s.terminated.len(),
                Obj::List(l) => l.unshared_bytes(),
                Obj::Buffer(e) | Obj::Array(e) => e.bytes(),
                Obj::Map(m) | Obj::Set(m) => m.unshared_bytes(),
                Obj::SortedMap(t) | Obj::SortedSet(t) => t.unshared_bytes(),
                Obj::Scope(_) => size_of::<ScopeState>(),
                Obj::Task(t) => size_of::<TaskState>() + t.joiners.len() * size_of::<TaskId>(),
                Obj::Channel(c) => {
                    let c = c.lock().unwrap_or_else(PoisonError::into_inner);
                    size_of::<ChannelState>()
                        + (c.buffer.len() + c.senders.len() + c.receivers.len())
                            * size_of::<Value>()
                }
            }
    }

    /// The bytes of the object itself, leaving a list/map/tree's nodes to
    /// be counted as the major marker walks them.
    fn size_without_nodes(&self) -> usize {
        size_of::<Option<Obj>>()
            + match self {
                Obj::Closure(c) => c.upvalues.len() * size_of::<Value>(),
                Obj::Cell(_) => 0,
                Obj::Data(_, fields) => fields.len() * size_of::<Value>(),
                Obj::Str(s) => s.terminated.len(),
                Obj::List(_)
                | Obj::Map(_)
                | Obj::Set(_)
                | Obj::SortedMap(_)
                | Obj::SortedSet(_) => 0,
                Obj::Buffer(e) | Obj::Array(e) => e.bytes(),
                Obj::Scope(_) => size_of::<ScopeState>(),
                Obj::Task(t) => size_of::<TaskState>() + t.joiners.len() * size_of::<TaskId>(),
                // Don't lock a channel here: a barrier may hold its lock.
                Obj::Channel(_) => size_of::<ChannelState>(),
            }
    }
}

/// Collect once the heap uses this many bytes, at the least: about a
/// thousand small objects.
const MIN_THRESHOLD: usize = 64 << 10;

/// How many bytes a task heap's young objects take before it collects
/// them. Smaller makes each minor collection shorter, but promotes more
/// that dies soon after: at 64 KiB, building a large map promoted each
/// version of its spine, and ran twice as long as at 256 KiB, where a
/// minor collection still takes well under a millisecond.
const YOUNG_BUDGET: usize = 256 << 10;

/// A slot reserved by a view, not yet holding an object. It is never a
/// collection cycle, so sweeping skips it.
const RESERVED: u32 = u32::MAX;

/// Slot flag: the object is in the old generation.
const OLD: u32 = 1;
/// Slot flag: the old object has been written since its last scan.
const REMEMBERED: u32 = 2;
/// Slot flag: the object can reach no cell (see [`Table::reaches_cell`]).
const CELL_FREE: u32 = 4;
/// Slot flag: the young object was marked by its task heap's minor
/// collection that is under way.
const MINOR: u32 = 8;
/// The low flag bits; the major cycle colour lives above them.
const FLAGS_MASK: u32 = OLD | REMEMBERED | CELL_FREE | MINOR;
const MAJOR_SHIFT: u32 = 4;

fn major_bits(flags: u32) -> u32 {
    flags >> MAJOR_SHIFT
}

fn with_major(flags: u32, color: u32) -> u32 {
    (flags & FLAGS_MASK) | (color << MAJOR_SHIFT)
}

/// How many values of a buffer share a remembered card.
const CARD: usize = 64;

/// Under stress, run a major collection every this many collections.
const STRESS_MAJOR_EVERY: usize = 16;

/// The next collection or scan cycle for marking slots and nodes.
static NEXT_MARK: AtomicU32 = AtomicU32::new(1);
/// The next tag for a task heap's young objects (see [`Slot::owner`]).
static NEXT_TAG: AtomicU32 = AtomicU32::new(1);

fn next_tag() -> u32 {
    loop {
        let tag = NEXT_TAG.fetch_add(1, Relaxed);
        if tag != 0 && tag != RESERVED {
            return tag;
        }
    }
}
/// The cycle nodes made now carry as their birth cycle.
static CURRENT_BIRTH: AtomicU32 = AtomicU32::new(0);

pub(crate) fn current_birth() -> u32 {
    CURRENT_BIRTH.load(Relaxed)
}

fn next_mark() -> u32 {
    loop {
        let cycle = NEXT_MARK.fetch_add(1, Relaxed);
        if cycle != 0 && cycle != RESERVED {
            return cycle;
        }
    }
}

/// The longest string, in bytes. Lengths fit in an `int`.
pub const MAX_STR_LEN: usize = i32::MAX as usize;

/// The most objects a heap can hold at once.
const MAX_OBJECTS: usize = 1 << 30;

/// The memory reserved for a heap's objects, by handle. It is reserved
/// once, for [`MAX_OBJECTS`], and made usable as the heap grows, so an
/// object stays where it is for as long as it lives, and a reference to it
/// stays good however many objects are made after it.
///
/// Reading an object (all of this type's methods) is safe from any thread
/// while other views make objects; see the module's documentation. A
/// `Table` is a pointer to the memory, copied freely; the views of the
/// heap own the memory, and one must outlive the copies.
#[derive(Clone, Copy)]
pub struct Table {
    slots: NonNull<Slot>,
}

/// An object's place in the table.
struct Slot {
    /// The object; `None` for a free slot, or one never used.
    obj: UnsafeCell<Option<Obj>>,
    /// For a young object, the tag of the task heap it belongs to (see
    /// [`TaskHeap`]); [`RESERVED`] for a slot a view has taken but not yet
    /// filled; 0 for an old object, or a slot never used.
    owner: AtomicU32,
    /// Generation and scan bits, and the major cycle colour this slot was
    /// marked with.
    flags: AtomicU32,
}

// SAFETY: an object is read by several threads only while nothing changes
// it, and changed by one at a time (see the module's documentation), but
// for a channel's state, which is behind a lock. The marks are used only
// by the collector, while every other view is stopped.
unsafe impl Send for Table {}
unsafe impl Sync for Table {}

impl Table {
    /// Whether `value` can reach a cell: a `var` that a closure captured.
    /// A `Task` and a `Scope` are handles to share, so what is behind them
    /// doesn't count. Each object found to reach none is remembered, so
    /// asking again about it, or about a value that holds it, takes a step.
    /// Several threads may ask at once: an object is marked only once
    /// everything it reaches has been found to reach no cell.
    pub fn reaches_cell(&self, value: &Value) -> bool {
        let mut work: Vec<Gc> = value.handle().into_iter().collect();
        let mut visited = HashSet::new();
        let cycle = next_mark();
        while let Some(gc) = work.pop() {
            if self.slot(gc).flags.load(Relaxed) & CELL_FREE != 0 || !visited.insert(gc.0) {
                continue;
            }
            let mut add = |v: &Value| work.extend(v.handle());
            match self.get(gc) {
                // A buffer changes in place, so it belongs to one task,
                // as a `var` does.
                Obj::Cell(_) | Obj::Buffer(_) => return true,
                Obj::Array(e) => e.values().iter().for_each(&mut add),
                Obj::Closure(c) => c.upvalues.iter().for_each(&mut add),
                Obj::Data(_, fields) => fields.iter().for_each(&mut add),
                Obj::List(l) => {
                    l.visit_unseen(cycle, 0, add);
                }
                Obj::Map(m) | Obj::Set(m) => {
                    m.visit_unseen(cycle, 0, add);
                }
                Obj::SortedMap(t) | Obj::SortedSet(t) => {
                    t.visit_unseen(cycle, 0, add);
                }
                // Handles to share. What is sent on a channel was checked
                // when it was sent.
                Obj::Str(_) | Obj::Scope(_) | Obj::Task(_) | Obj::Channel(_) => {}
            }
        }
        for i in visited {
            self.slot(Gc(i)).flags.fetch_or(CELL_FREE, Relaxed);
        }
        false
    }

    /// The state of channel `gc`, locked.
    pub fn lock_channel(&self, gc: Gc) -> MutexGuard<'_, ChannelState> {
        match self.get(gc) {
            Obj::Channel(c) => c.lock().unwrap_or_else(PoisonError::into_inner),
            _ => panic!("internal error: object {gc} is not a channel"),
        }
    }

    /// The memory for a new heap's objects, none of it usable yet.
    fn reserve() -> Table {
        // The system only counts what `Heap::grow` makes usable.
        let start = vmem::reserve(Table::bytes(MAX_OBJECTS))
            .unwrap_or_else(|e| panic!("could not reserve memory for the heap: {e}"));
        Table {
            slots: NonNull::new(start.cast()).expect("a mapping isn't at 0"),
        }
    }

    /// How many bytes `count` slots take.
    fn bytes(count: usize) -> usize {
        count * size_of::<Slot>()
    }

    fn slot(&self, gc: Gc) -> &Slot {
        // SAFETY: a handle is to a slot the heap has made usable, since the
        // heap made it.
        unsafe { &*self.slots.as_ptr().add(gc.0 as usize) }
    }

    fn get(&self, gc: Gc) -> &Obj {
        // SAFETY: the object is reachable, so not being changed.
        match unsafe { &*self.slot(gc).obj.get() } {
            Some(obj) => obj,
            None => panic!("internal error: object {gc} was used after being freed"),
        }
    }

    pub fn closure(&self, gc: Gc) -> &Closure {
        match self.get(gc) {
            Obj::Closure(c) => c,
            _ => panic!("internal error: object {gc} is not a closure"),
        }
    }

    pub fn cell(&self, gc: Gc) -> &Value {
        match self.get(gc) {
            Obj::Cell(v) => v,
            _ => panic!("internal error: object {gc} is not a cell"),
        }
    }

    /// A struct or enum value's layout and fields.
    pub fn data(&self, gc: Gc) -> (&Layout, &[Value]) {
        match self.get(gc) {
            Obj::Data(layout, fields) => (layout, fields),
            _ => panic!("internal error: object {gc} is not a struct or enum value"),
        }
    }

    fn string(&self, gc: Gc) -> &HeapString {
        match self.get(gc) {
            Obj::Str(s) => s,
            _ => panic!("internal error: object {gc} is not a string"),
        }
    }

    pub fn str(&self, gc: Gc) -> &str {
        self.string(gc).text()
    }

    pub(crate) fn c_string(&self, gc: Gc) -> Result<*const std::ffi::c_char, String> {
        let s = self.string(gc);
        if *s.has_nul.get_or_init(|| s.text().as_bytes().contains(&0)) {
            return Err("a C string cannot contain a NUL byte".into());
        }
        Ok(s.terminated.as_ptr().cast())
    }

    /// The elements of a buffer or an array.
    pub fn elements(&self, gc: Gc) -> &Elements {
        match self.get(gc) {
            Obj::Buffer(e) | Obj::Array(e) => e,
            _ => panic!("internal error: object {gc} is not a buffer or array"),
        }
    }

    pub fn list(&self, gc: Gc) -> &List {
        match self.get(gc) {
            Obj::List(l) => l,
            _ => panic!("internal error: object {gc} is not a list"),
        }
    }

    /// The tree of a sorted map or a sorted set.
    pub fn tree(&self, gc: Gc) -> &Tree {
        match self.get(gc) {
            Obj::SortedMap(t) | Obj::SortedSet(t) => t,
            _ => panic!("internal error: object {gc} is not a sorted map or set"),
        }
    }

    /// The keys and values of a sorted map or set, in order: key, value,
    /// key, value, ...
    fn sorted_entries(&self, gc: Gc) -> Vec<Value> {
        let mut out = Vec::new();
        self.tree(gc).for_each(|k, v| {
            out.push(k.clone());
            out.push(v.clone());
        });
        out
    }

    /// The trie of a map or a set.
    pub fn hamt(&self, gc: Gc) -> &Hamt {
        match self.get(gc) {
            Obj::Map(m) | Obj::Set(m) => m,
            _ => panic!("internal error: object {gc} is not a map or set"),
        }
    }

    /// Whether two values of the same type are equal, comparing structs and
    /// enums field by field. Iterative, so long lists can't overflow the stack.
    ///
    /// A value isn't taken to equal itself without looking inside: one
    /// that holds a NaN doesn't, since NaN equals nothing.
    pub fn equal(&self, a: &Value, b: &Value) -> bool {
        let mut work = vec![(a.clone(), b.clone())];
        while let Some((a, b)) = work.pop() {
            let same = match (&a, &b) {
                (Value::Inline(x, a), Value::Inline(y, b)) => {
                    // Preserve NaN and signed-zero semantics.
                    work.extend(x.fields(a).zip(y.fields(b)));
                    true
                }
                (Value::Data(x), Value::Data(y)) => {
                    let ((lx, fx), (ly, fy)) = (self.data(*x), self.data(*y));
                    if lx.tag != ly.tag {
                        return false;
                    }
                    work.extend(fx.iter().cloned().zip(fy.iter().cloned()));
                    true
                }
                (Value::Int(x), Value::Int(y)) => x == y,
                (Value::UInt(x), Value::UInt(y)) => x == y,
                (Value::Float(x), Value::Float(y)) => x == y,
                (Value::F32(x), Value::F32(y)) => x == y,
                (Value::Bool(x), Value::Bool(y)) => x == y,
                (Value::Str(x), Value::Str(y)) => x == y || self.str(*x) == self.str(*y),
                (Value::List(x), Value::List(y)) => {
                    let (lx, ly) = (self.list(*x), self.list(*y));
                    if lx.len() != ly.len() {
                        return false;
                    }
                    work.extend(lx.iter().cloned().zip(ly.iter().cloned()));
                    true
                }
                (Value::Array(x), Value::Array(y)) => {
                    let (ex, ey) = (self.elements(*x), self.elements(*y));
                    if ex.len() != ey.len() {
                        return false;
                    }
                    work.extend(ex.iter().zip(ey.iter()));
                    true
                }
                (Value::Map(x), Value::Map(y)) | (Value::Set(x), Value::Set(y)) => {
                    // Equal maps can have differently shaped tries, so each
                    // key of one is looked up in the other.
                    let (mx, my) = (self.hamt(*x), self.hamt(*y));
                    if mx.len() != my.len() {
                        return false;
                    }
                    let mut pairs = Vec::new();
                    let mut all = true;
                    mx.for_each(|k, v| {
                        if !all {
                            return;
                        }
                        match my.get(self.hash(k), k, &|a, b| self.equal(a, b)) {
                            Some(w) => pairs.push((v.clone(), w.clone())),
                            None => all = false,
                        }
                    });
                    if !all {
                        return false;
                    }
                    work.extend(pairs);
                    true
                }
                // In key order, equal sorted maps have equal entries in
                // turn, whatever the shapes of their trees.
                (Value::SortedMap(x), Value::SortedMap(y))
                | (Value::SortedSet(x), Value::SortedSet(y)) => {
                    let (ex, ey) = (self.sorted_entries(*x), self.sorted_entries(*y));
                    if ex.len() != ey.len() {
                        return false;
                    }
                    work.extend(ex.into_iter().zip(ey));
                    true
                }
                (Value::Void, Value::Void) => true,
                // A scope or task is equal only to itself, as is a buffer,
                // which changes.
                (Value::Buffer(x), Value::Buffer(y))
                | (Value::Scope(x), Value::Scope(y))
                | (Value::Task(x), Value::Task(y))
                | (Value::Channel(x), Value::Channel(y)) => x == y,
                // The type checker only allows `==` on types made of the above.
                _ => panic!("internal error: comparing {a:?} with {b:?}"),
            };
            if !same {
                return false;
            }
        }
        true
    }

    /// How two values of the same `Ord` type compare: ints and strings in
    /// their natural order (strings by code point), `false` before `true`,
    /// struct fields and tuple parts in turn, an enum's variants in the
    /// order they are declared and then their values, and lists value by
    /// value, a shorter list first if one is the start of the other.
    /// Iterative, so long lists can't overflow the stack.
    pub fn compare(&self, a: &Value, b: &Value) -> Ordering {
        enum Work {
            Values(Value, Value),
            /// After comparing the values two lists share, their lengths.
            Lengths(usize, usize),
        }
        let mut work = vec![Work::Values(a.clone(), b.clone())];
        while let Some(w) = work.pop() {
            let (a, b) = match w {
                Work::Lengths(x, y) => match x.cmp(&y) {
                    Ordering::Equal => continue,
                    o => return o,
                },
                Work::Values(a, b) => (a, b),
            };
            let order = match (&a, &b) {
                (Value::Inline(x, a), Value::Inline(y, b)) => {
                    work.extend(
                        x.fields(a)
                            .zip(y.fields(b))
                            .rev()
                            .map(|(x, y)| Work::Values(x, y)),
                    );
                    Ordering::Equal
                }
                (Value::Data(x), Value::Data(y)) if x == y => Ordering::Equal,
                (Value::Data(x), Value::Data(y)) => {
                    let ((lx, fx), (ly, fy)) = (self.data(*x), self.data(*y));
                    match lx.tag.cmp(&ly.tag) {
                        Ordering::Equal => {
                            // Pushed last to first, so the first is compared first.
                            work.extend(
                                fx.iter()
                                    .cloned()
                                    .zip(fy.iter().cloned())
                                    .rev()
                                    .map(|(x, y)| Work::Values(x, y)),
                            );
                            Ordering::Equal
                        }
                        o => o,
                    }
                }
                (Value::Int(x), Value::Int(y)) => x.cmp(y),
                (Value::UInt(x), Value::UInt(y)) => x.cmp(y),
                (Value::Bool(x), Value::Bool(y)) => x.cmp(y),
                (Value::Str(x), Value::Str(y)) if x == y => Ordering::Equal,
                // UTF-8 bytes sort in the order of the code points they encode.
                (Value::Str(x), Value::Str(y)) => self.str(*x).cmp(self.str(*y)),
                (Value::List(x), Value::List(y)) | (Value::Array(x), Value::Array(y)) if x == y => {
                    Ordering::Equal
                }
                (Value::Array(x), Value::Array(y)) => {
                    let (ex, ey) = (self.elements(*x), self.elements(*y));
                    work.push(Work::Lengths(ex.len(), ey.len()));
                    let pairs: Vec<Work> = ex
                        .iter()
                        .zip(ey.iter())
                        .map(|(x, y)| Work::Values(x, y))
                        .collect();
                    work.extend(pairs.into_iter().rev());
                    Ordering::Equal
                }
                (Value::List(x), Value::List(y)) => {
                    let (lx, ly) = (self.list(*x), self.list(*y));
                    work.push(Work::Lengths(lx.len(), ly.len()));
                    let pairs: Vec<Work> = lx
                        .iter()
                        .cloned()
                        .zip(ly.iter().cloned())
                        .map(|(x, y)| Work::Values(x, y))
                        .collect();
                    work.extend(pairs.into_iter().rev());
                    Ordering::Equal
                }
                // Entry by entry in key order, like a list of pairs.
                (Value::SortedMap(x), Value::SortedMap(y))
                | (Value::SortedSet(x), Value::SortedSet(y)) => {
                    let (ex, ey) = (self.sorted_entries(*x), self.sorted_entries(*y));
                    work.push(Work::Lengths(ex.len(), ey.len()));
                    let pairs: Vec<Work> = ex
                        .into_iter()
                        .zip(ey)
                        .map(|(x, y)| Work::Values(x, y))
                        .collect();
                    work.extend(pairs.into_iter().rev());
                    Ordering::Equal
                }
                (Value::Void, Value::Void) => Ordering::Equal,
                // The type checker only allows ordering types made of the above.
                _ => panic!("internal error: ordering {a:?} and {b:?}"),
            };
            if order != Ordering::Equal {
                return order;
            }
        }
        Ordering::Equal
    }

    /// A hash of a value of a `Hash` type, consistent with [`Heap::equal`]:
    /// equal values hash the same. A map's or set's hash doesn't depend on
    /// the order of its entries, which equal maps needn't share. The hash
    /// is the same on every run of the same `aja` binary.
    pub fn hash(&self, value: &Value) -> u64 {
        let mut h = DefaultHasher::new();
        // An explicit worklist, so long lists can't overflow the stack.
        let mut work = vec![value.clone()];
        while let Some(v) = work.pop() {
            match &v {
                Value::Void => h.write_u8(0),
                Value::Int(i) => {
                    h.write_u8(1);
                    h.write_i64(*i);
                }
                Value::UInt(i) => {
                    h.write_u8(10);
                    h.write_u64(*i);
                }
                Value::Bool(b) => {
                    h.write_u8(2);
                    h.write_u8(*b as u8);
                }
                Value::Str(gc) => {
                    h.write_u8(3);
                    self.str(*gc).hash(&mut h);
                }
                Value::Inline(shape, words) => {
                    h.write_u8(4);
                    h.write_u32(0); // Struct tag, as for boxed data.
                    work.extend(shape.fields(words).rev());
                }
                Value::Data(gc) => {
                    let (layout, fields) = self.data(*gc);
                    h.write_u8(4);
                    h.write_u32(layout.tag);
                    work.extend(fields.iter().rev().cloned());
                }
                Value::List(gc) => {
                    let list = self.list(*gc);
                    h.write_u8(5);
                    h.write_usize(list.len());
                    let values: Vec<Value> = list.iter().cloned().collect();
                    work.extend(values.into_iter().rev());
                }
                Value::Array(gc) => {
                    let e = self.elements(*gc);
                    h.write_u8(10);
                    h.write_usize(e.len());
                    work.extend(e.iter().rev());
                }
                Value::Map(gc) | Value::Set(gc) => {
                    let m = self.hamt(*gc);
                    h.write_u8(if matches!(v, Value::Map(_)) { 6 } else { 7 });
                    h.write_usize(m.len());
                    // A sum of the entries' hashes, which any order gives.
                    let mut sum = 0u64;
                    m.for_each(|k, v| {
                        let mut e = DefaultHasher::new();
                        e.write_u64(self.hash(k));
                        e.write_u64(self.hash(v));
                        sum = sum.wrapping_add(e.finish());
                    });
                    h.write_u64(sum);
                }
                Value::SortedMap(gc) | Value::SortedSet(gc) => {
                    let entries = self.sorted_entries(*gc);
                    h.write_u8(if matches!(v, Value::SortedMap(_)) {
                        8
                    } else {
                        9
                    });
                    h.write_usize(entries.len());
                    work.extend(entries.into_iter().rev());
                }
                // The type checker only allows hashing types made of the above.
                _ => panic!("internal error: hashing {v:?}"),
            }
        }
        h.finish()
    }

    /// How `print` shows a value. Strings inside structs and enums are quoted.
    pub fn display(&self, value: &Value) -> String {
        self.show(value, false)
    }

    /// How the REPL shows a value: like `print`, but with strings quoted.
    pub fn repr(&self, value: &Value) -> String {
        self.show(value, true)
    }

    /// Show a value, e.g. `Shape::Rect(Point { x: 1, y: 2 }, 3.5)`. This
    /// works from an explicit stack, so deeply nested values (long lists)
    /// can't overflow the Rust stack.
    fn show(&self, value: &Value, quote: bool) -> String {
        enum Item<'a> {
            Value(&'a Value, bool),
            Text(&'a str),
        }
        let mut out = String::new();
        let mut stack = vec![Item::Value(value, quote)];
        while let Some(item) = stack.pop() {
            let value = match item {
                Item::Text(t) => {
                    out.push_str(t);
                    continue;
                }
                Item::Value(v, quote) => match v {
                    Value::Str(gc) if quote => format!("{:?}", self.str(*gc)),
                    Value::Cell(gc) => {
                        stack.push(Item::Value(self.cell(*gc), quote));
                        continue;
                    }
                    Value::Inline(shape, words) => {
                        let layout = shape.layout();
                        out.push_str(&layout.name);
                        out.push_str(" { ");
                        let names = layout.fields.as_ref().unwrap();
                        for (i, field) in shape.fields(words).enumerate() {
                            if i > 0 {
                                out.push_str(", ");
                            }
                            out.push_str(&names[i]);
                            out.push_str(": ");
                            out.push_str(&self.show(&field, true));
                        }
                        out.push_str(" }");
                        continue;
                    }
                    Value::Data(gc) => {
                        let (layout, fields) = self.data(*gc);
                        out.push_str(&layout.name);
                        if fields.is_empty() {
                            continue;
                        }
                        let mut items = Vec::new();
                        match &layout.fields {
                            Some(names) => {
                                items.push(Item::Text(" { "));
                                for (i, (name, v)) in names.iter().zip(fields.iter()).enumerate() {
                                    if i > 0 {
                                        items.push(Item::Text(", "));
                                    }
                                    items.push(Item::Text(name));
                                    items.push(Item::Text(": "));
                                    items.push(Item::Value(v, true));
                                }
                                items.push(Item::Text(" }"));
                            }
                            None => {
                                items.push(Item::Text("("));
                                for (i, v) in fields.iter().enumerate() {
                                    if i > 0 {
                                        items.push(Item::Text(", "));
                                    }
                                    items.push(Item::Value(v, true));
                                }
                                items.push(Item::Text(")"));
                            }
                        }
                        stack.extend(items.into_iter().rev());
                        continue;
                    }
                    Value::Buffer(gc) | Value::Array(gc) => {
                        // Elements kept unboxed have no value to point at,
                        // so they are shown here.
                        out.push_str(if matches!(value, Value::Buffer(_)) {
                            "Buffer["
                        } else {
                            "Array["
                        });
                        for (i, v) in self.elements(*gc).iter().enumerate() {
                            if i > 0 {
                                out.push_str(", ");
                            }
                            out.push_str(&self.show(&v, true));
                        }
                        out.push(']');
                        continue;
                    }
                    Value::List(gc) => {
                        let list = self.list(*gc);
                        let mut items = vec![Item::Text("[")];
                        for (i, v) in list.iter().enumerate() {
                            if i > 0 {
                                items.push(Item::Text(", "));
                            }
                            items.push(Item::Value(v, true));
                        }
                        items.push(Item::Text("]"));
                        stack.extend(items.into_iter().rev());
                        continue;
                    }
                    Value::Map(gc) | Value::Set(gc) => {
                        let is_map = matches!(v, Value::Map(_));
                        let mut items = vec![Item::Text("{")];
                        let mut first = true;
                        self.hamt(*gc).for_each(|k, v| {
                            if !first {
                                items.push(Item::Text(", "));
                            }
                            first = false;
                            items.push(Item::Value(k, true));
                            if is_map {
                                items.push(Item::Text(": "));
                                items.push(Item::Value(v, true));
                            }
                        });
                        items.push(Item::Text("}"));
                        stack.extend(items.into_iter().rev());
                        continue;
                    }
                    Value::SortedMap(gc) | Value::SortedSet(gc) => {
                        let is_map = matches!(v, Value::SortedMap(_));
                        let mut items = vec![Item::Text("{")];
                        let mut first = true;
                        self.tree(*gc).for_each(|k, v| {
                            if !first {
                                items.push(Item::Text(", "));
                            }
                            first = false;
                            items.push(Item::Value(k, true));
                            if is_map {
                                items.push(Item::Text(": "));
                                items.push(Item::Value(v, true));
                            }
                        });
                        items.push(Item::Text("}"));
                        stack.extend(items.into_iter().rev());
                        continue;
                    }
                    Value::Void => "void".to_string(),
                    Value::Int(i) => i.to_string(),
                    Value::UInt(i) => i.to_string(),
                    // The shortest digits that give the same value back.
                    Value::Float(n) => format!("{n:?}"),
                    Value::F32(n) => format!("{n:?}"),
                    Value::Bool(b) => b.to_string(),
                    Value::Str(gc) => {
                        out.push_str(self.str(*gc));
                        continue;
                    }
                    Value::Fn(gc) => format!("<fn {}>", self.closure(*gc).proto.signature),
                    Value::Native(name, _) => format!("<native fn: {name}>"),
                    Value::Foreign(..) => "<extern fn>".into(),
                    Value::Runtime(f) => format!("<native fn: {}>", f.name()),
                    Value::Scope(_) => "<scope>".to_string(),
                    Value::Task(_) => "<task>".to_string(),
                    Value::Channel(_) => "<channel>".to_string(),
                },
            };
            out.push_str(&value);
        }
        out
    }
}

/// A task's young objects: what it has made since its last minor
/// collection, which only it can reach, so it collects them alone (see
/// [`Heap::minor`]). A native program gives each task one, kept with its
/// stack; the VM, which runs every task on one thread, uses one for all.
///
/// A slot holds its young object's task heap's tag (see [`Slot::owner`]),
/// so that a handle the list still has to a slot that has since been made
/// old, freed, and used again is skipped.
pub struct TaskHeap {
    /// The tag of this heap's young objects; 0 until it makes one.
    tag: u32,
    /// Whether what is made here goes straight to the old generation: a
    /// view's own heap, in a native program, where only the runtime makes
    /// objects outside a task.
    shared: bool,
    young: Vec<Gc>,
    /// The bytes the young objects took.
    bytes: usize,
    /// Old objects this task wrote since its last minor collection, whose
    /// children it must scan; buffers keep a card per changed run of
    /// elements.
    remembered: Vec<Gc>,
    cards: HashMap<Gc, Vec<u64>>,
    /// The cycle of its last minor collection: list, map, and sorted-map
    /// nodes born before it point only at objects old by then.
    last_cycle: u32,
}

impl TaskHeap {
    pub fn new() -> TaskHeap {
        TaskHeap {
            tag: 0,
            shared: false,
            young: Vec::new(),
            bytes: 0,
            remembered: Vec::new(),
            cards: HashMap::new(),
            last_cycle: 0,
        }
    }
}

impl Default for TaskHeap {
    fn default() -> Self {
        TaskHeap::new()
    }
}

/// What the views of a heap share: the objects, and which slots are free.
struct Store {
    table: Table,
    /// One random stream per program, even when tasks migrate between workers.
    random: AtomicU64,
    slots: Mutex<Slots>,
    /// Whether each task has a heap of its own, as in a native program,
    /// whose values are promoted as they cross between tasks; otherwise
    /// one young heap is collected with every task's roots (the VM).
    task_heaps: bool,
    /// How many bytes a task heap's young objects take before a minor
    /// collection.
    young_budget: usize,
    /// The least `major_threshold` is, and how much is allocated between
    /// slices of a major cycle.
    min_threshold: AtomicUsize,
    /// The bytes and slots of old-generation objects.
    old_bytes: AtomicUsize,
    old_slots: AtomicUsize,
    /// Start a major cycle once `old_bytes` passes this.
    major_threshold: AtomicUsize,
    /// How many objects haven't been freed, as the views have counted them.
    live: AtomicIsize,
    /// Whether an incremental major marking cycle is under way.
    major_active: AtomicBool,
    /// The colour of the current or last major cycle.
    major_color: AtomicU32,
    /// Handles already marked for the current major cycle whose children
    /// still need to be scanned.
    major_queue: Mutex<Vec<Gc>>,
    /// Live bytes and slots found by the current major cycle.
    major_live_bytes: AtomicUsize,
    major_live_slots: AtomicUsize,
    /// How many slots have been used, for checking handles cheaply.
    slot_count: AtomicUsize,
    /// Bytes allocated since the last major slice, to pace them and size
    /// each.
    allocated: AtomicUsize,
    /// How many stress collections have run, to schedule major ones.
    stress_collections: AtomicUsize,
    /// Under stress, whether a major cycle is due to start.
    stress_major_due: AtomicBool,
    /// Whether to print a line for each collection, from `AJA_GC=trace`.
    trace: bool,
    /// The number of the last collection, for the lines `AJA_GC=trace` prints.
    collections: AtomicU64,
}

/// The heap's slots.
struct Slots {
    /// How many slots have been used, and how many have been made usable.
    len: usize,
    usable: usize,
    /// Free slots that no view has taken.
    free: Vec<u32>,
    /// The next slot for the lazy sweep to check; it wraps around `len`.
    sweep: usize,
}

/// A view of a heap, which one thread uses to make, read, and change its
/// objects (see the module's documentation). A heap is made with one view,
/// and [`share`](Heap::share) makes more.
pub struct Heap {
    store: Arc<Store>,
    /// The store's, here to read objects with one step fewer.
    table: Table,
    /// This view's own task heap: the VM's one young heap, or, in a native
    /// program, where objects made outside a task go (straight to old).
    own: Box<TaskHeap>,
    /// The task heap new objects go in: `own`, or the running task's.
    current: NonNull<TaskHeap>,
    /// Free slots this view has taken, for its new objects.
    taken: Vec<u32>,
    /// The bytes and objects this view has made since it last added them
    /// to the store's counts.
    bytes: usize,
    live: isize,
    /// Collect before every allocation, to flush out values the VM forgot to
    /// keep reachable. Used by tests.
    pub stress: bool,
    /// Whether the heap wanted major work when this view last counted.
    major_due: bool,
    /// What this view's thread does around a call that may block.
    blocking: Option<Arc<dyn Blocking>>,
}

// SAFETY: `current` points at `own` or at a task heap the thread using the
// view has entered, which only that thread uses meanwhile.
unsafe impl Send for Heap {}

/// The objects a collection found unreachable, which dropping this frees.
/// They are out of the heap already, and nothing else can reach them, so
/// a thread can drop them while the others use the heap.
pub struct Garbage {
    objects: Vec<Obj>,
    /// The collection this came from, when `AJA_GC=trace` prints its drop.
    trace: Option<u64>,
}

impl Drop for Garbage {
    fn drop(&mut self) {
        let Some(collection) = self.trace.take() else {
            return;
        };
        let objects = self.objects.len();
        let started = Instant::now();
        let garbage = std::mem::take(&mut self.objects);
        drop(garbage);
        let elapsed = started.elapsed();
        eprintln!(
            "gc #{collection} drop {:.3} ms, {objects} garbage objects",
            elapsed.as_secs_f64() * 1000.0,
        );
    }
}

/// Whether `AJA_GC` asks for a line for each collection and garbage drop.
fn tracing() -> bool {
    std::env::var("AJA_GC").is_ok_and(|v| v.split(',').any(|part| part.trim() == "trace"))
}

fn millis(d: Duration) -> f64 {
    d.as_secs_f64() * 1000.0
}

/// What a thread does around a call that may block for long, such as one
/// that reads a file, so that other threads can collect garbage meanwhile
/// (see [`Heap::blocking`]).
pub trait Blocking: Send + Sync {
    /// The thread is about to block, and makes no objects until `end`.
    fn start(&self);
    /// The thread is back; once this returns it may make objects again.
    fn end(&self);
}

/// How many more slots the heap makes usable at a time.
const GROWTH: usize = 1 << 14;

/// How many free slots a view takes at a time.
const TAKE: usize = 256;

/// How many slots a lazy sweep checks at most when a view takes slots.
const SWEEP_RUN: usize = 4 * TAKE;

/// How many bytes a view makes before adding them to the store's count,
/// which decides when to collect.
const COUNT_EVERY: usize = 16 << 10;

impl Heap {
    /// A heap with one young generation, collected with every task's
    /// roots at once: the VM's.
    pub fn new() -> Self {
        Heap::with_store(false)
    }

    /// A heap where each task makes its objects in a [`TaskHeap`] of its
    /// own and collects it alone, and values crossing between tasks are
    /// promoted to the old generation: a native program's. What is made
    /// outside a task (the program's literals and globals, as it loads)
    /// is old from the start.
    pub fn with_task_heaps() -> Self {
        Heap::with_store(true)
    }

    fn with_store(task_heaps: bool) -> Self {
        let table = Table::reserve();
        let store = Arc::new(Store {
            table,
            random: AtomicU64::new(RandomState::new().hash_one(0_u64)),
            slots: Mutex::new(Slots {
                len: 0,
                usable: 0,
                free: Vec::new(),
                sweep: 0,
            }),
            task_heaps,
            young_budget: YOUNG_BUDGET,
            min_threshold: AtomicUsize::new(MIN_THRESHOLD),
            old_bytes: AtomicUsize::new(0),
            old_slots: AtomicUsize::new(0),
            major_threshold: AtomicUsize::new(MIN_THRESHOLD),
            live: AtomicIsize::new(0),
            major_active: AtomicBool::new(false),
            major_color: AtomicU32::new(0),
            major_queue: Mutex::new(Vec::new()),
            major_live_bytes: AtomicUsize::new(0),
            major_live_slots: AtomicUsize::new(0),
            slot_count: AtomicUsize::new(0),
            allocated: AtomicUsize::new(0),
            stress_collections: AtomicUsize::new(0),
            stress_major_due: AtomicBool::new(false),
            trace: tracing(),
            collections: AtomicU64::new(0),
        });
        Heap::view(store, false)
    }

    pub(crate) fn random_state(&self) -> &AtomicU64 {
        &self.store.random
    }

    fn view(store: Arc<Store>, stress: bool) -> Heap {
        let mut own = Box::new(TaskHeap::new());
        own.shared = store.task_heaps;
        let current = NonNull::from(&mut *own);
        Heap {
            table: store.table,
            store,
            own,
            current,
            taken: Vec::new(),
            bytes: 0,
            live: 0,
            stress,
            blocking: None,
            major_due: false,
        }
    }

    /// Have this view's thread call `blocking` around calls that may block.
    pub fn set_blocking(&mut self, blocking: Arc<dyn Blocking>) {
        self.blocking = Some(blocking);
    }

    /// Run `f`, which may block for long, such as to read a file, while
    /// other threads may collect garbage. It may read objects that its
    /// caller's roots reach, which a collection keeps, but make none.
    pub fn blocking<T>(&self, f: impl FnOnce() -> T) -> T {
        let Some(blocking) = &self.blocking else {
            return f();
        };
        blocking.start();
        let result = f();
        blocking.end();
        result
    }

    /// Another view of this heap, for another thread.
    pub fn share(&self) -> Heap {
        Heap::view(self.store.clone(), self.stress)
    }

    /// Remember an old object whose field the running task just wrote, so
    /// its next minor collection scans it. Young objects need no barrier.
    pub(crate) fn remember(&mut self, gc: Gc) {
        let slot = self.table.slot(gc);
        if slot.flags.load(Relaxed) & OLD == 0 {
            return;
        }
        if self.current().shared {
            return;
        }
        if slot.flags.fetch_or(REMEMBERED, Relaxed) & REMEMBERED == 0 {
            self.current_mut().remembered.push(gc);
        }
    }

    /// Remember an old object the running task wrote to, and darken the
    /// values it overwrote and now holds for an incremental major cycle.
    pub(crate) fn remember_write(&mut self, target: Gc, old: Option<Gc>, new: Option<Gc>) {
        self.remember(target);
        self.darken(old, new);
    }

    /// A write into `target`, an object every task may see (a channel):
    /// with task heaps it holds only promoted values, so only the major
    /// cycle need hear of it; with one young heap it is remembered too.
    pub(crate) fn shared_write(&mut self, target: Gc, old: Option<Gc>, new: Option<Gc>) {
        if self.store.task_heaps {
            self.darken(old, new);
        } else {
            self.remember_write(target, old, new);
        }
    }

    /// Darken both values of a write, for an incremental major cycle,
    /// into an object that never points into a task heap: a global, a
    /// channel, or a task's result, which hold only promoted values.
    pub fn darken(&self, old: Option<Gc>, new: Option<Gc>) {
        self.globals_write(old, new);
    }

    /// Darken both values of a write into a root table, such as a global.
    pub fn globals_write(&self, old: Option<Gc>, new: Option<Gc>) {
        if self.store.major_active.load(Relaxed) {
            if let Some(gc) = old {
                self.major_enqueue(gc);
            }
            if let Some(gc) = new {
                self.major_enqueue(gc);
            }
        }
    }

    /// Mark slot `gc` with the major cycle colour `color`, returning
    /// whether it was newly marked. Its bytes and slot are counted now;
    /// its children are counted when it is scanned.
    fn major_mark_bits(&self, gc: Gc, color: u32) -> bool {
        if gc.0 as usize >= self.store.slot_count.load(Relaxed) {
            return false;
        }
        let slot = self.table.slot(gc);
        // SAFETY: during a major cycle a marked object is never swept; a
        // freed slot has no object and is skipped.
        let Some(obj) = (unsafe { &*slot.obj.get() }) else {
            return false;
        };
        let mut flags = slot.flags.load(Relaxed);
        if major_bits(flags) == color {
            return false;
        }
        loop {
            let next = with_major(flags, color);
            match slot
                .flags
                .compare_exchange_weak(flags, next, Relaxed, Relaxed)
            {
                Ok(_) => {
                    self.store.major_live_slots.fetch_add(1, Relaxed);
                    self.store
                        .major_live_bytes
                        .fetch_add(obj.size_without_nodes(), Relaxed);
                    return true;
                }
                Err(now) => {
                    flags = now;
                    if major_bits(flags) == color {
                        return false;
                    }
                }
            }
        }
    }

    /// Darken a handle from a write while a major cycle is marking.
    fn major_enqueue(&self, gc: Gc) {
        let color = self.store.major_color.load(Relaxed);
        if self.major_mark_bits(gc, color) {
            self.store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .push(gc);
        }
    }

    /// Begin an incremental major cycle: mark the root handles now and
    /// leave their children for the slices and the end-of-cycle drain.
    fn major_start(&self, roots: &[Gc]) {
        let store = &self.store;
        let color = store.major_color.fetch_add(1, Relaxed).wrapping_add(1);
        debug_assert!(color != 0 && color < (1 << 29));
        store.major_color.store(color, Relaxed);
        store.major_live_bytes.store(0, Relaxed);
        store.major_live_slots.store(0, Relaxed);
        store
            .major_queue
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clear();
        store.major_active.store(true, Relaxed);
        let mut local = Vec::new();
        for &gc in roots {
            if self.major_mark_bits(gc, color) {
                local.push(gc);
            }
        }
        if !local.is_empty() {
            self.store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend(local);
        }
    }

    /// Scan one gray major object and darken its children.
    fn major_scan_gc(&self, gc: Gc, color: u32, local: &mut Vec<Gc>) {
        let slot = self.table.slot(gc);
        // SAFETY: a marked object stays alive until the major cycle ends.
        let Some(obj) = (unsafe { &*slot.obj.get() }) else {
            return;
        };
        let mut add = |v: &Value| {
            if let Some(g) = v.handle() {
                if self.major_mark_bits(g, color) {
                    local.push(g);
                }
            }
        };
        match obj {
            Obj::List(l) => {
                let bytes = l.visit_major(color, &mut add);
                self.store.major_live_bytes.fetch_add(bytes, Relaxed);
            }
            Obj::Map(m) | Obj::Set(m) => {
                let bytes = m.visit_major(color, &mut add);
                self.store.major_live_bytes.fetch_add(bytes, Relaxed);
            }
            Obj::SortedMap(t) | Obj::SortedSet(t) => {
                let bytes = t.visit_major(color, &mut add);
                self.store.major_live_bytes.fetch_add(bytes, Relaxed);
            }
            Obj::Closure(c) => c.upvalues.iter().for_each(&mut add),
            Obj::Cell(v) => add(v),
            Obj::Data(_, fields) => fields.iter().for_each(&mut add),
            Obj::Buffer(e) | Obj::Array(e) => e.values().iter().for_each(&mut add),
            Obj::Task(t) => {
                if let Some(v) = &t.result {
                    add(v);
                }
            }
            Obj::Channel(c) => {
                let c = c.lock().unwrap_or_else(PoisonError::into_inner);
                c.buffer
                    .iter()
                    .chain(c.senders.iter().map(|(_, _, v)| v))
                    .for_each(&mut add);
            }
            Obj::Str(_) | Obj::Scope(_) => {}
        }
    }

    /// Scan up to `budget` major objects, returning whether the major
    /// queue is empty afterwards.
    fn major_slice(&self, budget: usize) -> bool {
        let color = self.store.major_color.load(Relaxed);
        let mut local = {
            let mut queue = self
                .store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            std::mem::take(&mut *queue)
        };
        let mut scanned = 0usize;
        while let Some(gc) = local.pop() {
            if scanned >= budget {
                local.push(gc);
                break;
            }
            self.major_scan_gc(gc, color, &mut local);
            scanned += 1;
        }
        if !local.is_empty() {
            self.store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend(local);
            return false;
        }
        self.store
            .major_queue
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .is_empty()
    }

    /// Finish an incremental major cycle, once all its work is scanned.
    fn major_finish(&self, live_bytes: usize, live_slots: usize) {
        let store = &self.store;
        store.old_bytes.store(live_bytes, Relaxed);
        store.old_slots.store(live_slots, Relaxed);
        let threshold = live_bytes
            .saturating_mul(2)
            .max(store.min_threshold.load(Relaxed));
        store.major_threshold.store(threshold, Relaxed);
        store.major_active.store(false, Relaxed);
    }

    /// Remember the cards of an old buffer covering elements `start..end`.
    fn remember_buffer_cards(&mut self, gc: Gc, start: usize, end: usize) {
        if start >= end {
            return;
        }
        let slot = self.table.slot(gc);
        if slot.flags.load(Relaxed) & OLD == 0 {
            return;
        }
        // Only values hold pointers; unboxed elements are not traced.
        if !matches!(
            unsafe { &*slot.obj.get() },
            Some(Obj::Buffer(Elements::Values(_)))
        ) {
            return;
        }
        let first = start / CARD;
        let last = (end - 1) / CARD;
        let cards = self.current_mut().cards.entry(gc).or_default();
        let words = last / 64 + 1;
        if cards.len() < words {
            cards.resize(words, 0);
        }
        for card in first..=last {
            cards[card / 64] |= 1 << (card % 64);
        }
    }

    /// The slot with handle `i`, to change.
    fn slot_mut(&mut self, i: usize) -> &mut Option<Obj> {
        // SAFETY: the slot has been made usable, since a handle to it was
        // made, and whoever changes an object is the only one using it (see
        // the module's documentation).
        unsafe { &mut *(*self.table.slots.as_ptr().add(i)).obj.get() }
    }

    /// Add what this view has made to the store's counts.
    pub fn count(&mut self) {
        self.major_due = self.needs_major();
        let made = std::mem::take(&mut self.bytes);
        if made != 0 {
            self.store.allocated.fetch_add(made, Relaxed);
        }
        if self.live != 0 {
            self.store
                .live
                .fetch_add(std::mem::take(&mut self.live), Relaxed);
        }
    }

    /// Start major cycles no sooner than once `min` bytes are old, and
    /// mark a slice of one no more often than every `min` bytes made: for
    /// threads that would otherwise all stop often.
    pub fn set_min_threshold(&mut self, min: usize) {
        self.store.min_threshold.store(min, Relaxed);
        self.store.major_threshold.fetch_max(min, Relaxed);
        self.count();
    }

    /// The number of objects not yet freed, counting what other views have
    /// made only as far as they have [`count`](Heap::count)ed it.
    pub fn live(&self) -> usize {
        (self.store.live.load(Relaxed) + self.live) as usize
    }

    /// Roughly the bytes used by objects not yet freed: the old
    /// generation's, as of the last major cycle and what has been made old
    /// since, and the current task heap's young objects.
    pub fn bytes(&self) -> usize {
        self.store.old_bytes.load(Relaxed) + self.current().bytes
    }

    /// Whether the running task should collect its heap before allocating
    /// an object that holds `extra` bytes besides its fixed size (a
    /// string's length, say).
    pub fn wants_minor(&self, extra: usize) -> bool {
        let th = self.current();
        if th.shared {
            return false;
        }
        if self.stress {
            return true;
        }
        th.bytes + size_of::<Option<Obj>>() + extra > self.store.young_budget
    }

    /// Whether the VM should collect before allocating an object that holds
    /// `extra` bytes besides its fixed size: a minor collection, major
    /// work, or both.
    pub fn wants_collection(&mut self, extra: usize) -> bool {
        self.wants_minor(extra) || self.needs_major()
    }

    pub fn alloc_closure(&mut self, closure: Closure) -> Gc {
        self.alloc(Obj::Closure(closure))
    }

    pub fn alloc_cell(&mut self, value: Value) -> Gc {
        self.alloc(Obj::Cell(value))
    }

    pub fn alloc_data(&mut self, layout: &'static Layout, fields: Box<[Value]>) -> Gc {
        self.alloc(Obj::Data(layout, fields))
    }

    /// A new string. Longer than [`MAX_STR_LEN`] is the caller's error to report.
    pub fn alloc_str(&mut self, mut s: String) -> Gc {
        debug_assert!(s.len() <= MAX_STR_LEN);
        s.reserve_exact(1);
        s.push('\0');
        self.alloc(Obj::Str(HeapString {
            terminated: s.into_boxed_str(),
            has_nul: OnceLock::new(),
        }))
    }

    pub fn alloc_buffer(&mut self, elements: Elements) -> Gc {
        self.alloc(Obj::Buffer(elements))
    }

    pub fn alloc_array(&mut self, elements: Elements) -> Gc {
        self.alloc(Obj::Array(elements))
    }

    /// Change the elements of buffer `gc`, counting what they grow by
    /// towards the next collection and remembering an old buffer's new
    /// elements.
    pub fn change_buffer<T>(&mut self, gc: Gc, f: impl FnOnce(&mut Elements) -> T) -> T {
        let (out, grew, before_len, after_len) = {
            let Obj::Buffer(e) = self.get_mut(gc) else {
                panic!("internal error: object {gc} is not a buffer");
            };
            let before = e.bytes();
            let before_len = e.len();
            let out = f(e);
            let after_len = e.len();
            (out, e.bytes().saturating_sub(before), before_len, after_len)
        };
        if after_len > before_len {
            self.remember_buffer_cards(gc, before_len, after_len);
        }
        if grew > 0 {
            self.bytes += grew;
            if self.table.slot(gc).flags.load(Relaxed) & OLD != 0 {
                self.store.old_bytes.fetch_add(grew, Relaxed);
            } else {
                self.current_mut().bytes += grew;
            }
            if self.bytes >= COUNT_EVERY {
                self.count();
            }
        }
        out
    }

    /// Replace one element of buffer `gc`, remembering its card if the
    /// buffer is old.
    pub fn set_buffer_element(&mut self, gc: Gc, index: usize, value: Value) {
        let old = match self.elements(gc) {
            Elements::Values(v) => v.get(index).and_then(Value::handle),
            _ => None,
        };
        let new = value.handle();
        self.change_buffer(gc, |e| e.set(index, value));
        self.remember_buffer_cards(gc, index, index + 1);
        self.remember_write(gc, old, new);
    }

    /// Add one element to buffer `gc`.
    pub fn buffer_push(&mut self, gc: Gc, value: Value) {
        let new = value.handle();
        self.change_buffer(gc, |e| e.push(value));
        self.remember_write(gc, None, new);
    }

    /// Remove the last element of buffer `gc`.
    pub fn buffer_pop(&mut self, gc: Gc) -> Option<Value> {
        let old = {
            let e = self.elements(gc);
            (e.len() > 0)
                .then(|| e.get(e.len() - 1))
                .and_then(|v| v.handle())
        };
        let out = self.change_buffer(gc, |e| e.pop());
        self.remember_write(gc, old, None);
        out
    }

    /// Keep the first `len` elements of buffer `gc`.
    pub fn buffer_truncate(&mut self, gc: Gc, len: usize) {
        let before = self.elements(gc).len();
        let from = len.min(before);
        let mut old = Vec::new();
        if self.store.major_active.load(Relaxed) && from < before {
            let e = self.elements(gc);
            for i in from..before {
                if let Some(gc) = e.get(i).handle() {
                    old.push(gc);
                }
            }
        }
        self.change_buffer(gc, |e| e.truncate(len));
        if !old.is_empty() {
            self.remember(gc);
            for g in old {
                self.major_enqueue(g);
            }
        }
    }

    /// Add `values` to the end of buffer `gc`.
    pub fn buffer_extend(&mut self, gc: Gc, values: Vec<Value>) {
        let new: Vec<Gc> = if self.store.major_active.load(Relaxed) {
            values.iter().filter_map(Value::handle).collect()
        } else {
            Vec::new()
        };
        self.change_buffer(gc, |e| values.into_iter().for_each(|v| e.push(v)));
        if !new.is_empty() {
            self.remember(gc);
            for g in new {
                self.major_enqueue(g);
            }
        }
    }

    /// Add the elements of `other` to buffer `gc`.
    pub fn buffer_append(&mut self, gc: Gc, other: &Elements) {
        let new: Vec<Gc> = if self.store.major_active.load(Relaxed) {
            other.values().iter().filter_map(Value::handle).collect()
        } else {
            Vec::new()
        };
        self.change_buffer(gc, |e| e.append(other));
        if !new.is_empty() {
            self.remember(gc);
            for g in new {
                self.major_enqueue(g);
            }
        }
    }

    /// Take all elements out of buffer `gc`, leaving it empty.
    pub fn buffer_freeze(&mut self, gc: Gc) -> Elements {
        let old: Vec<Gc> = if self.store.major_active.load(Relaxed) {
            self.elements(gc)
                .values()
                .iter()
                .filter_map(Value::handle)
                .collect()
        } else {
            Vec::new()
        };
        // A byte buffer stays one, for what is pushed to it next.
        let out = self.change_buffer(gc, |e| {
            let empty = match e {
                Elements::Bytes(_) => Elements::byte_room(0),
                _ => Elements::Empty(0),
            };
            std::mem::replace(e, empty)
        });
        self.remember(gc);
        for g in old {
            self.major_enqueue(g);
        }
        out
    }

    pub fn alloc_list(&mut self, list: List) -> Gc {
        self.alloc(Obj::List(list))
    }

    pub fn alloc_map(&mut self, map: Hamt) -> Gc {
        self.alloc(Obj::Map(map))
    }

    pub fn alloc_set(&mut self, set: Hamt) -> Gc {
        self.alloc(Obj::Set(set))
    }

    pub fn alloc_sorted_map(&mut self, tree: Tree) -> Gc {
        self.alloc(Obj::SortedMap(tree))
    }

    pub fn alloc_sorted_set(&mut self, tree: Tree) -> Gc {
        self.alloc(Obj::SortedSet(tree))
    }

    /// A new scope, opened by task `owner`.
    pub fn alloc_scope(&mut self, owner: TaskId) -> Gc {
        self.alloc_shared(Obj::Scope(Box::new(ScopeState {
            owner,
            ..ScopeState::default()
        })))
    }

    pub fn alloc_task(&mut self) -> Gc {
        self.alloc_shared(Obj::Task(Box::default()))
    }

    /// A new, empty channel.
    pub fn alloc_channel(&mut self, capacity: usize) -> Gc {
        self.alloc_shared(Obj::Channel(Box::new(Mutex::new(ChannelState {
            capacity,
            ..ChannelState::default()
        }))))
    }

    /// Make `obj` in the current task heap, or old if that heap is shared.
    fn alloc(&mut self, obj: Obj) -> Gc {
        if self.current().shared {
            return self.alloc_old(obj);
        }
        let size = obj.size();
        self.live += 1;
        self.bytes += size;
        // Natives make objects without asking whether to collect first.
        if self.bytes >= COUNT_EVERY {
            self.count();
        }
        let i = match self.taken.pop() {
            Some(i) => i,
            None => self.take(),
        };
        // Only this view has the slot, which is free.
        *self.slot_mut(i as usize) = Some(obj);
        let gc = Gc(i);
        let th = self.current_mut();
        if th.tag == 0 {
            th.tag = next_tag();
        }
        th.young.push(gc);
        th.bytes += size;
        let tag = th.tag;
        let slot = self.table.slot(gc);
        slot.flags.store(0, Relaxed);
        slot.owner.store(tag, Relaxed);
        gc
    }

    /// Make `obj` straight in the old generation: an object every task
    /// may see from the start, such as a scope, a task, or a channel,
    /// which a task heap can't hold.
    fn alloc_old(&mut self, obj: Obj) -> Gc {
        let size = obj.size();
        self.live += 1;
        self.bytes += size;
        if self.bytes >= COUNT_EVERY {
            self.count();
        }
        let i = match self.taken.pop() {
            Some(i) => i,
            None => self.take(),
        };
        *self.slot_mut(i as usize) = Some(obj);
        let gc = Gc(i);
        let slot = self.table.slot(gc);
        let active = self.store.major_active.load(Relaxed);
        let color = self.store.major_color.load(Relaxed);
        slot.owner.store(0, Relaxed);
        slot.flags
            .store(if active { OLD } else { with_major(OLD, color) }, Relaxed);
        self.store.old_bytes.fetch_add(size, Relaxed);
        self.store.old_slots.fetch_add(1, Relaxed);
        // Made during a major cycle, it is marked, as live.
        if active && self.major_mark_bits(gc, color) {
            self.store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .push(gc);
        }
        gc
    }

    /// A new object that every task may see, in task-heap mode; otherwise
    /// young, as any other.
    fn alloc_shared(&mut self, obj: Obj) -> Gc {
        if self.store.task_heaps {
            self.alloc_old(obj)
        } else {
            self.alloc(obj)
        }
    }

    /// Take free slots for this view's new objects, and return one of them.
    /// This sweeps a run of slots for the last collection and drops the
    /// garbage it finds there, on this view's thread.
    #[cold]
    fn take(&mut self) -> u32 {
        self.count();
        let store = self.store.clone();
        let table = self.table;
        let trace = store.trace;
        let major_active = store.major_active.load(Relaxed);
        let major_color = store.major_color.load(Relaxed);
        let collection = if trace {
            store.collections.load(Relaxed)
        } else {
            0
        };
        let sweep_started = trace.then(Instant::now);
        let mut swept = 0usize;
        let mut garbage = Vec::new();
        let i = {
            let mut slots = store.slots();
            let from = slots.free.len().saturating_sub(TAKE);
            self.taken.extend(slots.free.drain(from..));
            if slots.sweep >= slots.len {
                slots.sweep = 0;
            }
            if self.taken.len() < TAKE && slots.sweep < slots.len {
                let run_end = (slots.sweep + SWEEP_RUN).min(slots.len);
                while self.taken.len() < TAKE && slots.sweep < run_end {
                    let index = slots.sweep;
                    slots.sweep += 1;
                    swept += 1;
                    let slot = table.slot(Gc(index as u32));
                    if slot.owner.load(Relaxed) == RESERVED {
                        continue;
                    }
                    let flags = slot.flags.load(Relaxed);
                    if flags & OLD == 0 || major_active || major_bits(flags) == major_color {
                        continue;
                    }
                    // SAFETY: the slot is below `len`, and `slots` keeps any
                    // view from taking or filling it while it is swept.
                    let obj = unsafe { (&mut *slot.obj.get()).take() };
                    if let Some(obj) = obj {
                        garbage.push(obj);
                        slot.owner.store(RESERVED, Relaxed);
                        slot.flags.store(0, Relaxed);
                        self.taken.push(index as u32);
                    }
                }
            }
            if slots.sweep >= slots.len {
                slots.sweep = 0;
            }
            if self.taken.is_empty() {
                let mut grew = false;
                while self.taken.len() < TAKE {
                    if slots.len == slots.usable {
                        store.grow(&mut slots);
                    }
                    let index = slots.len;
                    slots.len += 1;
                    grew = true;
                    let slot = table.slot(Gc(index as u32));
                    slot.owner.store(RESERVED, Relaxed);
                    slot.flags.store(0, Relaxed);
                    self.taken.push(index as u32);
                }
                if grew {
                    store.slot_count.store(slots.len, Relaxed);
                }
            }
            // Lowest first, as they were used before views took them.
            self.taken.sort_unstable_by(|a, b| b.cmp(a));
            self.taken.pop().expect("just taken")
        };
        let sweep_elapsed = sweep_started.map(|started| started.elapsed());
        let garbage_count = garbage.len();
        if trace && (swept > 0 || garbage_count > 0) {
            let drop_started = Instant::now();
            drop(garbage);
            let drop_elapsed = drop_started.elapsed();
            eprintln!(
                "gc #{collection} lazy sweep {:.3} ms, drop {:.3} ms, {garbage_count} garbage objects, {swept} slots swept",
                millis(sweep_elapsed.unwrap_or_default()),
                millis(drop_elapsed),
            );
        } else {
            drop(garbage);
        }
        if garbage_count > 0 {
            store.live.fetch_sub(garbage_count as isize, Relaxed);
        }
        i
    }

    fn get_mut(&mut self, gc: Gc) -> &mut Obj {
        match self.slot_mut(gc.0 as usize) {
            Some(obj) => obj,
            None => panic!("internal error: object {gc} was used after being freed"),
        }
    }

    pub fn scope(&mut self, gc: Gc) -> &mut ScopeState {
        match self.get_mut(gc) {
            Obj::Scope(s) => s,
            _ => panic!("internal error: object {gc} is not a scope"),
        }
    }

    pub fn task(&mut self, gc: Gc) -> &mut TaskState {
        match self.get_mut(gc) {
            Obj::Task(t) => t,
            _ => panic!("internal error: object {gc} is not a task"),
        }
    }

    pub fn channel(&mut self, gc: Gc) -> &mut ChannelState {
        match self.get_mut(gc) {
            Obj::Channel(c) => c.get_mut().unwrap_or_else(PoisonError::into_inner),
            _ => panic!("internal error: object {gc} is not a channel"),
        }
    }

    pub fn set_cell(&mut self, gc: Gc, value: Value) {
        let new = value.handle();
        let old = match self.get_mut(gc) {
            Obj::Cell(v) => std::mem::replace(v, value).handle(),
            _ => panic!("internal error: object {gc} is not a cell"),
        };
        self.remember_write(gc, old, new);
    }

    /// Fill in a captured value of a closure that was just made, for a
    /// closure that captures itself ([`Capture::Itself`]).
    ///
    /// [`Capture::Itself`]: super::bytecode::Capture::Itself
    pub fn set_upvalue(&mut self, gc: Gc, index: usize, value: Value) {
        let new = value.handle();
        let old = match self.get_mut(gc) {
            Obj::Closure(c) => std::mem::replace(&mut c.upvalues[index], value).handle(),
            _ => panic!("internal error: object {gc} is not a closure"),
        };
        self.remember_write(gc, old, new);
    }

    /// Sweep every slot in use now, dropping what is unreachable. Used to
    /// finish a collection's lazy sweep before checking the heap's state.
    pub fn sweep_all(&mut self) {
        let store = self.store.clone();
        let table = self.table;
        let major_active = store.major_active.load(Relaxed);
        let major_color = store.major_color.load(Relaxed);
        let mut garbage = Vec::new();
        {
            let mut slots = store.slots();
            let end = slots.len;
            slots.sweep = 0;
            for index in 0..end {
                let slot = table.slot(Gc(index as u32));
                if slot.owner.load(Relaxed) == RESERVED {
                    continue;
                }
                let flags = slot.flags.load(Relaxed);
                if flags & OLD == 0 || major_active || major_bits(flags) == major_color {
                    continue;
                }
                // SAFETY: `slots` keeps views from taking or filling it.
                if let Some(obj) = unsafe { (&mut *slot.obj.get()).take() } {
                    garbage.push(obj);
                    slot.owner.store(RESERVED, Relaxed);
                    slot.flags.store(0, Relaxed);
                    slots.free.push(index as u32);
                }
            }
        }
        let count = garbage.len();
        if count > 0 {
            store.live.fetch_sub(count as isize, Relaxed);
        }
        drop(garbage);
    }

    /// The task heap this view allocates into now.
    fn current(&self) -> &TaskHeap {
        // SAFETY: `current` is this view's own task heap, or the running
        // task's, which outlives its turn on this view's thread.
        unsafe { self.current.as_ref() }
    }

    fn current_mut(&mut self) -> &mut TaskHeap {
        // SAFETY: as for `current`; this view is the only one using it.
        unsafe { self.current.as_mut() }
    }

    /// Allocate into `heap`, the heap of the task about to run on this
    /// view's thread, until [`leave_task`](Heap::leave_task).
    ///
    /// # Safety
    ///
    /// `heap` must stay where it is, and be used by nothing else, until
    /// then.
    pub unsafe fn enter_task(&mut self, heap: &mut TaskHeap) {
        self.current = NonNull::from(heap);
    }

    /// Allocate into this view's own heap again, as a task stops running
    /// on its thread.
    pub fn leave_task(&mut self) {
        self.current = NonNull::from(&mut *self.own);
    }

    /// Make every object a task heap reaches from `value` old, for a value
    /// about to be seen by another task: sent on a channel, or captured by
    /// a task being spawned. Nothing outside a task's heap may point into
    /// it, so that the task can collect it alone. With a single young heap
    /// (the VM's), this does nothing.
    pub fn promote(&self, value: &Value) {
        if !self.store.task_heaps {
            return;
        }
        let th = self.current();
        let tag = th.tag;
        if tag == 0 || th.shared {
            return;
        }
        let cycle = next_mark();
        let born_from = th.last_cycle;
        let active = self.store.major_active.load(Relaxed);
        let color = self.store.major_color.load(Relaxed);
        let slot_count = self.store.slot_count.load(Relaxed);
        let mut work: Vec<Gc> = value.handle().into_iter().collect();
        let mut queued = Vec::new();
        let (mut bytes, mut slots) = (0usize, 0usize);
        while let Some(gc) = work.pop() {
            if gc.0 as usize >= slot_count {
                continue;
            }
            let slot = self.table.slot(gc);
            if slot.owner.load(Relaxed) != tag {
                continue;
            }
            // SAFETY: the object is this task's, so nothing else changes it.
            let Some(obj) = (unsafe { &*slot.obj.get() }) else {
                continue;
            };
            slot.owner.store(0, Relaxed);
            self.make_old(gc, slot, active, color, &mut queued);
            slots += 1;
            bytes += Self::push_children(obj, cycle, born_from, &mut work);
        }
        self.store.old_bytes.fetch_add(bytes, Relaxed);
        self.store.old_slots.fetch_add(slots, Relaxed);
        if !queued.is_empty() {
            self.store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend(queued);
        }
    }

    /// Push the handles `obj` holds to `work`, entering list, map, and
    /// sorted-map nodes born since `born_from` that this traversal (its
    /// `cycle`) hasn't. Returns the bytes of the object and the nodes
    /// entered.
    fn push_children(obj: &Obj, cycle: u32, born_from: u32, work: &mut Vec<Gc>) -> usize {
        let add = |work: &mut Vec<Gc>, v: &Value| work.extend(v.handle());
        match obj {
            Obj::List(l) => {
                size_of::<Option<Obj>>() + l.visit_unseen(cycle, born_from, |v| add(work, v))
            }
            Obj::Map(m) | Obj::Set(m) => {
                size_of::<Option<Obj>>() + m.visit_unseen(cycle, born_from, |v| add(work, v))
            }
            Obj::SortedMap(t) | Obj::SortedSet(t) => {
                size_of::<Option<Obj>>() + t.visit_unseen(cycle, born_from, |v| add(work, v))
            }
            other => {
                match other {
                    Obj::Closure(c) => c.upvalues.iter().for_each(|v| add(work, v)),
                    Obj::Cell(v) => add(work, v),
                    Obj::Data(_, fields) => fields.iter().for_each(|v| add(work, v)),
                    Obj::Buffer(e) | Obj::Array(e) => e.values().iter().for_each(|v| add(work, v)),
                    Obj::Task(t) => {
                        if let Some(v) = &t.result {
                            add(work, v);
                        }
                    }
                    Obj::Channel(c) => {
                        let c = c.lock().unwrap_or_else(PoisonError::into_inner);
                        c.buffer
                            .iter()
                            .chain(c.senders.iter().map(|(_, _, v)| v))
                            .for_each(|v| add(work, v));
                    }
                    Obj::Str(_)
                    | Obj::Scope(_)
                    | Obj::List(_)
                    | Obj::Map(_)
                    | Obj::Set(_)
                    | Obj::SortedMap(_)
                    | Obj::SortedSet(_) => {}
                }
                other.size()
            }
        }
    }

    /// Make the young object in `slot` old, clearing its minor mark. Old
    /// slots are swept by major colour, so outside a major cycle it takes
    /// the current colour, as live; during one it is marked for the cycle,
    /// and queued if newly marked, so that what it reaches is kept.
    fn make_old(&self, gc: Gc, slot: &Slot, active: bool, color: u32, queued: &mut Vec<Gc>) {
        let mut flags = slot.flags.load(Relaxed);
        loop {
            let mut next = (flags | OLD) & !MINOR;
            if !active {
                next = with_major(next, color);
            }
            match slot
                .flags
                .compare_exchange_weak(flags, next, Relaxed, Relaxed)
            {
                Ok(_) => break,
                Err(now) => flags = now,
            }
        }
        if active && major_bits(flags) != color && self.major_mark_bits(gc, color) {
            queued.push(gc);
        }
    }

    /// Collect the current task heap alone: mark its young objects that
    /// `roots`, `extra`, the old objects it wrote (its remembered set),
    /// and, during a major cycle, its young objects that cycle has marked
    /// reach; make those old, and free the rest, here and now. Nothing else
    /// points into a task heap, so no other thread need stop.
    pub fn minor<'a>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
    ) {
        self.minor_inner(roots, extra, true);
    }

    /// A minor collection, as [`minor`](Heap::minor), that leaves out the
    /// remembered set when `remembered` is false: during a full major
    /// collection, which reaches the young children of every live old
    /// object, the dead old objects the task wrote would keep theirs.
    fn minor_inner<'a>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
        remembered: bool,
    ) {
        self.count();
        let store = self.store.clone();
        if self.current().shared {
            return;
        }
        if self.stress {
            let n = store.stress_collections.fetch_add(1, Relaxed);
            if n % STRESS_MAJOR_EVERY == STRESS_MAJOR_EVERY - 1 {
                store.stress_major_due.store(true, Relaxed);
            }
        }
        let trace = store.trace;
        let collection = if trace {
            store.collections.fetch_add(1, Relaxed) + 1
        } else {
            0
        };
        let started = trace.then(Instant::now);
        let cycle = next_mark();
        let active = store.major_active.load(Relaxed);
        let color = store.major_color.load(Relaxed);
        let slot_count = store.slot_count.load(Relaxed);
        let table = self.table;
        let th = self.current_mut();
        let tag = th.tag;
        let born_from = th.last_cycle;
        let young = std::mem::take(&mut th.young);
        let use_remembered = remembered;
        let remembered = std::mem::take(&mut th.remembered);
        let mut cards = std::mem::take(&mut th.cards);
        th.bytes = 0;
        th.last_cycle = cycle;
        let mut work: Vec<Gc> = roots.into_iter().filter_map(Value::handle).collect();
        work.extend(extra);
        if active {
            for &gc in &young {
                let slot = table.slot(gc);
                let flags = slot.flags.load(Relaxed);
                if slot.owner.load(Relaxed) == tag && flags & OLD == 0 && major_bits(flags) == color
                {
                    work.push(gc);
                }
            }
        }
        if !use_remembered {
            cards.clear();
        }
        for gc in remembered {
            let slot = table.slot(gc);
            slot.flags.fetch_and(!REMEMBERED, Relaxed);
            if !use_remembered {
                continue;
            }
            // SAFETY: an object this task wrote is its own to read.
            if let Some(obj) = unsafe { &*slot.obj.get() } {
                Self::scan_children(obj, None, &mut work);
            }
        }
        for (gc, cards) in cards {
            // SAFETY: as above.
            if let Some(obj) = unsafe { &*table.slot(gc).obj.get() } {
                Self::scan_children(obj, Some(&cards), &mut work);
            }
        }
        let (mut bytes, mut slots) = (0usize, 0usize);
        if tag != 0 {
            while let Some(gc) = work.pop() {
                // A stale register may hold a handle that was never made,
                // or was freed and made again by another task.
                if gc.0 as usize >= slot_count {
                    continue;
                }
                let slot = table.slot(gc);
                if slot.owner.load(Relaxed) != tag {
                    continue;
                }
                // SAFETY: the object is this task's, so nothing else changes it.
                let Some(obj) = (unsafe { &*slot.obj.get() }) else {
                    continue;
                };
                if slot.flags.fetch_or(MINOR, Relaxed) & MINOR != 0 {
                    continue;
                }
                slots += 1;
                bytes += Self::push_children(obj, cycle, born_from, &mut work);
            }
        }
        let marked = started.map(|t| t.elapsed());
        let mut garbage = Vec::new();
        let mut queued = Vec::new();
        for gc in young {
            let slot = table.slot(gc);
            if slot.owner.load(Relaxed) != tag {
                continue;
            }
            if slot.flags.load(Relaxed) & MINOR != 0 {
                slot.owner.store(0, Relaxed);
                self.make_old(gc, slot, active, color, &mut queued);
                continue;
            }
            // SAFETY: the object is this task's, and unreachable.
            if let Some(obj) = unsafe { (&mut *slot.obj.get()).take() } {
                garbage.push(obj);
                slot.flags.store(0, Relaxed);
                slot.owner.store(RESERVED, Relaxed);
                self.taken.push(gc.0);
            }
        }
        store.old_bytes.fetch_add(bytes, Relaxed);
        store.old_slots.fetch_add(slots, Relaxed);
        if !queued.is_empty() {
            store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend(queued);
        }
        CURRENT_BIRTH.fetch_max(cycle, Relaxed);
        self.live -= garbage.len() as isize;
        self.give_back();
        let swept = started.map(|t| t.elapsed());
        let freed = garbage.len();
        drop(garbage);
        if let (Some(started), Some(marked), Some(swept)) = (started, marked, swept) {
            eprintln!(
                "gc #{collection} minor mark {:.3} ms, sweep {:.3} ms, drop {:.3} ms, promoted {bytes} bytes in {slots} slots, {freed} garbage objects",
                millis(marked),
                millis(swept - marked),
                millis(started.elapsed() - swept),
            );
        }
        self.count();
    }

    /// Give the store back the free slots this view holds beyond what it
    /// needs, which a minor collection can leave it with many of.
    fn give_back(&mut self) {
        if self.taken.len() <= 4 * TAKE {
            return;
        }
        self.taken.sort_unstable_by(|a, b| b.cmp(a));
        let extra = self.taken.len() - 2 * TAKE;
        let mut slots = self.store.slots();
        slots.free.extend(self.taken.drain(..extra));
    }

    fn scan_children(obj: &Obj, cards: Option<&[u64]>, work: &mut Vec<Gc>) {
        let mut add = |v: &Value| work.extend(v.handle());
        match obj {
            Obj::Cell(v) => add(v),
            Obj::Closure(c) => c.upvalues.iter().for_each(&mut add),
            Obj::Data(_, fields) => fields.iter().for_each(&mut add),
            Obj::Buffer(Elements::Values(values)) => match cards {
                Some(words) => {
                    for (word_index, &word) in words.iter().enumerate() {
                        let mut bits = word;
                        while bits != 0 {
                            let card = word_index * 64 + bits.trailing_zeros() as usize;
                            bits &= bits - 1;
                            let start = card * CARD;
                            if start < values.len() {
                                let end = (start + CARD).min(values.len());
                                values[start..end].iter().for_each(&mut add);
                            }
                        }
                    }
                }
                None => values.iter().for_each(&mut add),
            },
            Obj::Array(e) => e.values().iter().for_each(&mut add),
            Obj::Task(t) => {
                if let Some(v) = &t.result {
                    add(v);
                }
            }
            Obj::Channel(c) => {
                let c = c.lock().unwrap_or_else(PoisonError::into_inner);
                c.buffer
                    .iter()
                    .chain(c.senders.iter().map(|(_, _, v)| v))
                    .for_each(&mut add);
            }
            Obj::Str(_)
            | Obj::Scope(_)
            | Obj::List(_)
            | Obj::Map(_)
            | Obj::Set(_)
            | Obj::SortedMap(_)
            | Obj::SortedSet(_)
            | Obj::Buffer(_) => {}
        }
    }

    /// Whether the heap wants a stop for major work: to start a major
    /// cycle, because the old generation has doubled since the last, or
    /// to mark a slice of the one under way.
    pub fn wants_major(&self) -> bool {
        if self.stress {
            return self.needs_major();
        }
        self.major_due
    }

    /// Whether the heap wants major work, looked at afresh: what
    /// [`wants_major`](Heap::wants_major) gives, as of this view's last
    /// [`count`](Heap::count), so that each allocation needn't read what
    /// every other thread writes.
    pub fn needs_major(&self) -> bool {
        let store = &self.store;
        if store.major_active.load(Relaxed) {
            return self.stress
                || store.allocated.load(Relaxed) + self.bytes >= store.min_threshold.load(Relaxed);
        }
        if self.stress {
            return store.stress_major_due.load(Relaxed);
        }
        store.old_bytes.load(Relaxed) >= store.major_threshold.load(Relaxed)
    }

    /// Do the major work the heap wants, while every other view is
    /// stopped: start a major cycle from `roots`, every root of every task,
    /// or mark a slice of the one under way, and end it once its work is
    /// done. Old objects it didn't mark are then swept lazily.
    pub fn major_step(&mut self, roots: Vec<Gc>) {
        self.count();
        let store = self.store.clone();
        let trace = store.trace;
        let started = trace.then(Instant::now);
        let starting = !store.major_active.load(Relaxed);
        if starting {
            if !self.needs_major() {
                return;
            }
            store.stress_major_due.store(false, Relaxed);
            self.major_start(&roots);
        }
        // A slice marks as many objects as there were 64 bytes made since
        // the last: what was made before the cycle started doesn't count,
        // so the stop that starts it does little more than mark the roots.
        let allocated = store.allocated.swap(0, Relaxed);
        let budget = if self.stress {
            8
        } else if starting {
            64
        } else {
            (allocated / 64).clamp(64, 65536)
        };
        let finished = self.major_slice(budget);
        if finished {
            let live_bytes = store.major_live_bytes.load(Relaxed);
            let live_slots = store.major_live_slots.load(Relaxed);
            self.major_finish(live_bytes, live_slots);
        }
        if let Some(started) = started {
            let collection = store.collections.fetch_add(1, Relaxed) + 1;
            let what = match (starting, finished) {
                (true, true) => "start and end",
                (true, false) => "start",
                (false, true) => "end",
                (false, false) => "slice",
            };
            eprintln!(
                "gc #{collection} major {what} {:.3} ms, old {} bytes in {} slots, {} slots used",
                millis(started.elapsed()),
                store.old_bytes.load(Relaxed),
                store.old_slots.load(Relaxed),
                store.slot_count.load(Relaxed),
            );
        }
        self.count();
    }

    /// Collect the current heap: the major work the heap wants, then a
    /// minor collection, for the VM, which runs every task on one thread
    /// and so needs no other view to stop. Every live value must be in
    /// `roots`, or reachable from them or `extra`.
    pub fn collect<'a>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
    ) -> Garbage {
        let roots: Vec<&Value> = roots.into_iter().collect();
        let extra: Vec<Gc> = extra.into_iter().collect();
        // One thread runs every task, so each collection marks a slice of
        // a major cycle under way, as it is free to.
        if self.store.major_active.load(Relaxed) || self.needs_major() {
            let handles = roots
                .iter()
                .filter_map(|v| v.handle())
                .chain(extra.iter().copied())
                .collect();
            self.major_step(handles);
        }
        self.minor(roots, extra);
        Garbage {
            objects: Vec::new(),
            trace: None,
        }
    }

    /// Collect both young and old objects, all at once, whether or not old
    /// bytes have doubled. Used by tests and by the VM's explicit
    /// collection.
    pub fn collect_major<'a>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
    ) -> Garbage {
        self.count();
        let roots: Vec<&Value> = roots.into_iter().collect();
        let extra: Vec<Gc> = extra.into_iter().collect();
        let handles: Vec<Gc> = roots
            .iter()
            .filter_map(|v| v.handle())
            .chain(extra.iter().copied())
            .collect();
        // A new cycle, even if one is under way: its snapshot would keep
        // what has died since.
        self.major_start(&handles);
        while !self.major_slice(usize::MAX) {}
        // The young objects the cycle marked are kept, and made old.
        self.minor_inner(roots, extra, false);
        while !self.major_slice(usize::MAX) {}
        let live_bytes = self.store.major_live_bytes.load(Relaxed);
        let live_slots = self.store.major_live_slots.load(Relaxed);
        self.major_finish(live_bytes, live_slots);
        self.store.allocated.store(0, Relaxed);
        self.count();
        Garbage {
            objects: Vec::new(),
            trace: None,
        }
    }
}

impl Drop for Heap {
    /// Give back the slots this view took, and its counts.
    fn drop(&mut self) {
        self.count();
        let taken = std::mem::take(&mut self.taken);
        if taken.is_empty() {
            return;
        }
        let mut slots = self.store.slots();
        for &index in &taken {
            let slot = self.table.slot(Gc(index));
            slot.owner.store(RESERVED, Relaxed);
            slot.flags.store(0, Relaxed);
        }
        slots.free.extend(taken);
    }
}

impl Store {
    fn slots(&self) -> MutexGuard<'_, Slots> {
        self.slots.lock().unwrap_or_else(|e| e.into_inner())
    }

    /// Make `GROWTH` more slots usable.
    fn grow(&self, slots: &mut Slots) {
        let from = Table::bytes(slots.usable);
        let more = Table::bytes(GROWTH);
        assert!(slots.usable + GROWTH <= MAX_OBJECTS, "the heap is full");
        // SAFETY: inside the mapping the table reserved, past what is
        // usable.
        let grown = unsafe { vmem::commit(self.table.slots.as_ptr().cast::<u8>().add(from), more) };
        if let Err(e) = grown {
            panic!("could not grow the heap: {e}");
        }
        // The new pages are zero, which isn't a free slot: `None` isn't
        // zero bytes. So each gets one written in.
        for i in slots.usable..slots.usable + GROWTH {
            // SAFETY: just made usable, and nothing reads it yet.
            unsafe {
                self.table.slots.as_ptr().add(i).write(Slot {
                    obj: UnsafeCell::new(None),
                    owner: AtomicU32::new(0),
                    flags: AtomicU32::new(0),
                })
            };
        }
        slots.usable += GROWTH;
    }
}

impl Drop for Store {
    fn drop(&mut self) {
        let len = self.slots.get_mut().unwrap_or_else(|e| e.into_inner()).len;
        for i in 0..len {
            // SAFETY: the last view is gone, so nothing else uses objects.
            unsafe { (*(*self.table.slots.as_ptr().add(i)).obj.get()).take() };
        }
        // SAFETY: the mapping `Table::reserve` made, which no copy of the
        // table may use once the heap is gone.
        unsafe { vmem::release(self.table.slots.as_ptr().cast(), Table::bytes(MAX_OBJECTS)) };
    }
}

impl Default for Heap {
    fn default() -> Self {
        Self::new()
    }
}

impl Deref for Heap {
    type Target = Table;

    fn deref(&self) -> &Table {
        &self.table
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn c_strings_borrow_the_aja_bytes() {
        let mut heap = Heap::new();
        for text in ["", "héllo"] {
            let gc = heap.alloc_str(text.into());
            let ptr = heap.c_string(gc).unwrap();
            assert_eq!(ptr, heap.str(gc).as_ptr().cast());
            assert_eq!(ptr, heap.c_string(gc).unwrap());
            assert_eq!(
                unsafe { std::ffi::CStr::from_ptr(ptr) }.to_bytes(),
                text.as_bytes()
            );
        }
        let gc = heap.alloc_str("a\0".into());
        assert_eq!(heap.str(gc), "a\0");
        assert!(heap.c_string(gc).is_err());
    }

    #[test]
    fn objects_stay_where_they_are_as_the_heap_grows() {
        let mut heap = Heap::new();
        let first = heap.alloc_str("first".into());
        let reader: Table = *heap;
        let at: *const str = reader.str(first);
        for i in 0..3 * GROWTH {
            heap.alloc_str(i.to_string());
        }
        assert!(std::ptr::eq(at, reader.str(first)));
        assert_eq!(reader.str(first), "first");
        assert_eq!(heap.live(), 3 * GROWTH + 1);
    }

    #[test]
    fn views_of_a_heap_make_objects_in_slots_of_their_own() {
        let mut a = Heap::new();
        let mut b = a.share();
        let mut made = Vec::new();
        for i in 0..3 * TAKE {
            made.push((a.alloc_str(format!("a{i}")), format!("a{i}")));
            made.push((b.alloc_str(format!("b{i}")), format!("b{i}")));
        }
        let mut handles: Vec<Gc> = made.iter().map(|(gc, _)| *gc).collect();
        handles.sort_unstable_by_key(|gc| gc.0);
        handles.dedup();
        assert_eq!(handles.len(), made.len());
        for (gc, text) in &made {
            assert_eq!(a.str(*gc), text);
            assert_eq!(b.str(*gc), text);
        }
        b.count();
        assert_eq!(a.live(), made.len());
        // Each view collects its own young objects: what each made and
        // doesn't keep is freed.
        let kept: Vec<Value> = made[..2].iter().map(|(gc, _)| Value::Str(*gc)).collect();
        a.collect(&kept, []);
        b.collect(&kept, []);
        b.count();
        assert_eq!(a.live(), 2);
        drop(b);
        assert_eq!(a.str(made[1].0), "b0");
    }

    #[test]
    fn lazy_sweeping_frees_old_garbage_when_a_view_takes_slots() {
        let mut heap = Heap::new();
        let kept_gc = heap.alloc_str("kept".into());
        let kept = Value::Str(kept_gc);
        let mut old = Vec::new();
        for i in 0..1000 {
            old.push(Value::Str(heap.alloc_str(format!("garbage {i}"))));
        }
        // Made old, then dropped: a major collection marks only `kept`.
        heap.collect(old.iter().chain([&kept]), []);
        let roots = [kept];
        heap.collect_major(&roots, []);
        let before = heap.live();
        assert!(before > 1000, "old garbage stays until swept: {before}");
        let mut made = Vec::new();
        for i in 0..(TAKE * 4) {
            made.push(Value::Str(heap.alloc_str(format!("new {i}"))));
        }
        // Sweeping the old garbage as the view took slots leaves the kept
        // object and what it has made since.
        assert_eq!(heap.live(), 1 + made.len());
        assert_eq!(heap.str(kept_gc), "kept");
    }

    #[test]
    fn a_minor_collection_frees_young_garbage_at_once() {
        let mut heap = Heap::new();
        let kept = Value::Str(heap.alloc_str("kept".into()));
        for i in 0..1000 {
            heap.alloc_str(format!("garbage {i}"));
        }
        heap.collect(&[kept.clone()], []);
        assert_eq!(heap.live(), 1);
        // The freed slots are used again.
        let len = heap.store.slot_count.load(Relaxed);
        for i in 0..1000 {
            heap.alloc_str(format!("again {i}"));
        }
        assert_eq!(heap.store.slot_count.load(Relaxed), len);
    }

    #[test]
    fn a_task_heap_is_collected_alone() {
        let mut heap = Heap::with_task_heaps();
        let mut a = TaskHeap::new();
        let mut b = TaskHeap::new();
        // SAFETY: each task heap outlives its use, and only this thread
        // uses it.
        unsafe { heap.enter_task(&mut a) };
        let a_kept = heap.alloc_str("a kept".into());
        heap.alloc_str("a garbage".into());
        unsafe { heap.enter_task(&mut b) };
        let b_young = heap.alloc_str("b young".into());
        // Task a collects with only its own roots: b's object stays.
        unsafe { heap.enter_task(&mut a) };
        heap.minor(&[Value::Str(a_kept)], []);
        assert_eq!(heap.str(a_kept), "a kept");
        assert_eq!(heap.str(b_young), "b young");
        assert_eq!(heap.live(), 2);
        unsafe { heap.enter_task(&mut b) };
        heap.minor(&[], []);
        heap.leave_task();
        assert_eq!(heap.live(), 1);
    }

    #[test]
    fn a_promoted_value_outlives_its_task() {
        let mut heap = Heap::with_task_heaps();
        let mut task = TaskHeap::new();
        unsafe { heap.enter_task(&mut task) };
        let s = heap.alloc_str("sent".into());
        let mut list = List::default();
        list.push(Value::Str(s));
        let list = Value::List(heap.alloc_list(list));
        heap.alloc_str("garbage".into());
        heap.promote(&list);
        // The task ends keeping nothing: what it sent is old, and stays.
        heap.minor(&[], []);
        heap.leave_task();
        drop(task);
        assert_eq!(heap.live(), 2);
        assert_eq!(heap.list(list.handle().unwrap()).len(), 1);
        assert_eq!(heap.str(s), "sent");
    }

    #[test]
    fn a_stale_young_handle_is_skipped() {
        let mut heap = Heap::with_task_heaps();
        let mut a = TaskHeap::new();
        let mut b = TaskHeap::new();
        unsafe { heap.enter_task(&mut a) };
        let gc = heap.alloc_str("a".into());
        heap.promote(&Value::Str(gc));
        // Freed by a major collection that doesn't keep it, and made
        // again in its slot by task b.
        heap.leave_task();
        heap.collect_major(&[], []);
        heap.sweep_all();
        unsafe { heap.enter_task(&mut b) };
        let mut again = heap.alloc_str("b".into());
        while again != gc {
            again = heap.alloc_str("b".into());
        }
        // Task a's young list still holds the handle; its collection
        // leaves b's object alone.
        unsafe { heap.enter_task(&mut a) };
        heap.minor(&[], []);
        assert_eq!(heap.str(gc), "b");
        heap.leave_task();
    }

    #[test]
    fn an_old_cell_remembers_a_young_value() {
        let mut heap = Heap::new();
        let cell_gc = heap.alloc_cell(Value::Void);
        let roots = [Value::Cell(cell_gc)];
        heap.collect(&roots, []);
        let young = heap.alloc_str("young".into());
        heap.set_cell(cell_gc, Value::Str(young));
        heap.collect(&roots, []);
        heap.sweep_all();
        assert_eq!(heap.str(young), "young");
    }

    #[test]
    fn an_old_buffer_remembers_changed_cards() {
        let mut heap = Heap::new();
        let old = heap.alloc_str("old".into());
        let mut elements = Elements::with_capacity(0);
        elements.push(Value::Str(old));
        let buffer = heap.alloc_buffer(elements);
        let roots = [Value::Buffer(buffer)];
        heap.collect(&roots, []);
        let young = heap.alloc_str("young".into());
        heap.set_buffer_element(buffer, 0, Value::Str(young));
        heap.collect(&roots, []);
        heap.sweep_all();
        assert_eq!(heap.str(young), "young");
        assert_eq!(heap.str(old), "old");
    }

    #[test]
    fn an_incremental_major_keeps_overwritten_and_new_values() {
        let mut heap = Heap::new();
        let old = heap.alloc_str("old".into());
        let cell = heap.alloc_cell(Value::Str(old));
        let mut list = List::default();
        for i in 0..200 {
            let s = heap.alloc_str(format!("item {i}"));
            list.push(Value::Str(s));
        }
        let list = heap.alloc_list(list);
        let roots = [Value::Cell(cell), Value::List(list)];
        // Promote the roots to old first.
        heap.collect(&roots, []);
        heap.store.major_threshold.store(0, Relaxed);
        heap.store.allocated.store(0, Relaxed);
        // Start an incremental major cycle; the slice leaves work over.
        heap.collect(&roots, []);
        assert!(heap.store.major_active.load(Relaxed));
        // Neither value is a root when the cell is overwritten; the barrier
        // must keep the old value, and allocation keeps the new one.
        let new = heap.alloc_str("new".into());
        heap.set_cell(cell, Value::Str(new));
        while heap.store.major_active.load(Relaxed) {
            heap.collect(&roots, []);
        }
        heap.sweep_all();
        assert_eq!(heap.str(old), "old");
        assert_eq!(heap.str(new), "new");
    }

    #[test]
    fn a_slot_is_small() {
        // Boxing the state of scopes, tasks, and channels keeps every slot
        // as small as the biggest of the common objects.
        assert!(size_of::<Slot>() <= 48, "{}", size_of::<Slot>());
    }
}
