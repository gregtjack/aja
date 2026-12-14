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
//! The collector runs only when the VM allocates, at points where every live
//! value is in a register, global, or frame. It runs once the heap's size in
//! bytes has doubled since the last collection, so a few large strings
//! trigger it as surely as many small objects.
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
//! The collector runs only while every other view is stopped, at a point
//! where it keeps no value outside the roots it is given.

use std::{
    cell::UnsafeCell,
    cmp::Ordering,
    collections::{HashMap, HashSet},
    hash::{BuildHasher, DefaultHasher, Hash, Hasher, RandomState},
    ops::Deref,
    ptr::NonNull,
    sync::{
        atomic::{AtomicBool, AtomicIsize, AtomicU32, AtomicU64, AtomicUsize, Ordering::Relaxed},
        Arc, Condvar, Mutex, MutexGuard, OnceLock, PoisonError,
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

/// A slot reserved by a view, not yet holding an object. It is never a
/// collection cycle, so sweeping skips it.
const RESERVED: u32 = u32::MAX;

/// Slot flag: the object is in the old generation.
const OLD: u32 = 1;
/// Slot flag: the old object has been written since its last scan.
const REMEMBERED: u32 = 2;
/// Slot flag: the object can reach no cell (see [`Table::reaches_cell`]).
const CELL_FREE: u32 = 4;
/// The low flag bits; the major cycle colour lives above them.
const FLAGS_MASK: u32 = OLD | REMEMBERED | CELL_FREE;
const MAJOR_SHIFT: u32 = 3;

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
    /// The collection cycle that last marked the object, [`RESERVED`] for
    /// a slot a view has taken but not yet filled, or 0.
    marked: AtomicU32,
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

/// The young objects one view has made since the last collection.
struct Young {
    slots: UnsafeCell<Vec<Gc>>,
}

// SAFETY: only the view that owns a list pushes to it, and a collection
// reads it only while every view is stopped.
unsafe impl Send for Young {}
unsafe impl Sync for Young {}

impl Young {
    fn new() -> Arc<Young> {
        Arc::new(Young {
            slots: UnsafeCell::new(Vec::new()),
        })
    }

    fn push(&self, gc: Gc) {
        // SAFETY: this view is the only one changing the vector.
        unsafe { (&mut *self.slots.get()).push(gc) };
    }
}

/// Old objects written since the last collection, whose children a minor
/// collection must scan. Buffers keep a card per changed run of elements.
#[derive(Default)]
struct Remembered {
    objects: Vec<Gc>,
    buffers: HashMap<Gc, Vec<u64>>,
}

/// What the views of a heap share: the objects, and which slots are free.
struct Store {
    table: Table,
    /// One random stream per program, even when tasks migrate between workers.
    random: AtomicU64,
    slots: Mutex<Slots>,
    /// The bytes the objects that survived the last collection use, plus
    /// the [`Obj::size`] of each object allocated since, as the views have
    /// counted them.
    bytes: AtomicUsize,
    /// Collect when `bytes` would pass this.
    threshold: AtomicUsize,
    /// The least `threshold` is.
    min_threshold: AtomicUsize,
    /// The bytes and slots of old-generation objects.
    old_bytes: AtomicUsize,
    old_slots: AtomicUsize,
    /// Run a major collection once `old_bytes` passes this.
    major_threshold: AtomicUsize,
    /// How many objects haven't been freed, as the views have counted them.
    live: AtomicIsize,
    /// The current collection cycle, which new objects are marked with.
    cycle: AtomicU32,
    /// The cycle of the last collection on this heap; nodes younger than
    /// this are entered by a minor collection.
    last_cycle: AtomicU32,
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
    /// Bytes allocated since the last collection, for major mark slices.
    allocated: AtomicUsize,
    /// The young lists of every view of this heap.
    young_lists: Mutex<Vec<Arc<Young>>>,
    /// Old objects written since the last collection.
    remembered: Mutex<Remembered>,
    /// How many stress collections have run, to schedule major ones.
    stress_collections: AtomicUsize,
    /// Whether to print a line for each collection and garbage drop, from
    /// `AJA_GC=trace`.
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
    /// Handles this view has made since the last collection.
    young: Arc<Young>,
    /// Free slots this view has taken, for its new objects.
    taken: Vec<u32>,
    /// The bytes and objects this view has made since it last added them
    /// to the store's counts.
    bytes: usize,
    live: isize,
    /// How many bytes the heap could take before a collection, when this
    /// view last added to its count, and how many this view makes before
    /// it adds them and looks again: no more than [`COUNT_EVERY`], so that
    /// views looking at the count at once don't overshoot by much.
    left: usize,
    room: usize,
    /// Collect before every allocation, to flush out values the VM forgot to
    /// keep reachable. Used by tests.
    pub stress: bool,
    /// What this view's thread does around a call that may block.
    blocking: Option<Arc<dyn Blocking>>,
}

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

/// How many handles a marker takes from the shared work queue at a time.
const MARK_BATCH: usize = 64;

struct MarkWork {
    /// Handles that idle markers can take, in batches, or steal.
    queue: Vec<Gc>,
    /// Markers waiting for work or for another marker to finish.
    idle: usize,
    /// Markers taking part, including the one that started the collection.
    markers: usize,
    /// Whether every marker has finished.
    done: bool,
}

/// One collection's parallel mark. The collecting worker drives it, and
/// other stopped workers join it to help while the views are stopped.
pub(crate) struct MarkJob {
    table: Table,
    cycle: u32,
    /// Whether this is a minor collection: old slots are skipped.
    minor: bool,
    /// For a minor collection, the cycle nodes made before it must be
    /// older than; 0 enters every node for a major collection.
    born_from: u32,
    /// The number of slots in use when marking started.
    len: usize,
    work: Mutex<MarkWork>,
    cv: Condvar,
    /// How many markers are idle, for a busy marker to see without a lock.
    waiting: AtomicUsize,
    live_bytes: AtomicUsize,
    live_slots: AtomicUsize,
}

impl MarkJob {
    fn new(table: Table, cycle: u32, minor: bool, born_from: u32, len: usize) -> MarkJob {
        MarkJob {
            table,
            cycle,
            minor,
            born_from,
            len,
            work: Mutex::new(MarkWork {
                queue: Vec::new(),
                idle: 0,
                markers: 1,
                done: false,
            }),
            cv: Condvar::new(),
            waiting: AtomicUsize::new(0),
            live_bytes: AtomicUsize::new(0),
            live_slots: AtomicUsize::new(0),
        }
    }

    /// Join the mark from another stopped worker, if it isn't done yet.
    pub(crate) fn help(&self) {
        let joined = {
            let mut work = self.work.lock().unwrap_or_else(PoisonError::into_inner);
            if work.done {
                false
            } else {
                work.markers += 1;
                true
            }
        };
        if joined {
            self.run_marker(Vec::new());
        }
    }

    fn mark_gc(&self, gc: Gc, local: &mut Vec<Gc>, bytes: &mut usize, slots: &mut usize) {
        // A stale register may hold a handle that was never made or was
        // freed. Keeping a reused slot a while longer does no harm.
        if gc.0 as usize >= self.len {
            return;
        }
        let slot = self.table.slot(gc);
        // SAFETY: every view that changes objects is stopped for the mark.
        let Some(obj) = (unsafe { &*slot.obj.get() }) else {
            return;
        };
        if self.minor && slot.flags.load(Relaxed) & OLD != 0 {
            return;
        }
        if slot.marked.swap(self.cycle, Relaxed) == self.cycle {
            return;
        }
        *slots += 1;
        *bytes += match obj {
            Obj::List(l) => {
                size_of::<Option<Obj>>()
                    + l.visit_unseen(self.cycle, self.born_from, |v| local.extend(v.handle()))
            }
            Obj::Map(m) | Obj::Set(m) => {
                size_of::<Option<Obj>>()
                    + m.visit_unseen(self.cycle, self.born_from, |v| local.extend(v.handle()))
            }
            Obj::SortedMap(t) | Obj::SortedSet(t) => {
                size_of::<Option<Obj>>()
                    + t.visit_unseen(self.cycle, self.born_from, |v| local.extend(v.handle()))
            }
            other => other.size(),
        };
        match obj {
            Obj::Closure(c) => local.extend(c.upvalues.iter().filter_map(Value::handle)),
            Obj::Cell(v) => local.extend(v.handle()),
            Obj::Data(_, fields) => local.extend(fields.iter().filter_map(Value::handle)),
            Obj::Buffer(e) | Obj::Array(e) => {
                local.extend(e.values().iter().filter_map(Value::handle))
            }
            Obj::Str(_)
            | Obj::Scope(_)
            | Obj::List(_)
            | Obj::Map(_)
            | Obj::Set(_)
            | Obj::SortedMap(_)
            | Obj::SortedSet(_) => {}
            Obj::Task(t) => local.extend(t.result.as_ref().and_then(Value::handle)),
            Obj::Channel(c) => {
                let c = c.lock().unwrap_or_else(PoisonError::into_inner);
                local.extend(
                    c.buffer
                        .iter()
                        .chain(c.senders.iter().map(|(_, _, v)| v))
                        .filter_map(Value::handle),
                );
            }
        }
    }

    fn run_marker(&self, mut local: Vec<Gc>) {
        let mut bytes = 0usize;
        let mut slots = 0usize;
        loop {
            if let Some(gc) = local.pop() {
                self.mark_gc(gc, &mut local, &mut bytes, &mut slots);
                // Let an idle marker take half of a stack that has grown.
                if local.len() > 1 && self.waiting.load(Relaxed) > 0 {
                    let mut work = self.work.lock().unwrap_or_else(PoisonError::into_inner);
                    if !work.done {
                        let half = local.len() / 2;
                        let start = local.len() - half;
                        work.queue.extend(local.drain(start..));
                        drop(work);
                        self.cv.notify_all();
                    }
                }
                continue;
            }
            let mut work = self.work.lock().unwrap_or_else(PoisonError::into_inner);
            if work.done {
                break;
            }
            if !work.queue.is_empty() {
                let take = work.queue.len().min(MARK_BATCH);
                let start = work.queue.len() - take;
                local.extend(work.queue.drain(start..));
                drop(work);
                continue;
            }
            self.live_bytes.fetch_add(bytes, Relaxed);
            bytes = 0;
            self.live_slots.fetch_add(slots, Relaxed);
            slots = 0;
            work.idle += 1;
            self.waiting.store(work.idle, Relaxed);
            if work.idle >= work.markers {
                work.done = true;
                self.cv.notify_all();
                break;
            }
            while !work.done && work.queue.is_empty() {
                work = self.cv.wait(work).unwrap_or_else(PoisonError::into_inner);
            }
            work.idle -= 1;
            self.waiting.store(work.idle, Relaxed);
            if work.done && work.queue.is_empty() {
                break;
            }
        }
        if bytes != 0 {
            self.live_bytes.fetch_add(bytes, Relaxed);
        }
        if slots != 0 {
            self.live_slots.fetch_add(slots, Relaxed);
        }
    }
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
    pub fn new() -> Self {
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
            bytes: AtomicUsize::new(0),
            threshold: AtomicUsize::new(MIN_THRESHOLD),
            min_threshold: AtomicUsize::new(MIN_THRESHOLD),
            old_bytes: AtomicUsize::new(0),
            old_slots: AtomicUsize::new(0),
            major_threshold: AtomicUsize::new(MIN_THRESHOLD),
            live: AtomicIsize::new(0),
            cycle: AtomicU32::new(0),
            last_cycle: AtomicU32::new(0),
            major_active: AtomicBool::new(false),
            major_color: AtomicU32::new(0),
            major_queue: Mutex::new(Vec::new()),
            major_live_bytes: AtomicUsize::new(0),
            major_live_slots: AtomicUsize::new(0),
            slot_count: AtomicUsize::new(0),
            allocated: AtomicUsize::new(0),
            young_lists: Mutex::new(Vec::new()),
            remembered: Mutex::new(Remembered::default()),
            stress_collections: AtomicUsize::new(0),
            trace: tracing(),
            collections: AtomicU64::new(0),
        });
        Heap::view(store, false)
    }

    pub(crate) fn random_state(&self) -> &AtomicU64 {
        &self.store.random
    }

    fn view(store: Arc<Store>, stress: bool) -> Heap {
        let young = Young::new();
        store
            .young_lists
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .push(young.clone());
        Heap {
            table: store.table,
            store,
            young,
            taken: Vec::new(),
            bytes: 0,
            live: 0,
            left: 0,
            room: 0,
            stress,
            blocking: None,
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

    /// Remember an old object whose field was just written, so a minor
    /// collection scans it. Young objects need no barrier.
    pub(crate) fn remember(&self, gc: Gc) {
        let slot = self.table.slot(gc);
        if slot.flags.load(Relaxed) & OLD == 0 {
            return;
        }
        if slot.flags.fetch_or(REMEMBERED, Relaxed) & REMEMBERED == 0 {
            self.store
                .remembered
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .objects
                .push(gc);
        }
    }

    /// Remember an old object written to, and darken the values it
    /// overwrote and now holds for an incremental major cycle.
    pub(crate) fn remember_write(&self, target: Gc, old: Option<Gc>, new: Option<Gc>) {
        self.remember(target);
        if self.store.major_active.load(Relaxed) {
            if let Some(gc) = old {
                self.major_enqueue(gc);
            }
            if let Some(gc) = new {
                self.major_enqueue(gc);
            }
        }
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
    fn remember_buffer_cards(&self, gc: Gc, start: usize, end: usize) {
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
        let mut remembered = self
            .store
            .remembered
            .lock()
            .unwrap_or_else(PoisonError::into_inner);
        let cards = remembered.buffers.entry(gc).or_default();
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

    /// Add what this view has made to the store's counts, and see how
    /// much more the heap can take before a collection.
    pub fn count(&mut self) {
        let made = std::mem::take(&mut self.bytes);
        self.store.allocated.fetch_add(made, Relaxed);
        let total = self.store.bytes.fetch_add(made, Relaxed) + made;
        if self.live != 0 {
            self.store
                .live
                .fetch_add(std::mem::take(&mut self.live), Relaxed);
        }
        self.left = self.store.threshold.load(Relaxed).saturating_sub(total);
        self.room = self.left.min(COUNT_EVERY);
    }

    /// Collect no more often than once `min` bytes are live: for threads
    /// that would otherwise all stop for every small collection.
    pub fn set_min_threshold(&mut self, min: usize) {
        self.store.min_threshold.store(min, Relaxed);
        self.store.threshold.fetch_max(min, Relaxed);
        self.store.major_threshold.fetch_max(min, Relaxed);
        self.count();
    }

    /// The number of objects not yet freed, counting what other views have
    /// made only as far as they have [`count`](Heap::count)ed it.
    pub fn live(&self) -> usize {
        (self.store.live.load(Relaxed) + self.live) as usize
    }

    /// The bytes used by objects not yet freed, counted as `live` is.
    pub fn bytes(&self) -> usize {
        self.store.bytes.load(Relaxed) + self.bytes
    }

    /// Whether the VM should collect before allocating an object that holds
    /// `extra` bytes besides its fixed size (a string's length, say).
    pub fn wants_collection(&mut self, extra: usize) -> bool {
        let wanted = size_of::<Option<Obj>>() + extra;
        if self.stress {
            return true;
        }
        if self.bytes + wanted <= self.room {
            return false;
        }
        self.count();
        wanted > self.left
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
        let out = self.change_buffer(gc, |e| std::mem::replace(e, Elements::Empty(0)));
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
        self.alloc(Obj::Scope(Box::new(ScopeState {
            owner,
            ..ScopeState::default()
        })))
    }

    pub fn alloc_task(&mut self) -> Gc {
        self.alloc(Obj::Task(Box::default()))
    }

    /// A new, empty channel.
    pub fn alloc_channel(&mut self, capacity: usize) -> Gc {
        self.alloc(Obj::Channel(Box::new(Mutex::new(ChannelState {
            capacity,
            ..ChannelState::default()
        }))))
    }

    fn alloc(&mut self, obj: Obj) -> Gc {
        self.live += 1;
        self.bytes += obj.size();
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
        let slot = self.table.slot(gc);
        slot.flags.store(0, Relaxed);
        // Objects made after a collection, while its lazy sweep is going on,
        // are live for that sweep.
        slot.marked.store(self.store.cycle.load(Relaxed), Relaxed);
        self.young.push(gc);
        if self.store.major_active.load(Relaxed) {
            let color = self.store.major_color.load(Relaxed);
            if self.major_mark_bits(gc, color) {
                self.store
                    .major_queue
                    .lock()
                    .unwrap_or_else(PoisonError::into_inner)
                    .push(gc);
            }
        }
        gc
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
        let cycle = store.cycle.load(Relaxed);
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
                    let marked = slot.marked.load(Relaxed);
                    if marked == RESERVED {
                        continue;
                    }
                    let flags = slot.flags.load(Relaxed);
                    if flags & OLD != 0 {
                        if major_active || major_bits(flags) == major_color {
                            continue;
                        }
                    } else if marked == cycle {
                        continue;
                    }
                    // SAFETY: the slot is below `len`, and `slots` keeps any
                    // view from taking or filling it while it is swept.
                    let obj = unsafe { (&mut *slot.obj.get()).take() };
                    if let Some(obj) = obj {
                        garbage.push(obj);
                        slot.marked.store(RESERVED, Relaxed);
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
                    slot.marked.store(RESERVED, Relaxed);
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
        let cycle = store.cycle.load(Relaxed);
        let major_active = store.major_active.load(Relaxed);
        let major_color = store.major_color.load(Relaxed);
        let mut garbage = Vec::new();
        {
            let mut slots = store.slots();
            let end = slots.len;
            slots.sweep = 0;
            for index in 0..end {
                let slot = table.slot(Gc(index as u32));
                let marked = slot.marked.load(Relaxed);
                if marked == RESERVED {
                    continue;
                }
                let flags = slot.flags.load(Relaxed);
                if flags & OLD != 0 {
                    if major_active || major_bits(flags) == major_color {
                        continue;
                    }
                } else if marked == cycle {
                    continue;
                }
                // SAFETY: `slots` keeps views from taking or filling it.
                if let Some(obj) = unsafe { (&mut *slot.obj.get()).take() } {
                    garbage.push(obj);
                    slot.marked.store(RESERVED, Relaxed);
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

    /// Scan the children of the old objects written since the last minor
    /// collection, and clear their remembered bits.
    fn scan_remembered(&self, work: &mut Vec<Gc>) {
        let (objects, buffers) = {
            let mut remembered = self
                .store
                .remembered
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            (
                std::mem::take(&mut remembered.objects),
                std::mem::take(&mut remembered.buffers),
            )
        };
        for gc in objects {
            let slot = self.table.slot(gc);
            slot.flags.fetch_and(!REMEMBERED, Relaxed);
            // SAFETY: every view is stopped while one collects.
            let Some(obj) = (unsafe { &*slot.obj.get() }) else {
                continue;
            };
            self.scan_children(obj, None, work);
        }
        for (gc, cards) in buffers {
            let slot = self.table.slot(gc);
            // SAFETY: every view is stopped while one collects.
            let Some(obj) = (unsafe { &*slot.obj.get() }) else {
                continue;
            };
            self.scan_children(obj, Some(&cards), work);
        }
    }

    fn clear_remembered(&self) {
        let (objects, buffers) = {
            let mut remembered = self
                .store
                .remembered
                .lock()
                .unwrap_or_else(PoisonError::into_inner);
            (
                std::mem::take(&mut remembered.objects),
                std::mem::take(&mut remembered.buffers),
            )
        };
        for gc in objects {
            self.table.slot(gc).flags.fetch_and(!REMEMBERED, Relaxed);
        }
        drop(buffers);
    }

    fn scan_children(&self, obj: &Obj, cards: Option<&[u64]>, work: &mut Vec<Gc>) {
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

    /// Clear every view's young list, making the survivors old.
    fn promote_young(&self, cycle: u32) {
        let active = self.store.major_active.load(Relaxed);
        let color = self.store.major_color.load(Relaxed);
        let lists: Vec<Arc<Young>> = self
            .store
            .young_lists
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone();
        let mut queued = Vec::new();
        for young in lists {
            // SAFETY: every view is stopped while one collects.
            let entries = unsafe { &mut *young.slots.get() };
            for &gc in entries.iter() {
                let slot = self.table.slot(gc);
                let flags = slot.flags.load(Relaxed);
                if slot.marked.load(Relaxed) == cycle || (active && major_bits(flags) == color) {
                    if active {
                        slot.flags.fetch_or(OLD, Relaxed);
                        if major_bits(flags) != color && self.major_mark_bits(gc, color) {
                            queued.push(gc);
                        }
                    } else {
                        let mut flags = flags;
                        let mut next = with_major(flags, color) | OLD;
                        if next != flags {
                            loop {
                                match slot
                                    .flags
                                    .compare_exchange_weak(flags, next, Relaxed, Relaxed)
                                {
                                    Ok(_) => break,
                                    Err(now) => {
                                        flags = now;
                                        next = with_major(flags, color) | OLD;
                                        if next == flags {
                                            break;
                                        }
                                    }
                                }
                            }
                        }
                    }
                }
            }
            entries.clear();
        }
        if !queued.is_empty() {
            self.store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .extend(queued);
        }
    }

    /// Add the young slots already marked by the running major cycle to a
    /// minor collection's roots, so their young children are promoted too.
    fn seed_major_young(&self, work: &mut Vec<Gc>) {
        if !self.store.major_active.load(Relaxed) {
            return;
        }
        let color = self.store.major_color.load(Relaxed);
        let lists: Vec<Arc<Young>> = self
            .store
            .young_lists
            .lock()
            .unwrap_or_else(PoisonError::into_inner)
            .clone();
        for young in lists {
            // SAFETY: every view is stopped while one collects.
            let entries = unsafe { &mut *young.slots.get() };
            for &gc in entries.iter() {
                let flags = self.table.slot(gc).flags.load(Relaxed);
                if flags & OLD == 0 && major_bits(flags) == color {
                    work.push(gc);
                }
            }
        }
    }

    /// Free every object not reachable from `roots` or `extra`: mark them,
    /// leaving the slots of the unreachable to be swept lazily as views take
    /// free slots and drop what they find there.
    pub fn collect<'a>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
    ) -> Garbage {
        self.collect_inner(roots, extra, |_| {}, false)
    }

    /// Collect both young and old objects, whether or not old bytes have
    /// doubled. Used by tests and by the VM's explicit collection.
    pub fn collect_major<'a>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
    ) -> Garbage {
        self.collect_inner(roots, extra, |_| {}, true)
    }

    pub(crate) fn collect_with<'a, P>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
        publish: P,
    ) -> Garbage
    where
        P: FnOnce(&Arc<MarkJob>),
    {
        self.collect_inner(roots, extra, publish, false)
    }

    fn collect_inner<'a, P>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
        publish: P,
        force_major: bool,
    ) -> Garbage
    where
        P: FnOnce(&Arc<MarkJob>),
    {
        self.count();
        let store = self.store.clone();
        let trace = store.trace;
        let collection = if trace {
            store.collections.fetch_add(1, Relaxed) + 1
        } else {
            0
        };
        let cycle = next_mark();
        store.cycle.store(cycle, Relaxed);
        let slots = store.slots();
        let len = slots.len;
        let mut work: Vec<Gc> = roots.into_iter().filter_map(Value::handle).collect();
        work.extend(extra);
        let mark_started = trace.then(Instant::now);
        if force_major {
            self.clear_remembered();
            self.major_start(&work);
            while !self.major_slice(usize::MAX) {}
            let mark_elapsed = mark_started.map(|started| started.elapsed());
            self.promote_young(cycle);
            let live_bytes = store.major_live_bytes.load(Relaxed);
            let live_slots = store.major_live_slots.load(Relaxed);
            self.major_finish(live_bytes, live_slots);
            let young_budget = store.min_threshold.load(Relaxed);
            store.allocated.store(0, Relaxed);
            store.bytes.store(live_bytes, Relaxed);
            store
                .threshold
                .store(live_bytes.saturating_add(young_budget), Relaxed);
            store.last_cycle.store(cycle, Relaxed);
            CURRENT_BIRTH.fetch_max(cycle, Relaxed);
            drop(slots);
            if trace {
                eprintln!(
                    "gc #{collection} mark {:.3} ms, sweep 0.000 ms, live {live_bytes} bytes in {live_slots} slots, {len} slots used, 0 garbage slots, major",
                    millis(mark_elapsed.expect("timed")),
                );
            }
            self.count();
            return Garbage {
                objects: Vec::new(),
                trace: None,
            };
        }

        let major_active = store.major_active.load(Relaxed);
        let start_major = if major_active {
            false
        } else if self.stress {
            let n = store.stress_collections.fetch_add(1, Relaxed);
            n % STRESS_MAJOR_EVERY == STRESS_MAJOR_EVERY - 1
        } else {
            store.old_bytes.load(Relaxed) >= store.major_threshold.load(Relaxed)
        };
        if start_major {
            self.major_start(&work);
        }
        let allocated = store.allocated.swap(0, Relaxed);
        let budget = if self.stress {
            8
        } else {
            ((allocated / 64).clamp(64, 65536)) as usize
        };
        let mut sliced = false;
        if store.major_active.load(Relaxed) {
            sliced = !self.major_slice(budget);
        }
        if store.major_active.load(Relaxed) {
            self.seed_major_young(&mut work);
        }
        self.scan_remembered(&mut work);
        let born_from = store.last_cycle.load(Relaxed);
        let job = Arc::new(MarkJob::new(self.table, cycle, true, born_from, len));
        publish(&job);
        job.run_marker(work);
        let mark_elapsed = if trace {
            Some(mark_started.expect("timed").elapsed())
        } else {
            None
        };
        let marked_bytes = job.live_bytes.load(Relaxed);
        let marked_slots = job.live_slots.load(Relaxed);
        let mut live_bytes = store.old_bytes.fetch_add(marked_bytes, Relaxed) + marked_bytes;
        let mut live_slots = store.old_slots.fetch_add(marked_slots, Relaxed) + marked_slots;
        self.promote_young(cycle);
        let finished_major = store.major_active.load(Relaxed)
            && !sliced
            && self
                .store
                .major_queue
                .lock()
                .unwrap_or_else(PoisonError::into_inner)
                .is_empty();
        if finished_major {
            live_bytes = store.major_live_bytes.load(Relaxed);
            live_slots = store.major_live_slots.load(Relaxed);
            self.major_finish(live_bytes, live_slots);
        }
        let young_budget = store.min_threshold.load(Relaxed);
        store.bytes.store(live_bytes, Relaxed);
        store
            .threshold
            .store(live_bytes.saturating_add(young_budget), Relaxed);
        store.last_cycle.store(cycle, Relaxed);
        CURRENT_BIRTH.fetch_max(cycle, Relaxed);
        drop(slots);
        if trace {
            let kind = if finished_major { "major" } else { "minor" };
            let major_started = if start_major { ", major started" } else { "" };
            eprintln!(
                "gc #{collection} mark {:.3} ms, sweep 0.000 ms, live {live_bytes} bytes in {live_slots} slots, {len} slots used, 0 garbage slots, {kind}{major_started}",
                millis(mark_elapsed.expect("timed")),
            );
        }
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
            slot.marked.store(RESERVED, Relaxed);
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
                    marked: AtomicU32::new(0),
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
        // What b made and a doesn't keep is freed, and a can reuse it.
        let kept: Vec<Value> = made[..2].iter().map(|(gc, _)| Value::Str(*gc)).collect();
        a.collect(&kept, []);
        a.sweep_all();
        assert_eq!(a.live(), 2);
        drop(b);
        assert_eq!(a.str(made[1].0), "b0");
    }

    #[test]
    fn lazy_sweeping_frees_garbage_when_a_view_takes_slots() {
        let mut heap = Heap::new();
        let kept_gc = heap.alloc_str("kept".into());
        let kept = Value::Str(kept_gc);
        for i in 0..1000 {
            heap.alloc_str(format!("garbage {i}"));
        }
        let roots = [kept];
        heap.collect(&roots, []);
        let before = heap.live();
        assert!(before > 1000, "garbage stays until swept: {before}");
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
    fn other_views_can_help_mark() {
        let mut heap = Heap::new();
        let mut list = List::default();
        let mut strings = Vec::new();
        for i in 0..4000 {
            let gc = heap.alloc_str(format!("item {i}"));
            strings.push(gc);
            list.push(Value::Str(gc));
        }
        let root = Value::List(heap.alloc_list(list));
        let mut helpers = Vec::new();
        heap.collect_with(std::iter::once(&root), [], |job| {
            for _ in 0..3 {
                let job = job.clone();
                helpers.push(std::thread::spawn(move || job.help()));
            }
        });
        for helper in helpers {
            helper.join().unwrap();
        }
        for (i, gc) in strings.iter().enumerate() {
            assert_eq!(heap.str(*gc), format!("item {i}"));
        }
        heap.sweep_all();
        assert_eq!(heap.live(), 4001);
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
