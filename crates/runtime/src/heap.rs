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
    cell::{Cell, UnsafeCell},
    cmp::Ordering,
    collections::HashSet,
    hash::{BuildHasher, DefaultHasher, Hash, Hasher, RandomState},
    ops::Deref,
    ptr::NonNull,
    sync::{
        atomic::{AtomicBool, AtomicIsize, AtomicU64, AtomicUsize, Ordering::Relaxed},
        Arc, Mutex, MutexGuard, OnceLock, PoisonError,
    },
};

use super::{
    buffer::Elements,
    bytecode::{Layout, Proto},
    hamt::Hamt,
    list::List,
    scheduler::TaskId,
    sorted::Tree,
    value::Value,
};

/// A handle to an object on the heap.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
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
}

/// Collect once the heap uses this many bytes, at the least: about a
/// thousand small objects.
const MIN_THRESHOLD: usize = 64 << 10;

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
    /// Whether the collector has found the object reachable.
    marked: Cell<bool>,
    /// Whether the object has been found to reach no cell (see
    /// [`Table::reaches_cell`]). Objects never change once made, so that
    /// stays true until the slot is reused.
    cell_free: AtomicBool,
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
        let mut seen_nodes = HashSet::new();
        while let Some(gc) = work.pop() {
            if self.slot(gc).cell_free.load(Relaxed) || !visited.insert(gc.0) {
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
                    l.visit_unseen(&mut seen_nodes, add);
                }
                Obj::Map(m) | Obj::Set(m) => {
                    m.visit_unseen(&mut seen_nodes, add);
                }
                Obj::SortedMap(t) | Obj::SortedSet(t) => {
                    t.visit_unseen(&mut seen_nodes, add);
                }
                // Handles to share. What is sent on a channel was checked
                // when it was sent.
                Obj::Str(_) | Obj::Scope(_) | Obj::Task(_) | Obj::Channel(_) => {}
            }
        }
        for i in visited {
            self.slot(Gc(i)).cell_free.store(true, Relaxed);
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
        // SAFETY: an anonymous mapping that nothing else refers to, with no
        // access: the system only counts what `Heap::grow` makes usable.
        let start = unsafe {
            libc::mmap(
                std::ptr::null_mut(),
                Table::bytes(MAX_OBJECTS),
                libc::PROT_NONE,
                libc::MAP_PRIVATE | libc::MAP_ANON,
                -1,
                0,
            )
        };
        if start == libc::MAP_FAILED {
            panic!(
                "could not reserve memory for the heap: {}",
                std::io::Error::last_os_error()
            );
        }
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
    /// How many objects haven't been freed, as the views have counted them.
    live: AtomicIsize,
}

/// The heap's slots.
struct Slots {
    /// How many slots have been used, and how many have been made usable.
    len: usize,
    usable: usize,
    /// Free slots that no view has taken.
    free: Vec<u32>,
}

/// A view of a heap, which one thread uses to make, read, and change its
/// objects (see the module's documentation). A heap is made with one view,
/// and [`share`](Heap::share) makes more.
pub struct Heap {
    store: Arc<Store>,
    /// The store's, here to read objects with one step fewer.
    table: Table,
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
    _objects: Vec<Obj>,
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
            }),
            bytes: AtomicUsize::new(0),
            threshold: AtomicUsize::new(MIN_THRESHOLD),
            min_threshold: AtomicUsize::new(MIN_THRESHOLD),
            live: AtomicIsize::new(0),
        });
        Heap::view(store, false)
    }

    pub(crate) fn random_state(&self) -> &AtomicU64 {
        &self.store.random
    }

    fn view(store: Arc<Store>, stress: bool) -> Heap {
        Heap {
            table: store.table,
            store,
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
    /// towards the next collection.
    pub fn change_buffer<T>(&mut self, gc: Gc, f: impl FnOnce(&mut Elements) -> T) -> T {
        let Obj::Buffer(e) = self.get_mut(gc) else {
            panic!("internal error: object {gc} is not a buffer");
        };
        let before = e.bytes();
        let out = f(e);
        let grew = e.bytes().saturating_sub(before);
        if grew > 0 {
            self.bytes += grew;
            if self.bytes >= COUNT_EVERY {
                self.count();
            }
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
        self.table.slot(Gc(i)).cell_free.store(false, Relaxed);
        Gc(i)
    }

    /// Take free slots for this view's new objects, and return one of them.
    #[cold]
    fn take(&mut self) -> u32 {
        self.count();
        let store = self.store.clone();
        let mut slots = store.slots();
        let from = slots.free.len().saturating_sub(TAKE);
        self.taken.extend(slots.free.drain(from..));
        while self.taken.len() < TAKE {
            if slots.len == slots.usable {
                store.grow(&mut slots);
            }
            self.taken.push(slots.len as u32);
            slots.len += 1;
        }
        // Lowest first, as they were used before views took them.
        self.taken.sort_unstable_by(|a, b| b.cmp(a));
        self.taken.pop().expect("just taken")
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
        match self.get_mut(gc) {
            Obj::Cell(v) => *v = value,
            _ => panic!("internal error: object {gc} is not a cell"),
        }
    }

    /// Fill in a captured value of a closure that was just made, for a
    /// closure that captures itself ([`Capture::Itself`]).
    ///
    /// [`Capture::Itself`]: super::bytecode::Capture::Itself
    pub fn set_upvalue(&mut self, gc: Gc, index: usize, value: Value) {
        match self.get_mut(gc) {
            Obj::Closure(c) => c.upvalues[index] = value,
            _ => panic!("internal error: object {gc} is not a closure"),
        }
    }

    /// Free every object not reachable from `roots` or `extra`: their
    /// slots at once, and what they hold once the [`Garbage`] returned is
    /// dropped, which another view may do while the others go on.
    pub fn collect<'a>(
        &mut self,
        roots: impl IntoIterator<Item = &'a Value>,
        extra: impl IntoIterator<Item = Gc>,
    ) -> Garbage {
        self.count();
        let store = self.store.clone();
        let mut slots = store.slots();
        let len = slots.len;
        // Mark, with an explicit worklist so long chains can't overflow the stack.
        let mut work: Vec<Gc> = roots.into_iter().filter_map(Value::handle).collect();
        work.extend(extra);
        // What the reachable objects use, counting each list node once
        // however many versions of a list share it.
        let mut live_bytes = 0;
        let mut seen_nodes = HashSet::new();
        while let Some(gc) = work.pop() {
            // A register in a frame's window that the frame hasn't written
            // yet may still hold a handle an earlier call left there, to an
            // object freed since, or never made. The frame never reads it,
            // so it is no reason to keep anything; if its slot has been
            // reused, keeping that object a while longer does no harm.
            if gc.0 as usize >= len {
                continue;
            }
            let slot = self.table.slot(gc);
            // SAFETY: every other view is stopped while one collects.
            let Some(obj) = (unsafe { &*slot.obj.get() }) else {
                continue;
            };
            if slot.marked.replace(true) {
                continue;
            }
            live_bytes += match obj {
                Obj::List(l) => {
                    size_of::<Option<Obj>>()
                        + l.visit_unseen(&mut seen_nodes, |v| work.extend(v.handle()))
                }
                Obj::Map(m) | Obj::Set(m) => {
                    size_of::<Option<Obj>>()
                        + m.visit_unseen(&mut seen_nodes, |v| work.extend(v.handle()))
                }
                Obj::SortedMap(t) | Obj::SortedSet(t) => {
                    size_of::<Option<Obj>>()
                        + t.visit_unseen(&mut seen_nodes, |v| work.extend(v.handle()))
                }
                other => other.size(),
            };
            match obj {
                Obj::Closure(c) => work.extend(c.upvalues.iter().filter_map(Value::handle)),
                Obj::Cell(v) => work.extend(v.handle()),
                Obj::Data(_, fields) => work.extend(fields.iter().filter_map(Value::handle)),
                Obj::Buffer(e) | Obj::Array(e) => {
                    work.extend(e.values().iter().filter_map(Value::handle))
                }
                Obj::Str(_)
                | Obj::Scope(_)
                | Obj::List(_)
                | Obj::Map(_)
                | Obj::Set(_)
                | Obj::SortedMap(_)
                | Obj::SortedSet(_) => {}
                Obj::Task(t) => work.extend(t.result.as_ref().and_then(Value::handle)),
                Obj::Channel(c) => {
                    let c = c.lock().unwrap_or_else(PoisonError::into_inner);
                    work.extend(
                        c.buffer
                            .iter()
                            .chain(c.senders.iter().map(|(_, _, v)| v))
                            .filter_map(Value::handle),
                    );
                }
            }
        }

        // Sweep. The slots views have taken are free, so stay as they are.
        let mut garbage = Vec::new();
        for i in 0..len {
            let marked = self.table.slot(Gc(i as u32)).marked.replace(false);
            if marked {
                continue;
            }
            if let Some(obj) = self.slot_mut(i).take() {
                garbage.push(obj);
                slots.free.push(i as u32);
            }
        }
        store.live.fetch_sub(garbage.len() as isize, Relaxed);
        // Collect again once as much has been allocated as survived, so the
        // time spent collecting stays proportional to the time allocating.
        store.bytes.store(live_bytes, Relaxed);
        let min = store.min_threshold.load(Relaxed);
        store.threshold.store((live_bytes * 2).max(min), Relaxed);
        drop(slots);
        self.count();
        Garbage { _objects: garbage }
    }
}

impl Drop for Heap {
    /// Give back the slots this view took, and its counts.
    fn drop(&mut self) {
        self.count();
        let taken = std::mem::take(&mut self.taken);
        self.store.slots().free.extend(taken);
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
        let failed = unsafe {
            libc::mprotect(
                self.table.slots.as_ptr().cast::<u8>().add(from).cast(),
                more,
                libc::PROT_READ | libc::PROT_WRITE,
            )
        } != 0;
        if failed {
            panic!(
                "could not grow the heap: {}",
                std::io::Error::last_os_error()
            );
        }
        // The new pages are zero, which isn't a free slot: `None` isn't
        // zero bytes. So each gets one written in.
        for i in slots.usable..slots.usable + GROWTH {
            // SAFETY: just made usable, and nothing reads it yet.
            unsafe {
                self.table.slots.as_ptr().add(i).write(Slot {
                    obj: UnsafeCell::new(None),
                    marked: Cell::new(false),
                    cell_free: AtomicBool::new(false),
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
        unsafe { libc::munmap(self.table.slots.as_ptr().cast(), Table::bytes(MAX_OBJECTS)) };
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
        assert_eq!(a.live(), 2);
        drop(b);
        assert_eq!(a.str(made[1].0), "b0");
    }

    #[test]
    fn a_slot_is_small() {
        // Boxing the state of scopes, tasks, and channels keeps every slot
        // as small as the biggest of the common objects.
        assert!(size_of::<Slot>() <= 48, "{}", size_of::<Slot>());
    }
}
