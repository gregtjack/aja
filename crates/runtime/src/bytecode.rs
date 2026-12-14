//! The VM's instruction set and compiled functions.
//!
//! The VM is register-based: each call gets a window of registers, numbered
//! from 0, holding its parameters, locals, and temporaries. Instructions name
//! registers directly (`AddI { dst: 2, a: 0, b: 1 }`) instead of pushing and
//! popping an operand stack.
//!
//! Instructions are typed. The type checker has already decided whether a `+`
//! adds ints or floats, so the compiler emits `AddI` or `AddF` and the VM never
//! inspects operand types to choose what to do.

use std::{
    collections::HashMap,
    fmt,
    sync::{
        atomic::{
            AtomicPtr,
            Ordering::{Acquire, Release},
        },
        Arc, Mutex, OnceLock,
    },
};

use crate::ast::{Id, Span};

/// A register number, relative to the current call's window.
pub type Reg = u16;

/// An operation on two `f32`s. Each is done in single precision, as C
/// does it on `float`s.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum FOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    Lt,
    Le,
    Eq,
}

/// An operation on two `u64`s (`Not` on one, `a`).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum UOp {
    Add,
    Sub,
    Mul,
    Div,
    Rem,
    And,
    Or,
    Xor,
    Not,
    /// `a << b`; fails unless `b` is from 0 to 63.
    Shl,
    /// `a >> b`, filling the top with zeros; fails unless `b` is from 0
    /// to 63.
    Shr,
    Lt,
    Le,
    Eq,
}

#[derive(Debug, Clone, Copy, PartialEq)]
pub enum Op {
    // ---- Constants and moves ----------------------------------------------
    LoadVoid {
        dst: Reg,
    },
    LoadBool {
        dst: Reg,
        value: bool,
    },
    LoadInt {
        dst: Reg,
        value: i64,
    },
    /// Load a `u64`.
    LoadUInt {
        dst: Reg,
        value: u64,
    },
    LoadFloat {
        dst: Reg,
        value: f64,
    },
    /// Load an `f32`.
    LoadF32 {
        dst: Reg,
        value: f32,
    },
    /// Load the string literal numbered `index` (see [`Literals`]).
    LoadStr {
        dst: Reg,
        index: u32,
    },
    Move {
        dst: Reg,
        src: Reg,
    },

    // ---- Globals: built-ins, top-level functions, REPL variables -------------
    GetGlobal {
        dst: Reg,
        index: u32,
    },
    SetGlobal {
        index: u32,
        src: Reg,
    },

    // ---- Captured variables ----------------------------------------------------
    // A closure copies the variables it captures when it is made. A `var`
    // that a closure captures lives in a cell, and the closure copies the
    // cell, so the function that declares the `var` and every closure that
    // captures it share one variable. Immutable variables need no cell.
    /// Put the value in `src` into a new cell, stored in `dst`.
    NewCell {
        dst: Reg,
        src: Reg,
    },
    GetCell {
        dst: Reg,
        cell: Reg,
    },
    SetCell {
        cell: Reg,
        src: Reg,
    },
    /// Load the current closure's captured value number `index`.
    GetUpvalue {
        dst: Reg,
        index: u16,
    },
    /// Load the value in the cell the current closure captured as number
    /// `index`.
    GetUpvalueCell {
        dst: Reg,
        index: u16,
    },
    /// Store into the cell the current closure captured as number `index`.
    SetUpvalueCell {
        index: u16,
        src: Reg,
    },
    /// Make a closure from `protos[proto]`, capturing the values its
    /// [`Proto::captures`] lists.
    Closure {
        dst: Reg,
        proto: u32,
    },

    // ---- Structs and enums ---------------------------------------------------
    /// Make a struct or enum value described by `layouts[layout]`, holding
    /// the `count` values in the registers from `start` on.
    NewData {
        dst: Reg,
        layout: u32,
        start: Reg,
        count: u16,
    },
    /// Read the field (or variant value) at `index` of the value in `obj`.
    GetField {
        dst: Reg,
        obj: Reg,
        index: u16,
    },
    /// Read the leaf field whose first bit is `offset` of the packed struct
    /// in `obj` (see [`Packing`]).
    GetLeaf {
        dst: Reg,
        obj: Reg,
        offset: u8,
        leaf: Leaf,
    },
    /// Read the struct field whose first bit is `offset` of the packed
    /// struct in `obj`: a packed struct described by `layouts[layout]`.
    GetInner {
        dst: Reg,
        obj: Reg,
        offset: u8,
        layout: u32,
    },
    /// Make a list of the `count` values in the registers from `start` on.
    NewList {
        dst: Reg,
        start: Reg,
        count: u32,
    },
    /// Read the value at `index` (an int) of the list in `list`, or stop
    /// the program if there is none.
    Index {
        dst: Reg,
        list: Reg,
        index: Reg,
    },
    /// Whether the enum value in `obj` is the variant numbered `tag`.
    TestTag {
        dst: Reg,
        obj: Reg,
        tag: u32,
    },

    // ---- Arithmetic --------------------------------------------------------------
    AddI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    SubI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    MulI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    DivI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    RemI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    NegI {
        dst: Reg,
        src: Reg,
    },
    /// `a & b`, bit by bit.
    AndI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    /// `a | b`, bit by bit.
    OrI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    /// `a ^ b`, bit by bit.
    XorI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    /// `~src`: each bit flipped.
    BitNotI {
        dst: Reg,
        src: Reg,
    },
    /// `a << b`, losing the bits moved past the top. Fails unless `b` is
    /// from 0 to `bits - 1`, where `bits` is the width of the operands' type.
    ShlI {
        dst: Reg,
        a: Reg,
        b: Reg,
        bits: u8,
    },
    /// `a >> b`, filling the top with copies of the sign bit. Fails unless
    /// `b` is from 0 to `bits - 1`.
    ShrI {
        dst: Reg,
        a: Reg,
        b: Reg,
        bits: u8,
    },

    // ---- Sized integers ---------------------------------------------------------
    // A value of an integer type narrower than 64 bits is an int that is one
    // of the type's values. The int instructions above do its arithmetic,
    // and one of these two follows any that could leave the type's range.
    /// Stop the program with error `error` (one of `rt::ERR_ADD` and the
    /// like) unless the int in `reg` is a value of the type `bits` wide
    /// that is or isn't `signed`: the result of its `+`, say, overflowed.
    Fit {
        reg: Reg,
        bits: u8,
        signed: bool,
        error: u8,
    },
    /// Keep the lowest `bits` bits of the int in `reg`, as a value of the
    /// type that wide: what `<<` and `~` leave of what they made.
    Wrap {
        reg: Reg,
        bits: u8,
        signed: bool,
    },
    /// `op` on the `u64`s in `a` and `b`, which no int instruction can do:
    /// a `u64` is a value of its own kind.
    UInt {
        op: UOp,
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    AddF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    SubF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    MulF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    DivF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    RemF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    NegF {
        dst: Reg,
        src: Reg,
    },
    /// `op` on the `f32`s in `a` and `b`.
    F32 {
        op: FOp,
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    NegF32 {
        dst: Reg,
        src: Reg,
    },
    /// Concatenate two strings into a new one.
    AddS {
        dst: Reg,
        a: Reg,
        b: Reg,
    },

    // ---- Comparison (`>` and `>=` swap the operands of `<` and `<=`) --------
    LtI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    LeI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    LtF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    LeF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    EqI {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    EqF {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    EqB {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    EqS {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    /// Structural equality of two values of the same struct or enum type.
    EqD {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    /// Whether `a` comes before `b`, for two values of the same `Ord` type
    /// other than int (see `Heap::compare`).
    LtD {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    /// Whether `a` comes before `b` or is equal to it, as for `LtD`.
    LeD {
        dst: Reg,
        a: Reg,
        b: Reg,
    },
    Not {
        dst: Reg,
        src: Reg,
    },

    // ---- Control flow -------------------------------------------------------------
    Jump {
        target: u32,
    },
    JumpIfFalse {
        cond: Reg,
        target: u32,
    },
    JumpIfTrue {
        cond: Reg,
        target: u32,
    },
    /// Call the function in `callee` with the `argc` arguments in the
    /// registers right after it, and put the result in `dst`. The callee's
    /// register window starts at the first argument, so arguments become its
    /// parameters without being copied.
    Call {
        dst: Reg,
        callee: Reg,
        argc: u8,
    },
    /// Call the function in `callee` and return its result. The call reuses
    /// the current frame, so tail calls run in constant space however deep
    /// they recurse. The compiler emits it for every call whose result is
    /// returned directly.
    TailCall {
        callee: Reg,
        argc: u8,
    },
    Return {
        src: Reg,
    },
    /// The end of a `match` whose arms all failed. The type checker proves
    /// every `match` exhaustive, so reaching this is a bug in the compiler.
    NoMatch,
    /// The end of a cleanup block (see [`Proto::cleanups`]): the frame's
    /// deferred code has run, so a cancelled task leaves the frame and goes
    /// on stopping in its caller.
    Unwind,
}

/// String literals, numbered by the compiler. The VM allocates each one on
/// its heap once, when the code that uses it is loaded, and keeps it alive
/// for as long as the VM runs, so `LoadStr` never allocates.
///
/// A compiler numbers literals across everything it compiles (every REPL
/// input), and each compiled unit carries only the literals it introduced.
/// A REPL input that fails is rolled back with its compiler, so its numbers
/// can be given out again; loading a literal replaces whatever the VM had
/// under that number.
pub type Literals = Vec<(u32, Box<str>)>;

/// What the VM needs to know about a struct or one variant of an enum to
/// build and show its values. Each value points at its layout, which
/// lives as long as the program: see [`Layout::pin`].
#[derive(Debug)]
pub struct Layout {
    /// How values are shown: `Point`, or `Shape::Circle`.
    pub name: String,
    /// The variant's index in its enum; 0 for a struct.
    pub tag: u32,
    /// A struct's field names; `None` for a variant, whose values are positional.
    pub fields: Option<Vec<Id>>,
    /// Where each field is in a register, for a struct whose field types are
    /// all known when it is compiled and fit together (see [`Packing`]).
    /// Every value of such a struct is packed, so code that knows the
    /// struct reads its fields without looking at the value.
    pub packing: Option<Packing>,
    /// Only needed by inline values, which have room for an index but not
    /// a pointer. The index is local to this process, never serialized.
    pub inline_id: OnceLock<u32>,
}

/// The bits an inline value has for its fields: three words.
pub const INLINE_BITS: u16 = 192;

/// A field that a packed struct keeps in its register's bits.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Leaf {
    /// An int of a type `bits` wide, as a `Value::Int`.
    Int {
        bits: u8,
        signed: bool,
    },
    /// A `u64`.
    UInt,
    Float,
    /// An `f32`, as its 32 bits.
    F32,
    Bool,
}

impl Leaf {
    /// How many bits it takes.
    pub fn width(self) -> u16 {
        match self {
            Leaf::Int { bits, .. } => bits as u16,
            Leaf::UInt | Leaf::Float => 64,
            Leaf::F32 => 32,
            Leaf::Bool => 1,
        }
    }
}

/// What a field of a packed struct holds.
#[derive(Debug, Clone)]
pub enum FieldKind {
    Leaf(Leaf),
    /// A packed struct, whose bits are kept together, as they are in a
    /// value of its own.
    Struct(Arc<Layout>),
}

/// Where a field of a packed struct is: its first bit.
#[derive(Debug, Clone)]
pub struct PackedField {
    pub offset: u16,
    pub kind: FieldKind,
}

/// How a struct's fields share the bits of one register. Narrow ints and
/// bools take only the bits their types need, and a struct field takes its
/// own packing's bits, so a `Color` of four `u8`s takes 32 bits and a
/// struct of two of them still fits.
///
/// Each field starts at a multiple of its alignment (its width, or the
/// widest leaf of a struct field), so no leaf crosses a word. Fields are
/// placed widest alignment first; bits no field uses are always zero.
#[derive(Debug, Clone)]
pub struct Packing {
    /// In declaration order.
    pub fields: Vec<PackedField>,
    /// The bits from the first to the end of the last field.
    pub bits: u16,
    /// The widest leaf's width.
    pub align: u16,
}

impl Packing {
    /// The packing of a struct whose fields are `kinds`, or `None` if they
    /// don't fit in [`INLINE_BITS`] or one is a struct that isn't packed.
    pub fn new(kinds: Vec<FieldKind>) -> Option<Packing> {
        if kinds.is_empty() {
            return None;
        }
        let dims = kinds
            .iter()
            .map(|k| match k {
                FieldKind::Leaf(leaf) => Some((leaf.width(), leaf.width())),
                FieldKind::Struct(layout) => {
                    let p = layout.packing.as_ref()?;
                    Some((p.bits, p.align))
                }
            })
            .collect::<Option<Vec<(u16, u16)>>>()?;
        let mut order: Vec<usize> = (0..kinds.len()).collect();
        order.sort_by_key(|&i| std::cmp::Reverse(dims[i].1));
        let mut offsets = vec![0; kinds.len()];
        let mut end = 0u16;
        for i in order {
            let (size, align) = dims[i];
            let at = end.next_multiple_of(align);
            offsets[i] = at;
            end = at + size;
            if end > INLINE_BITS {
                return None;
            }
        }
        let align = dims.iter().map(|d| d.1).max().unwrap_or(1);
        let fields = kinds
            .into_iter()
            .zip(offsets)
            .map(|(kind, offset)| PackedField { offset, kind })
            .collect();
        Some(Packing {
            fields,
            bits: end,
            align,
        })
    }
}

// Layouts already live for the process lifetime. Each is registered once,
// under the registry's lock; reading one back takes two atomic loads, so
// workers that print or compare values never contend.
const CHUNK: usize = 1024;
type Chunk = [AtomicPtr<Layout>; CHUNK];
static INLINE_CHUNKS: [AtomicPtr<Chunk>; 4096] =
    [const { AtomicPtr::new(std::ptr::null_mut()) }; 4096];
static INLINE_COUNT: Mutex<u32> = Mutex::new(0);

impl Layout {
    pub fn inline_id(&'static self) -> u32 {
        *self.inline_id.get_or_init(|| {
            let mut count = INLINE_COUNT.lock().unwrap();
            let id = *count;
            let (chunk, slot) = (id as usize / CHUNK, id as usize % CHUNK);
            assert!(chunk < INLINE_CHUNKS.len(), "too many inline layouts");
            let mut ptr = INLINE_CHUNKS[chunk].load(Acquire);
            if ptr.is_null() {
                let fresh: Box<Chunk> =
                    Box::new([const { AtomicPtr::new(std::ptr::null_mut()) }; CHUNK]);
                ptr = Box::into_raw(fresh);
                INLINE_CHUNKS[chunk].store(ptr, Release);
            }
            // SAFETY: chunks are never freed.
            let slots: &Chunk = unsafe { &*ptr };
            slots[slot].store(self as *const Layout as *mut Layout, Release);
            *count += 1;
            id
        })
    }

    pub(crate) fn from_inline_id(id: u32) -> &'static Layout {
        let (chunk, slot) = (id as usize / CHUNK, id as usize % CHUNK);
        let ptr = INLINE_CHUNKS[chunk].load(Acquire);
        // SAFETY: an id is only handed out after its slot is stored, and
        // values carrying it are published to other threads after that.
        unsafe { &*(*ptr)[slot].load(Acquire) }
    }

    /// The layout `layout`, kept for as long as the program runs, for the
    /// values made with it to point at. Values don't count references to
    /// their layout: every allocation on every thread would change the one
    /// count. A program has a layout for each struct and variant, so what
    /// this keeps is small; pinning one again keeps nothing more.
    pub fn pin(layout: &Arc<Layout>) -> &'static Layout {
        // SAFETY: the reference this leaks is never given back, so the
        // layout is never freed.
        unsafe { &*Arc::into_raw(Arc::clone(layout)) }
    }
}

/// Where a closure gets one of its captured values when it is created.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum Capture {
    /// A register of the function creating the closure: a variable's value,
    /// or its cell if it is a captured `var`.
    Local(Reg),
    /// One of the creating function's own captured values.
    Upvalue(u16),
    /// The closure itself, which `let f = fn() { ... f() ... };` captures.
    Itself,
}

/// A compiled function: a top-level function, a closure, or a REPL input.
#[derive(Debug)]
pub struct Proto {
    /// `None` for closures and REPL inputs.
    pub name: Option<Id>,
    /// The parameters and return type as written, e.g. `(x: int) -> int`.
    pub signature: String,
    pub arity: u8,
    /// How many registers a call needs.
    pub num_regs: u16,
    pub code: Vec<Op>,
    /// The source span each instruction came from, for error messages.
    pub spans: Vec<Span>,
    /// Closures defined inside this function.
    pub protos: Vec<Arc<Proto>>,
    /// The struct and variant layouts `NewData` instructions refer to.
    pub layouts: Vec<&'static Layout>,
    /// The values a closure made from this proto captures, in upvalue order.
    pub captures: Vec<Capture>,
    /// For `Call` instructions whose callee is a name, that name (by
    /// instruction index), to describe the call in error traces.
    pub call_names: HashMap<usize, Id>,
    /// Where a cancelled task goes to run the deferred code that is pending
    /// at an instruction: `(start, end, cleanup)` says the instructions
    /// from `start` up to `end` go to `cleanup`, which runs it and ends in
    /// [`Op::Unwind`]. Sorted, and not overlapping; an instruction in none
    /// has no deferred code pending.
    pub cleanups: Vec<(u32, u32, u32)>,
    /// The instructions of deferred code run on the way out of a block, as
    /// sorted, separate `(start, end)` ranges. A task asked to stop while
    /// running them stops once they are done, so deferred code always runs
    /// to its end.
    pub deferred: Vec<(u32, u32)>,
    /// In a program compiled ahead of time, the address of the function's
    /// native code (see `aot`); 0 in the VM.
    pub native: usize,
}

impl Proto {
    /// Where a task cancelled at instruction `at` runs its pending deferred
    /// code, if it has any.
    pub fn cleanup_at(&self, at: usize) -> Option<usize> {
        let at = at as u32;
        let i = self.cleanups.partition_point(|&(_, end, _)| end <= at);
        match self.cleanups.get(i) {
            Some(&(start, _, cleanup)) if start <= at => Some(cleanup as usize),
            _ => None,
        }
    }

    /// Whether instruction `at` is in deferred code run on the way out of
    /// a block.
    pub fn in_deferred(&self, at: usize) -> bool {
        let at = at as u32;
        let i = self.deferred.partition_point(|&(_, end)| end <= at);
        self.deferred.get(i).is_some_and(|&(start, _)| start <= at)
    }
}

impl fmt::Display for Proto {
    /// A listing of the bytecode, for debugging and tests.
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let name = self.name.as_deref().unwrap_or("<anonymous>");
        writeln!(
            f,
            "fn {name}{} ({} registers)",
            self.signature, self.num_regs
        )?;
        for (i, c) in self.captures.iter().enumerate() {
            writeln!(f, "  capture {i}: {c:?}")?;
        }
        for (i, op) in self.code.iter().enumerate() {
            writeln!(f, "  {i:4}  {op:?}")?;
        }
        for p in &self.protos {
            write!(f, "{p}")?;
        }
        Ok(())
    }
}
