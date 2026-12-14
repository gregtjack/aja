use std::fmt;

use super::{bytecode::Layout, heap::Gc, native::NativeFn, scheduler::Intrinsic};

#[derive(Clone, Copy, Debug)]
#[repr(u8)]
enum Scalar {
    Empty,
    Int,
    UInt,
    Float,
    Bool,
}

/// Seven bytes between the register tag and the three payload words. Storing
/// the layout index as bytes keeps this header byte-aligned on every target.
#[derive(Clone, Copy, Debug)]
pub struct Shape {
    kinds: [Scalar; 3],
    layout: [u8; 4],
}

impl Shape {
    pub(crate) fn layout(self) -> &'static Layout {
        Layout::from_inline_id(u32::from_ne_bytes(self.layout))
    }

    fn field(self, words: &[u64; 3], index: usize) -> Value {
        let bits = words[index];
        match self.kinds[index] {
            Scalar::Int => Value::Int(bits as i64),
            Scalar::UInt => Value::UInt(bits),
            Scalar::Float => Value::Float(f64::from_bits(bits)),
            Scalar::Bool => Value::Bool(bits != 0),
            Scalar::Empty => unreachable!("missing inline field"),
        }
    }

    pub(crate) fn fields(
        self,
        words: &[u64; 3],
    ) -> impl DoubleEndedIterator<Item = Value> + ExactSizeIterator + '_ {
        let len = self
            .kinds
            .iter()
            .position(|k| matches!(k, Scalar::Empty))
            .unwrap_or(3);
        (0..len).map(move |i| self.field(words, i))
    }
}

/// A value in a register, global, or cell.
///
/// Values carry a tag so that the VM stays memory-safe and so `print` can
/// format them, but the VM never uses the tag to decide what an instruction
/// does: the instruction's type says that.
///
/// The layout is fixed (`repr(u8)`: a tag byte, then the variant's fields as
/// a C struct), because code compiled ahead of time reads and writes
/// registers directly (see `aot::layout`).
#[derive(Clone)]
#[repr(u8)]
pub enum Value {
    Void,
    Int(i64),
    Float(f64),
    Bool(bool),
    /// A string on the heap.
    Str(Gc),
    /// A closure on the heap.
    Fn(Gc),
    /// A struct or enum value on the heap.
    Data(Gc),
    /// A list on the heap.
    List(Gc),
    /// A `std::collections::Map` on the heap.
    Map(Gc),
    /// A `std::collections::Set` on the heap.
    Set(Gc),
    /// A `std::collections::SortedMap` on the heap.
    SortedMap(Gc),
    /// A `std::collections::SortedSet` on the heap.
    SortedSet(Gc),
    /// A function implemented by the VM: a built-in, or one declared
    /// `native` in the prelude or standard library. Its name, and its
    /// implementation.
    Native(&'static str, NativeFn),
    /// A function the VM's runtime implements itself, because it starts,
    /// waits for, or finishes tasks.
    Runtime(Intrinsic),
    /// A `std::task::Scope` on the heap.
    Scope(Gc),
    /// A `std::task::Task` on the heap.
    Task(Gc),
    /// A `std::channel::Sender` or `Receiver`: the same channel on the
    /// heap, used from either end.
    Channel(Gc),
    /// A local variable captured by a closure, as a cell on the heap. Cells
    /// only appear in the registers of the function that declared the
    /// variable; programs never see them as values.
    Cell(Gc),
    /// A `u64`. The other integer types' values are `Int`s, which hold
    /// all of them; only a `u64` can be too large for one. It is last so
    /// that the tags compiled code knows (see `layout`) stay as they were.
    UInt(u64),
    /// A C bridge generated for an `extern` declaration.
    Foreign(
        crate::foreign::Bridge,
        Option<&'static crate::foreign::Plan>,
    ),
    /// A named struct with only scalar fields. No traced references.
    Inline(Shape, [u64; 3]),
}

impl Value {
    /// Decide from the actual fields, including for generic constructors.
    /// Enums and tuples have positional layouts and keep their existing ABI.
    pub fn inline(layout: &'static Layout, fields: &[Value]) -> Option<Self> {
        if layout.fields.is_none() || !(1..=3).contains(&fields.len()) {
            return None;
        }
        let mut kinds = [Scalar::Empty; 3];
        let mut words = [0; 3];
        for (i, field) in fields.iter().enumerate() {
            (kinds[i], words[i]) = match field {
                Value::Int(x) => (Scalar::Int, *x as u64),
                Value::UInt(x) => (Scalar::UInt, *x),
                Value::Float(x) => (Scalar::Float, x.to_bits()),
                Value::Bool(x) => (Scalar::Bool, u64::from(*x)),
                _ => return None,
            };
        }
        let shape = Shape {
            kinds,
            layout: layout.inline_id().to_ne_bytes(),
        };
        Some(Value::Inline(shape, words))
    }

    pub fn field(&self, heap: &crate::heap::Table, index: usize) -> Value {
        match self {
            Value::Inline(shape, words) => shape.field(words, index),
            Value::Data(gc) => heap.data(*gc).1[index].clone(),
            _ => panic!("internal error: field access on {self:?}"),
        }
    }

    /// The heap object this value refers to, if any.
    pub fn handle(&self) -> Option<Gc> {
        match self {
            Value::Str(gc)
            | Value::Fn(gc)
            | Value::Cell(gc)
            | Value::Data(gc)
            | Value::List(gc)
            | Value::Map(gc)
            | Value::Set(gc)
            | Value::SortedMap(gc)
            | Value::SortedSet(gc)
            | Value::Scope(gc)
            | Value::Task(gc)
            | Value::Channel(gc) => Some(*gc),
            _ => None,
        }
    }
}

impl fmt::Debug for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Void => write!(f, "Void"),
            Value::Int(i) => write!(f, "Int({i})"),
            Value::UInt(i) => write!(f, "UInt({i})"),
            Value::Float(n) => write!(f, "Float({n:?})"),
            Value::Bool(b) => write!(f, "Bool({b})"),
            Value::Str(gc) => write!(f, "Str({gc})"),
            Value::Fn(gc) => write!(f, "Fn({gc})"),
            Value::Data(gc) => write!(f, "Data({gc})"),
            Value::Inline(shape, words) => {
                f.debug_tuple("Inline").field(shape).field(words).finish()
            }
            Value::List(gc) => write!(f, "List({gc})"),
            Value::Map(gc) => write!(f, "Map({gc})"),
            Value::Set(gc) => write!(f, "Set({gc})"),
            Value::SortedMap(gc) => write!(f, "SortedMap({gc})"),
            Value::SortedSet(gc) => write!(f, "SortedSet({gc})"),
            Value::Native(name, _) => write!(f, "Native({name})"),
            Value::Foreign(..) => write!(f, "Foreign"),
            Value::Runtime(i) => write!(f, "Runtime({})", i.name()),
            Value::Scope(gc) => write!(f, "Scope({gc})"),
            Value::Task(gc) => write!(f, "Task({gc})"),
            Value::Channel(gc) => write!(f, "Channel({gc})"),
            Value::Cell(gc) => write!(f, "Cell({gc})"),
        }
    }
}
