use std::fmt;

use super::{
    bytecode::{FieldKind, Layout, Leaf, Packing},
    heap::Gc,
    native::NativeFn,
    scheduler::Intrinsic,
};

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
#[repr(u8)]
enum Scalar {
    Empty,
    Int,
    UInt,
    Float,
    F32,
    Bool,
    /// In the first kind only: the value is packed as its layout's
    /// [`Packing`] says, and the other kinds are empty.
    Packed,
}

/// Seven bytes between the register tag and the three payload words. Storing
/// the layout index as bytes keeps this header byte-aligned on every target.
#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub struct Shape {
    kinds: [Scalar; 3],
    layout: [u8; 4],
}

impl Shape {
    fn packed(layout: &'static Layout) -> Shape {
        Shape {
            kinds: [Scalar::Packed, Scalar::Empty, Scalar::Empty],
            layout: layout.inline_id().to_ne_bytes(),
        }
    }

    pub(crate) fn layout(self) -> &'static Layout {
        Layout::from_inline_id(u32::from_ne_bytes(self.layout))
    }

    /// For a packed struct, how many of its three words its bits take: the
    /// rest are zero. `None` for any other shape.
    pub(crate) fn packed_words(self) -> Option<usize> {
        self.packing()
            .map(|p| (p.bits as usize).div_ceil(64).clamp(1, 3))
    }

    pub(crate) fn packing(self) -> Option<&'static Packing> {
        match self.kinds[0] {
            Scalar::Packed => self.layout().packing.as_ref(),
            _ => None,
        }
    }

    fn field(self, words: &[u64; 3], index: usize) -> Value {
        if let Some(packing) = self.packing() {
            let field = &packing.fields[index];
            return match &field.kind {
                FieldKind::Leaf(leaf) => read_leaf(words, field.offset, *leaf),
                FieldKind::Struct(layout) => {
                    let layout: &'static Layout = layout;
                    let bits = layout.packing.as_ref().unwrap().bits;
                    Value::Inline(Shape::packed(layout), extract(words, field.offset, bits))
                }
            };
        }
        let bits = words[index];
        match self.kinds[index] {
            Scalar::Int => Value::Int(bits as i64),
            Scalar::UInt => Value::UInt(bits),
            Scalar::Float => Value::Float(f64::from_bits(bits)),
            Scalar::F32 => Value::F32(f32::from_bits(bits as u32)),
            Scalar::Bool => Value::Bool(bits != 0),
            Scalar::Empty | Scalar::Packed => unreachable!("missing inline field"),
        }
    }

    pub(crate) fn fields(
        self,
        words: &[u64; 3],
    ) -> impl DoubleEndedIterator<Item = Value> + ExactSizeIterator + '_ {
        let len = match self.packing() {
            Some(packing) => packing.fields.len(),
            None => self
                .kinds
                .iter()
                .position(|k| matches!(k, Scalar::Empty))
                .unwrap_or(3),
        };
        (0..len).map(move |i| self.field(words, i))
    }
}

/// The first eight bytes of every value of the packed struct whose inline
/// id is `id`: its tag and [`Shape`]. Compiled code writes them as one word.
pub fn packed_header(id: u32) -> u64 {
    let shape = Shape {
        kinds: [Scalar::Packed, Scalar::Empty, Scalar::Empty],
        layout: id.to_ne_bytes(),
    };
    let value = std::mem::ManuallyDrop::new(Value::Inline(shape, [0; 3]));
    // SAFETY: a `Value` is 32 bytes, and an `Inline`'s first eight are its
    // tag and shape, with no padding.
    unsafe { std::ptr::read_unaligned((&*value as *const Value).cast::<u64>()) }
}

/// The leaf whose first bit is `offset` in `words`.
pub fn read_leaf(words: &[u64; 3], offset: u16, leaf: Leaf) -> Value {
    let raw = words[offset as usize / 64] >> (offset % 64);
    match leaf {
        Leaf::Int { bits: 64, .. } => Value::Int(raw as i64),
        Leaf::Int { bits, signed: true } => {
            let unused = 64 - bits as u32;
            Value::Int(((raw << unused) as i64) >> unused)
        }
        Leaf::Int {
            bits,
            signed: false,
        } => Value::Int((raw & ((1 << bits) - 1)) as i64),
        Leaf::UInt => Value::UInt(raw),
        Leaf::Float => Value::Float(f64::from_bits(raw)),
        Leaf::F32 => Value::F32(f32::from_bits(raw as u32)),
        Leaf::Bool => Value::Bool(raw & 1 != 0),
    }
}

/// The bits a leaf holding `value` has, from its lowest.
fn leaf_bits(value: &Value, leaf: Leaf) -> u64 {
    let bits = match value {
        Value::Int(x) => *x as u64,
        Value::UInt(x) => *x,
        Value::Float(x) => x.to_bits(),
        Value::F32(x) => u64::from(x.to_bits()),
        Value::Bool(x) => u64::from(*x),
        _ => panic!("internal error: {value:?} in a packed {leaf:?} field"),
    };
    match leaf.width() {
        64 => bits,
        width => bits & ((1 << width) - 1),
    }
}

/// The `bits` bits of `words` from bit `offset`, moved to bit 0.
pub fn extract(words: &[u64; 3], offset: u16, bits: u16) -> [u64; 3] {
    let (skip, shift) = (offset as usize / 64, offset as u32 % 64);
    let word = |i: usize| words.get(i).copied().unwrap_or(0);
    let mut out = [0; 3];
    for (i, w) in out.iter_mut().enumerate() {
        let lo = word(i + skip) >> shift;
        let hi = match shift {
            0 => 0,
            _ => word(i + skip + 1) << (64 - shift),
        };
        let keep = (bits as i32 - 64 * i as i32).clamp(0, 64);
        *w = match keep {
            64 => lo | hi,
            keep => (lo | hi) & ((1 << keep) - 1),
        };
    }
    out
}

/// Set the bits of `words` from bit `offset` on to those of `inner`,
/// whose bits beyond the field are zero, as are those of `words`.
fn insert(words: &mut [u64; 3], offset: u16, inner: &[u64; 3]) {
    let (skip, shift) = (offset as usize / 64, offset as u32 % 64);
    for (i, &w) in inner.iter().enumerate() {
        if let Some(word) = words.get_mut(i + skip) {
            *word |= w << shift;
        }
        if shift != 0 {
            if let Some(word) = words.get_mut(i + skip + 1) {
                *word |= w >> (64 - shift);
            }
        }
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
    /// A `Buffer` on the heap, which changes in place.
    Buffer(Gc),
    /// An `Array` on the heap: a frozen buffer.
    Array(Gc),
    /// An `f32`. A `float` is a `Float`.
    F32(f32),
}

impl Value {
    /// Decide from the actual fields, including for generic constructors.
    /// Enums and tuples have positional layouts and keep their existing ABI.
    pub fn inline(layout: &'static Layout, fields: &[Value]) -> Option<Self> {
        if let Some(packing) = &layout.packing {
            return Some(Value::packed(layout, packing, fields));
        }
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
                Value::F32(x) => (Scalar::F32, u64::from(x.to_bits())),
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

    /// A value of `layout`, whose packing is `packing`, with `fields`.
    fn packed(layout: &'static Layout, packing: &Packing, fields: &[Value]) -> Self {
        debug_assert_eq!(fields.len(), packing.fields.len());
        let mut words = [0; 3];
        for (field, value) in packing.fields.iter().zip(fields) {
            match (&field.kind, value) {
                (FieldKind::Leaf(leaf), value) => {
                    let (word, shift) = (field.offset as usize / 64, field.offset % 64);
                    words[word] |= leaf_bits(value, *leaf) << shift;
                }
                (FieldKind::Struct(_), Value::Inline(_, inner)) => {
                    insert(&mut words, field.offset, inner)
                }
                (FieldKind::Struct(_), value) => {
                    panic!("internal error: {value:?} in a packed struct field")
                }
            }
        }
        Value::Inline(Shape::packed(layout), words)
    }

    /// The packed struct of `layout` whose bits start at bit `offset` of
    /// the packed struct whose bits are `words`.
    pub fn inner(layout: &'static Layout, words: &[u64; 3], offset: u16) -> Value {
        let bits = layout.packing.as_ref().expect("a packed struct").bits;
        Value::Inline(Shape::packed(layout), extract(words, offset, bits))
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
            | Value::Buffer(gc)
            | Value::Array(gc)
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
            Value::F32(n) => write!(f, "F32({n:?})"),
            Value::Bool(b) => write!(f, "Bool({b})"),
            Value::Str(gc) => write!(f, "Str({gc})"),
            Value::Fn(gc) => write!(f, "Fn({gc})"),
            Value::Data(gc) => write!(f, "Data({gc})"),
            Value::Inline(shape, words) => {
                f.debug_tuple("Inline").field(shape).field(words).finish()
            }
            Value::List(gc) => write!(f, "List({gc})"),
            Value::Buffer(gc) => write!(f, "Buffer({gc})"),
            Value::Array(gc) => write!(f, "Array({gc})"),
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

#[cfg(test)]
mod tests {
    use super::*;
    use crate::bytecode::PackedField;
    use std::sync::Arc;

    fn layout(name: &str, kinds: Vec<FieldKind>) -> Arc<Layout> {
        let fields = (0..kinds.len()).map(|i| format!("f{i}").into()).collect();
        Arc::new(Layout {
            name: name.into(),
            tag: 0,
            fields: Some(fields),
            packing: Packing::new(kinds),
            inline_id: Default::default(),
        })
    }

    fn offsets(layout: &Layout) -> Vec<u16> {
        let p = layout.packing.as_ref().unwrap();
        p.fields.iter().map(|f: &PackedField| f.offset).collect()
    }

    #[test]
    fn fields_are_packed_widest_first_and_aligned() {
        let u8_ = FieldKind::Leaf(Leaf::Int {
            bits: 8,
            signed: false,
        });
        let color = layout(
            "Color",
            vec![u8_.clone(), u8_.clone(), u8_.clone(), u8_.clone()],
        );
        assert_eq!(offsets(&color), [0, 8, 16, 24]);
        assert_eq!(color.packing.as_ref().unwrap().bits, 32);
        let mixed = layout(
            "Mixed",
            vec![
                FieldKind::Leaf(Leaf::Bool),
                FieldKind::Struct(color.clone()),
                FieldKind::Leaf(Leaf::Float),
            ],
        );
        assert_eq!(offsets(&mixed), [96, 64, 0]);
        // Four 64-bit fields, or three and a bool, don't fit.
        let float = FieldKind::Leaf(Leaf::Float);
        assert!(Packing::new(vec![float.clone(); 4]).is_none());
        let mut kinds = vec![float; 3];
        kinds.push(FieldKind::Leaf(Leaf::Bool));
        assert!(Packing::new(kinds).is_none());
    }

    #[test]
    fn struct_fields_can_cross_words() {
        let u32_ = FieldKind::Leaf(Leaf::Int {
            bits: 32,
            signed: false,
        });
        let i16_ = FieldKind::Leaf(Leaf::Int {
            bits: 16,
            signed: true,
        });
        // 80 bits aligned to 32: after a u32 it spans bits 32 to 112.
        let inner = Layout::pin(&layout("Inner", vec![u32_.clone(), u32_.clone(), i16_]));
        let outer = Layout::pin(&layout(
            "Outer",
            vec![
                u32_,
                FieldKind::Struct(Arc::new(Layout {
                    name: "Inner".into(),
                    tag: 0,
                    fields: inner.fields.clone(),
                    packing: inner.packing.clone(),
                    inline_id: Default::default(),
                })),
            ],
        ));
        assert_eq!(offsets(outer), [0, 32]);
        let value = Value::inline(
            inner,
            &[Value::Int(u32::MAX as i64), Value::Int(7), Value::Int(-2)],
        )
        .unwrap();
        let packed = Value::inline(outer, &[Value::Int(1), value]).unwrap();
        let Value::Inline(shape, words) = &packed else {
            panic!()
        };
        let fields: Vec<Value> = shape.fields(words).collect();
        assert!(matches!(fields[0], Value::Int(1)));
        let Value::Inline(shape, words) = &fields[1] else {
            panic!()
        };
        let inner: Vec<String> = shape.fields(words).map(|v| format!("{v:?}")).collect();
        assert_eq!(inner, ["Int(4294967295)", "Int(7)", "Int(-2)"]);
        assert_eq!(words[1] >> 16, 0, "bits past the struct are zero");
    }
}
