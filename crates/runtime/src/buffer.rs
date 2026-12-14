//! The elements of a `Buffer` or an `Array`: one contiguous vector.
//!
//! A buffer's type says what its elements are, but natives see only values,
//! so the storage is picked from the first element: ints (of any type but
//! `u64`) and floats are kept unboxed, eight bytes each, `f32`s four bytes
//! each, and anything else
//! as values. A packed struct is a value with no heap object, so a buffer
//! of `Color`s or `Vector3`s is contiguous too. Every element of a buffer
//! has its type, so they are all of the kind the first was.

use std::mem::size_of;

use crate::value::Value;

#[derive(Clone)]
pub enum Elements {
    /// No element yet, with room reserved for this many.
    Empty(usize),
    Ints(Vec<i64>),
    Floats(Vec<f64>),
    F32s(Vec<f32>),
    Values(Vec<Value>),
}

impl Elements {
    pub fn with_capacity(n: usize) -> Elements {
        Elements::Empty(n)
    }

    pub fn len(&self) -> usize {
        match self {
            Elements::Empty(_) => 0,
            Elements::Ints(v) => v.len(),
            Elements::Floats(v) => v.len(),
            Elements::F32s(v) => v.len(),
            Elements::Values(v) => v.len(),
        }
    }

    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// The bytes it has reserved, for deciding when to collect.
    pub fn bytes(&self) -> usize {
        match self {
            Elements::Empty(_) => 0,
            Elements::Ints(v) => v.capacity() * size_of::<i64>(),
            Elements::Floats(v) => v.capacity() * size_of::<f64>(),
            Elements::F32s(v) => v.capacity() * size_of::<f32>(),
            Elements::Values(v) => v.capacity() * size_of::<Value>(),
        }
    }

    /// The element at `i`, which is in range.
    pub fn get(&self, i: usize) -> Value {
        match self {
            Elements::Empty(_) => unreachable!("an empty buffer has no element {i}"),
            Elements::Ints(v) => Value::Int(v[i]),
            Elements::Floats(v) => Value::Float(v[i]),
            Elements::F32s(v) => Value::F32(v[i]),
            Elements::Values(v) => v[i].clone(),
        }
    }

    /// Storage for elements like `value`, with room for `n` if there is
    /// that much memory: the room asked for is only a hint.
    fn start(value: &Value, n: usize) -> Elements {
        fn room<T>(n: usize) -> Vec<T> {
            let mut v = Vec::new();
            let _ = v.try_reserve_exact(n);
            v
        }
        match value {
            Value::Int(_) => Elements::Ints(room(n)),
            Value::Float(_) => Elements::Floats(room(n)),
            Value::F32(_) => Elements::F32s(room(n)),
            _ => Elements::Values(room(n)),
        }
    }

    /// The same elements kept as values, for an element of another kind,
    /// which the checker doesn't allow but is still handled.
    fn as_values(&mut self) -> &mut Vec<Value> {
        if !matches!(self, Elements::Values(_)) {
            let values = (0..self.len()).map(|i| self.get(i)).collect();
            *self = Elements::Values(values);
        }
        match self {
            Elements::Values(v) => v,
            _ => unreachable!(),
        }
    }

    pub fn push(&mut self, value: Value) {
        if let Elements::Empty(n) = *self {
            *self = Elements::start(&value, n.max(4));
        }
        match (&mut *self, value) {
            (Elements::Ints(v), Value::Int(x)) => v.push(x),
            (Elements::Floats(v), Value::Float(x)) => v.push(x),
            (Elements::F32s(v), Value::F32(x)) => v.push(x),
            (Elements::Values(v), value) => v.push(value),
            (_, value) => self.as_values().push(value),
        }
    }

    /// Replace the element at `i`, which is in range.
    pub fn set(&mut self, i: usize, value: Value) {
        match (&mut *self, value) {
            (Elements::Ints(v), Value::Int(x)) => v[i] = x,
            (Elements::Floats(v), Value::Float(x)) => v[i] = x,
            (Elements::F32s(v), Value::F32(x)) => v[i] = x,
            (Elements::Values(v), value) => v[i] = value,
            (_, value) => self.as_values()[i] = value,
        }
    }

    pub fn pop(&mut self) -> Option<Value> {
        let last = self.len().checked_sub(1)?;
        let value = self.get(last);
        self.truncate(last);
        Some(value)
    }

    pub fn truncate(&mut self, len: usize) {
        match self {
            Elements::Empty(_) => {}
            Elements::Ints(v) => v.truncate(len),
            Elements::Floats(v) => v.truncate(len),
            Elements::F32s(v) => v.truncate(len),
            Elements::Values(v) => v.truncate(len),
        }
    }

    /// `count` copies of `value`, or `None` if there isn't the memory.
    pub fn filled(value: &Value, count: usize) -> Option<Elements> {
        fn copies<T: Clone>(x: T, count: usize) -> Option<Vec<T>> {
            let mut v = Vec::new();
            v.try_reserve_exact(count).ok()?;
            v.resize(count, x);
            Some(v)
        }
        if count == 0 {
            return Some(Elements::Empty(0));
        }
        Some(match value {
            Value::Int(x) => Elements::Ints(copies(*x, count)?),
            Value::Float(x) => Elements::Floats(copies(*x, count)?),
            Value::F32(x) => Elements::F32s(copies(*x, count)?),
            v => Elements::Values(copies(v.clone(), count)?),
        })
    }

    /// The elements in order.
    pub fn iter(&self) -> impl DoubleEndedIterator<Item = Value> + ExactSizeIterator + '_ {
        (0..self.len()).map(|i| self.get(i))
    }

    /// The values that may refer to heap objects.
    pub fn values(&self) -> &[Value] {
        match self {
            Elements::Values(v) => v,
            _ => &[],
        }
    }

    /// Give back what was reserved beyond the elements, for an array that
    /// won't grow.
    pub fn shrink(&mut self) {
        match self {
            Elements::Empty(n) => *n = 0,
            Elements::Ints(v) => v.shrink_to_fit(),
            Elements::Floats(v) => v.shrink_to_fit(),
            Elements::F32s(v) => v.shrink_to_fit(),
            Elements::Values(v) => v.shrink_to_fit(),
        }
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn storage_follows_the_first_element() {
        let mut ints = Elements::with_capacity(2);
        for i in 0..10 {
            ints.push(Value::Int(i));
        }
        assert!(matches!(ints, Elements::Ints(_)));
        ints.set(3, Value::Int(-1));
        assert_eq!(ints.pop().map(|v| format!("{v:?}")), Some("Int(9)".into()));
        assert_eq!(ints.len(), 9);
        assert!(matches!(ints.get(3), Value::Int(-1)));

        let mut floats = Elements::filled(&Value::Float(0.5), 3).unwrap();
        assert!(matches!(floats, Elements::Floats(_)));
        // Another kind keeps working, as values.
        floats.push(Value::Bool(true));
        assert!(matches!(floats, Elements::Values(_)));
        assert!(matches!(floats.get(0), Value::Float(x) if x == 0.5));
        assert!(matches!(floats.get(3), Value::Bool(true)));

        let mut singles = Elements::with_capacity(0);
        singles.push(Value::F32(0.1));
        singles.set(0, Value::F32(-2.5));
        assert!(matches!(&singles, Elements::F32s(v) if v == &[-2.5]));
        assert_eq!(singles.bytes() % 4, 0);
    }

    #[test]
    fn room_beyond_memory_is_refused_not_fatal() {
        assert!(Elements::filled(&Value::Int(0), usize::MAX / 2).is_none());
        let mut huge = Elements::with_capacity(usize::MAX / 2);
        huge.push(Value::Float(1.0));
        assert_eq!(huge.len(), 1);
    }
}
