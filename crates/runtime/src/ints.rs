//! What the integer types have in common, natively: the conversions
//! between them, arithmetic that wraps around, and for the sized types the
//! methods `int` has (`pow`, `to_float`, `to_str`). The prelude declares
//! them once for each type (see `prelude::integers` in the frontend).
//!
//! A value of any integer type but `u64` is a [`Value::Int`] holding the
//! number itself, so a narrow type's values are told apart from an int's
//! only by the type checker. A `u64` is a [`Value::UInt`], since half of
//! its values don't fit in an `Int`.

use std::{collections::HashMap, sync::OnceLock};

use crate::{
    heap::Heap,
    native::{str_value, NativeFn},
    value::Value,
};

/// The integer types: what each is called, how many bits it has, and
/// whether it is signed.
const KINDS: [(&str, u32, bool); 8] = [
    ("i8", 8, true),
    ("i16", 16, true),
    ("i32", 32, true),
    ("int", 64, true),
    ("u8", 8, false),
    ("u16", 16, false),
    ("u32", 32, false),
    ("u64", 64, false),
];

/// The least value of type number `k`.
fn min(k: usize) -> i128 {
    let (_, bits, signed) = KINDS[k];
    if signed {
        -(1i128 << (bits - 1))
    } else {
        0
    }
}

/// The greatest value of type number `k`.
fn max(k: usize) -> i128 {
    let (_, bits, signed) = KINDS[k];
    if signed {
        (1i128 << (bits - 1)) - 1
    } else {
        (1i128 << bits) - 1
    }
}

/// The value of type number `k` with the lowest bits of `n`.
fn wrap(k: usize, n: i128) -> i128 {
    let (_, bits, signed) = KINDS[k];
    let low = n & ((1i128 << bits) - 1);
    if signed && low >> (bits - 1) == 1 {
        low - (1i128 << bits)
    } else {
        low
    }
}

/// `n`, which type number `k` has, as a value.
fn value(k: usize, n: i128) -> Value {
    match KINDS[k] {
        (_, 64, false) => Value::UInt(n as u64),
        _ => Value::Int(n as i64),
    }
}

/// The number an integer value holds, whatever its type.
pub fn number(v: &Value) -> Option<i128> {
    match v {
        Value::Int(n) => Some(*n as i128),
        Value::UInt(n) => Some(*n as i128),
        _ => None,
    }
}

fn one(args: &[Value]) -> Result<i128, String> {
    match args {
        [v] => number(v),
        _ => None,
    }
    .ok_or_else(|| bad_args(args))
}

fn two(args: &[Value]) -> Result<(i128, i128), String> {
    match args {
        [a, b] => number(a).zip(number(b)),
        _ => None,
    }
    .ok_or_else(|| bad_args(args))
}

fn bad_args(args: &[Value]) -> String {
    format!("an integer method was called with unexpected arguments ({args:?})")
}

/// `to_u8` and the like: the same number as type `T`, which must have it.
fn to<const T: usize>(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    let n = one(args)?;
    if n < min(T) || n > max(T) {
        let name = KINDS[T].0;
        return Err(format!(
            "{n} can't be converted to {name}, whose values are from {} to {}",
            min(T),
            max(T)
        ));
    }
    Ok(value(T, n))
}

/// `wrap_to_u8` and the like: the lowest bits, as type `T`.
fn wrap_to<const T: usize>(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    Ok(value(T, wrap(T, one(args)?)))
}

fn wrapping_add<const K: usize>(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    let (a, b) = two(args)?;
    Ok(value(K, wrap(K, a + b)))
}

fn wrapping_sub<const K: usize>(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    let (a, b) = two(args)?;
    Ok(value(K, wrap(K, a - b)))
}

fn wrapping_mul<const K: usize>(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    let (a, b) = two(args)?;
    // The product of two 64-bit numbers fits in 128 bits.
    Ok(value(K, wrap(K, a.wrapping_mul(b))))
}

/// `pow`: the base, of type `K`, to a power that is an int.
fn pow<const K: usize>(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    let (base, exp) = two(args)?;
    if exp < 0 {
        return Err(format!(
            "'pow' needs an exponent of 0 or more, but it was {exp}"
        ));
    }
    let overflow = || "integer overflow in 'pow'".to_string();
    let n = match u32::try_from(exp) {
        Ok(exp) => base.checked_pow(exp).ok_or_else(overflow)?,
        // Only these bases have powers this high that fit.
        Err(_) => match base {
            0 | 1 => base,
            -1 => 1 - 2 * (exp % 2),
            _ => return Err(overflow()),
        },
    };
    if n < min(K) || n > max(K) {
        return Err(overflow());
    }
    Ok(value(K, n))
}

fn to_float(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    Ok(Value::Float(one(args)? as f64))
}

fn to_f32(_: &mut Heap, args: &[Value]) -> Result<Value, String> {
    Ok(Value::F32(one(args)? as f32))
}

fn to_str(heap: &mut Heap, args: &[Value]) -> Result<Value, String> {
    let n = one(args)?;
    str_value(heap, n.to_string())
}

/// A function for each integer type, in the order of [`KINDS`].
macro_rules! per_kind {
    ($f:ident) => {
        [
            $f::<0>, $f::<1>, $f::<2>, $f::<3>, $f::<4>, $f::<5>, $f::<6>, $f::<7>,
        ]
    };
}

/// The integer methods, by the names the prelude declares them under
/// (`u8::to_int`).
fn table() -> &'static HashMap<String, NativeFn> {
    static TABLE: OnceLock<HashMap<String, NativeFn>> = OnceLock::new();
    TABLE.get_or_init(|| {
        let to: [NativeFn; 8] = per_kind!(to);
        let wrap_to: [NativeFn; 8] = per_kind!(wrap_to);
        let add: [NativeFn; 8] = per_kind!(wrapping_add);
        let sub: [NativeFn; 8] = per_kind!(wrapping_sub);
        let mul: [NativeFn; 8] = per_kind!(wrapping_mul);
        let pow: [NativeFn; 8] = per_kind!(pow);
        let mut table = HashMap::new();
        for (k, (name, ..)) in KINDS.iter().enumerate() {
            for (t, (target, ..)) in KINDS.iter().enumerate() {
                if t != k {
                    table.insert(format!("{name}::to_{target}"), to[t]);
                    table.insert(format!("{name}::wrap_to_{target}"), wrap_to[t]);
                }
            }
            table.insert(format!("{name}::wrapping_add"), add[k]);
            table.insert(format!("{name}::wrapping_sub"), sub[k]);
            table.insert(format!("{name}::wrapping_mul"), mul[k]);
            // `int` has had these for longer (see `native::NATIVES`).
            if *name != "int" {
                table.insert(format!("{name}::pow"), pow[k]);
                table.insert(format!("{name}::to_float"), to_float);
                table.insert(format!("{name}::to_f32"), to_f32);
                table.insert(format!("{name}::to_str"), to_str);
            }
        }
        table
    })
}

/// The implementation of the integer method called `name`, and its name.
pub fn implementation(name: &str) -> Option<(&'static str, NativeFn)> {
    table()
        .get_key_value(name)
        .map(|(name, f)| (name.as_str(), *f))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn wrapping_keeps_the_low_bits() {
        // u8 is type 4, i8 type 0, u64 type 7, int type 3.
        assert_eq!(wrap(4, 300), 44);
        assert_eq!(wrap(4, -1), 255);
        assert_eq!(wrap(0, 128), -128);
        assert_eq!(wrap(0, -129), 127);
        assert_eq!(wrap(7, -1), u64::MAX as i128);
        assert_eq!(wrap(3, u64::MAX as i128), -1);
        assert_eq!(wrap(3, i64::MAX as i128 + 1), i64::MIN as i128);
    }

    #[test]
    fn every_type_has_its_range() {
        assert_eq!((min(0), max(0)), (-128, 127));
        assert_eq!((min(3), max(3)), (i64::MIN as i128, i64::MAX as i128));
        assert_eq!((min(6), max(6)), (0, u32::MAX as i128));
        assert_eq!((min(7), max(7)), (0, u64::MAX as i128));
    }
}
