use std::fmt::Display;

use color_eyre::eyre::eyre;

use super::{Id, Span};

/// An integer type: how wide it is, and whether it has a sign. `int`, the
/// type of an integer literal unless something says otherwise, is 64 bits
/// wide and signed (there is no `i64`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, Hash)]
pub enum IntKind {
    I8,
    I16,
    I32,
    Int,
    U8,
    U16,
    U32,
    U64,
}

impl IntKind {
    pub const ALL: [IntKind; 8] = [
        IntKind::I8,
        IntKind::I16,
        IntKind::I32,
        IntKind::Int,
        IntKind::U8,
        IntKind::U16,
        IntKind::U32,
        IntKind::U64,
    ];

    /// How the type is written.
    pub fn name(self) -> &'static str {
        match self {
            IntKind::I8 => "i8",
            IntKind::I16 => "i16",
            IntKind::I32 => "i32",
            IntKind::Int => "int",
            IntKind::U8 => "u8",
            IntKind::U16 => "u16",
            IntKind::U32 => "u32",
            IntKind::U64 => "u64",
        }
    }

    /// The integer type written `name`.
    pub fn named(name: &str) -> Option<IntKind> {
        IntKind::ALL.into_iter().find(|k| k.name() == name)
    }

    pub fn bits(self) -> u8 {
        match self {
            IntKind::I8 | IntKind::U8 => 8,
            IntKind::I16 | IntKind::U16 => 16,
            IntKind::I32 | IntKind::U32 => 32,
            IntKind::Int | IntKind::U64 => 64,
        }
    }

    pub fn signed(self) -> bool {
        matches!(
            self,
            IntKind::I8 | IntKind::I16 | IntKind::I32 | IntKind::Int
        )
    }

    /// Its least value.
    pub fn min(self) -> i128 {
        if self.signed() {
            -(1i128 << (self.bits() - 1))
        } else {
            0
        }
    }

    /// Its greatest value.
    pub fn max(self) -> i128 {
        if self.signed() {
            (1i128 << (self.bits() - 1)) - 1
        } else {
            (1i128 << self.bits()) - 1
        }
    }

    /// Whether it has the value `n`.
    pub fn holds(self, n: i128) -> bool {
        self.min() <= n && n <= self.max()
    }

    /// Whether it has every value of `other`.
    pub fn holds_all(self, other: IntKind) -> bool {
        self.min() <= other.min() && other.max() <= self.max()
    }
}

#[derive(Debug, Clone, PartialEq)]
pub enum Type {
    /// `int`, or a sized integer type such as `u8`.
    Int(IntKind),
    /// `float`, 64 bits wide.
    Float,
    /// `f32`, a single-precision float.
    F32,
    Bool,
    String,
    Fn {
        param_types: Vec<Type>,
        ret_type: Box<Type>,
    },
    Void,
    /// `(int, str)`: two or more values of the given types, in order.
    Tuple(Vec<Type>),
    /// A struct or enum, or a type parameter, by name, with its type
    /// arguments (`Option<int>`) and where it is written.
    Named(Id, Vec<Type>, Span),
    /// A type whose error has already been reported (by the module
    /// resolver). It fits anywhere.
    Error,
}

impl Type {
    pub fn is_c_scalar(&self) -> bool {
        matches!(self, Type::Int(_) | Type::Float | Type::F32 | Type::Bool)
    }
}

impl Display for Type {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        match self {
            Type::Int(kind) => write!(f, "{}", kind.name()),
            Type::Float => write!(f, "float"),
            Type::F32 => write!(f, "f32"),
            Type::Bool => write!(f, "bool"),
            Type::String => write!(f, "str"),
            Type::Fn {
                param_types,
                ret_type,
            } => {
                let params: Vec<String> = param_types.iter().map(|t| t.to_string()).collect();
                write!(f, "({}) -> {}", params.join(", "), ret_type)
            }
            Type::Void => write!(f, "void"),
            Type::Tuple(items) => {
                let items: Vec<String> = items.iter().map(|t| t.to_string()).collect();
                write!(f, "({})", items.join(", "))
            }
            Type::Error => write!(f, "_"),
            Type::Named(name, args, _) if args.is_empty() => write!(f, "{name}"),
            Type::Named(name, args, _) => {
                let args: Vec<String> = args.iter().map(|t| t.to_string()).collect();
                write!(f, "{name}<{}>", args.join(", "))
            }
        }
    }
}

impl TryFrom<String> for Type {
    type Error = color_eyre::eyre::Error;

    fn try_from(value: String) -> Result<Self, color_eyre::eyre::Error> {
        match value.as_str() {
            "float" => Ok(Self::Float),
            "f32" => Ok(Self::F32),
            "bool" => Ok(Self::Bool),
            "str" => Ok(Self::String),
            "void" => Ok(Self::Void),
            name => match IntKind::named(name) {
                Some(kind) => Ok(Self::Int(kind)),
                None => Err(eyre!("'{value}' is not a valid type")),
            },
        }
    }
}
