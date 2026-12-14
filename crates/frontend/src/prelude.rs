//! The prelude: types every program can use without importing them, written
//! in Aja (`prelude.aja`) and compiled into the `aja` binary.
//!
//! The type checker and each backend add the prelude's definitions before a
//! program's own. Its enums' variants can be written by themselves (`Some(1)`
//! for `Option::Some(1)`); the parser expands them, so later passes only see
//! qualified variants.

use std::sync::OnceLock;

use crate::{
    ast::{types::IntKind, Definition, Source},
    lexer::tokenize_source,
    parse::Parser,
};

/// The part of the prelude that is written out: everything but what the
/// integer types have in common.
const WRITTEN: &str = include_str!("prelude.aja");

/// The prelude's source: `prelude.aja`, then what every integer type has
/// (see [`integers`]).
pub fn source() -> &'static str {
    static SOURCE: OnceLock<String> = OnceLock::new();
    SOURCE.get_or_init(|| format!("{WRITTEN}\n{}", integers()))
}

/// The methods the integer types share, written once for each type: the
/// conversions between them, arithmetic that wraps around, and for the
/// sized types what `prelude.aja` gives `int` (`min`, `pow`, `to_str`, ...).
fn integers() -> String {
    let mut out = String::from(
        "// ---- Integer types ----------------------------------------------------\n\
         //\n\
         // What every integer type has. `int` has the rest of its methods above;\n\
         // the sized types have the same ones.\n",
    );
    for k in IntKind::ALL {
        let name = k.name();
        let a = article(name);
        out += &format!("\nimpl {name} {{\n");
        out += &format!(
            "    // The least {name}.\n    pub fn min_value() -> {name} {{\n        {}\n    }}\n\n\
             \x20   // The greatest {name}.\n    pub fn max_value() -> {name} {{\n        {}\n    }}\n",
            k.min(),
            k.max()
        );
        for t in IntKind::ALL {
            if t == k {
                continue;
            }
            let (to, an) = (t.name(), article(t.name()));
            if t.holds_all(k) {
                out += &format!(
                    "\n    // It as {an} {to}, which has every {name}.\n\
                     \x20   pub native fn to_{to}(self) -> {to};\n"
                );
                continue;
            }
            // The values of both types: the ones that convert.
            let (low, high) = (k.min().max(t.min()), k.max().min(t.max()));
            let mut fits = Vec::new();
            if low > k.min() {
                fits.push(format!("self >= {low}"));
            }
            if high < k.max() {
                fits.push(format!("self <= {high}"));
            }
            let fits = fits.join(" && ");
            out += &format!(
                "\n    // It as {an} {to}. Stops the program if it isn't from {low} to {high}.\n\
                 \x20   pub native fn to_{to}(self) -> {to};\n\n\
                 \x20   // It as {an} {to}, or `None` if it isn't from {low} to {high}.\n\
                 \x20   pub fn try_to_{to}(self) -> Option<{to}> {{\n\
                 \x20       if {fits} {{\n\
                 \x20           Some(self.wrap_to_{to}())\n\
                 \x20       }} else {{\n\
                 \x20           None\n\
                 \x20       }}\n\
                 \x20   }}\n\n\
                 \x20   // The {to} with its lowest {} bits: it, if it is from {low} to {high}.\n\
                 \x20   pub native fn wrap_to_{to}(self) -> {to};\n",
                t.bits()
            );
        }
        out += &format!(
            "\n    // `self + other`, keeping the lowest {bits} bits of a sum that doesn't\n\
             \x20   // fit instead of stopping the program.\n\
             \x20   pub native fn wrapping_add(self, other: {name}) -> {name};\n\n\
             \x20   // `self - other`, wrapping around as `wrapping_add` does.\n\
             \x20   pub native fn wrapping_sub(self, other: {name}) -> {name};\n\n\
             \x20   // `self * other`, wrapping around as `wrapping_add` does.\n\
             \x20   pub native fn wrapping_mul(self, other: {name}) -> {name};\n",
            bits = k.bits()
        );
        if k == IntKind::Int {
            out += "}\n";
            continue;
        }
        out += &format!(
            "\n    // It as a float, as near as a float can be.\n\
             \x20   pub native fn to_float(self) -> float;\n\n\
             \x20   // It as an f32, as near as an f32 can be.\n\
             \x20   pub native fn to_f32(self) -> f32;\n\n\
             \x20   pub fn min(self, other: {name}) -> {name} {{\n\
             \x20       if other < self {{\n            other\n        }} else {{\n            self\n        }}\n\
             \x20   }}\n\n\
             \x20   pub fn max(self, other: {name}) -> {name} {{\n\
             \x20       if other > self {{\n            other\n        }} else {{\n            self\n        }}\n\
             \x20   }}\n\n\
             \x20   // It, moved into the range `low..=high`.\n\
             \x20   pub fn clamp(self, low: {name}, high: {name}) -> {name} {{\n\
             \x20       self.max(low).min(high)\n\
             \x20   }}\n\n\
             \x20   // It to the power `exponent`, which must not be negative. Stops the\n\
             \x20   // program if the result is too large for {a} {name}.\n\
             \x20   pub native fn pow(self, exponent: int) -> {name};\n"
        );
        if k.signed() {
            out += &format!(
                "\n    pub fn abs(self) -> {name} {{\n\
                 \x20       if self < 0 {{\n            -self\n        }} else {{\n            self\n        }}\n\
                 \x20   }}\n"
            );
        }
        out += &format!(
            "}}\n\nimpl Show for {name} {{\n\
             \x20   // It in decimal, as `println` shows it.\n\
             \x20   native fn to_str(self) -> str;\n}}\n"
        );
    }
    out
}

/// "an" before "i8", "a" before "u8".
fn article(name: &str) -> &'static str {
    if name.starts_with('i') {
        "an"
    } else {
        "a"
    }
}

/// The prelude's variants that can be written without their enum's name, and
/// the enum each belongs to.
pub const VARIANTS: &[(&str, &str)] = &[
    ("Some", "Option"),
    ("None", "Option"),
    ("Ok", "Result"),
    ("Err", "Result"),
];

/// The enum a prelude variant written by itself belongs to, e.g. `Option`
/// for `Some`.
pub fn variant_enum(name: &str) -> Option<&'static str> {
    VARIANTS.iter().find(|(v, _)| *v == name).map(|(_, e)| *e)
}

/// How a variant is written: by itself for the prelude's (`Some`), and with
/// its enum's name otherwise (`Shape::Circle`).
pub fn variant_display(enum_name: &str, variant: &str) -> String {
    match variant_enum(variant) {
        Some(e) if e == enum_name => variant.to_string(),
        _ => format!("{enum_name}::{variant}"),
    }
}

/// The prelude's definitions.
pub fn definitions() -> Vec<Definition> {
    thread_local! {
        // Read once: the checker and each backend ask for them.
        static DEFINITIONS: Vec<Definition> = read();
    }
    DEFINITIONS.with(Vec::clone)
}

fn read() -> Vec<Definition> {
    // Messages about what is read here can point into it.
    crate::diagnostic::set_prelude(source());
    let tokens = tokenize_source(source(), Source::Prelude).expect("the prelude lexes");
    Parser::new(tokens.into_iter())
        .parse()
        .expect("the prelude parses")
        .definitions
}

/// The types the prelude defines.
pub const TYPES: &[&str] = &[
    "Option", "Result", "Ordering", "Iter", "List", "Show", "IntoIter",
];

/// Whether `name` is a type the prelude defines.
pub fn is_prelude_type(name: &str) -> bool {
    TYPES.contains(&name)
}
