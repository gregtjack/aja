//! Constants: `const LIMIT: int = 100;`, at the top level of a module or
//! inside a function.
//!
//! A constant's value is a constant expression: literals, operators, other
//! constants, and lists, tuples, structs, and enum variants made of them. It
//! can't call a function, hold a closure, or use a variable, so its value
//! never changes: it is the same every time the constant is used, and using
//! it does nothing else. Like a `let`, a constant can't be assigned to.
//! Top-level constants can use each other in any order, but not in a cycle.

use std::collections::{HashMap, HashSet};

use super::{BindingKind, Checker, Target, Ty, TypeError};
use crate::ast::{Definition, Expr, Expression, Id, Program, Span, TemplatePart};

/// What a constant expression can be made of, for messages.
const CONSTANT_NOTE: &str = "a constant is made of literals, operators, other constants, \
     and lists, tuples, structs, and enum variants of them, so its value never changes";

/// A top-level constant, where it is named, and the top-level constants
/// its value uses, with where.
type ConstUses<'a> = (&'a Id, Span, Vec<(Id, Span)>);

impl Checker {
    /// Declare the program's top-level constants with the types written on
    /// them, so any code can use them, whatever order they are in.
    pub(super) fn declare_consts(&mut self, program: &Program) -> Vec<(Id, Ty)> {
        let mut declared = Vec::new();
        for def in &program.definitions {
            let Definition::Const {
                name, name_span, t, ..
            } = def
            else {
                continue;
            };
            let ty = match t {
                Some(t) => self.ty_from_ast(t),
                None => self.fresh(super::Class::ANY),
            };
            if let Some(existing) = self.scopes[0].get(name) {
                let message = match existing.kind {
                    _ if self.user_fns.contains(name) => {
                        format!("'{name}' is defined more than once, as a function and a constant")
                    }
                    BindingKind::Const => format!("constant '{name}' is defined more than once"),
                    _ => format!(
                        "constant '{name}' conflicts with the built-in function of the same name"
                    ),
                };
                let help = match existing.kind {
                    BindingKind::Function | BindingKind::Variadic
                        if !self.user_fns.contains(name) =>
                    {
                        "choose a different name"
                    }
                    _ => "rename one of the definitions",
                };
                self.error(TypeError::new(message, *name_span).help(help));
                continue;
            }
            self.define(
                name.clone(),
                ty.clone(),
                BindingKind::Const,
                Some(*name_span),
            );
            self.use_at(*name_span, Target::At(*name_span));
            declared.push((name.clone(), ty));
        }
        declared
    }

    /// Check the values of the constants [`Checker::declare_consts`]
    /// declared, and that none is defined in terms of itself.
    pub(super) fn check_consts(&mut self, program: &Program, declared: &[(Id, Ty)]) {
        let declared: HashMap<&Id, &Ty> = declared.iter().map(|(n, t)| (n, t)).collect();
        let mut uses: Vec<ConstUses> = Vec::new();
        for def in &program.definitions {
            let Definition::Const {
                name,
                name_span,
                t,
                value,
                ..
            } = def
            else {
                continue;
            };
            let Some(&ty) = declared.get(name) else {
                continue;
            };
            // Only a constant expression is checked any further: anything
            // else (a `return`, a `?`) would need a function around it.
            if !self.constant(name, value, true) {
                continue;
            }
            let found = self.expr(value);
            self.expect(ty, &found, value.span, |e, f| {
                format!("mismatched types: '{name}' is declared as {e} but was given {f}")
            });
            if t.is_none() {
                // As in a `let`, an integer literal here is an int.
                self.default_ints(ty);
                let t = self.zonk(ty);
                let help = if Self::free_vars(&t).is_empty() && t != Ty::Error {
                    format!("add a type: `const {name}: {} = ...;`", self.show(&t))
                } else {
                    format!("add a type, for example `const {name}: int = ...;`")
                };
                self.error(
                    TypeError::new(format!("constant '{name}' needs a type annotation"), *name_span)
                        .help(help)
                        .note("the types of top-level definitions are always written out; types are inferred inside function bodies"),
                );
            }
            let mut refs = Vec::new();
            constants_used(value, &|n| declared.contains_key(n), &mut refs);
            uses.push((name, *name_span, refs));
        }
        self.report_cycles(&uses);
    }

    /// Report each cycle of constants defined in terms of each other, once.
    fn report_cycles(&mut self, uses: &[ConstUses]) {
        let graph: HashMap<&Id, &Vec<(Id, Span)>> =
            uses.iter().map(|(n, _, refs)| (*n, refs)).collect();
        let mut done: HashSet<&Id> = HashSet::new();
        for (name, _, _) in uses {
            // Depth-first, keeping the path from `name` to where it is.
            let mut path: Vec<(&Id, usize)> = vec![(name, 0)];
            let mut on_path: HashSet<&Id> = HashSet::from([*name]);
            while let Some((at, next)) = path.last_mut() {
                let refs = graph.get(at).map_or(&[][..], |r| &r[..]);
                let Some((to, span)) = refs.get(*next) else {
                    done.insert(*at);
                    on_path.remove(at);
                    path.pop();
                    continue;
                };
                *next += 1;
                if on_path.contains(to) {
                    let start = path.iter().position(|(n, _)| *n == to).unwrap();
                    let mut chain: Vec<String> = path[start..]
                        .iter()
                        .map(|(n, _)| format!("'{n}'"))
                        .collect();
                    chain.push(format!("'{to}'"));
                    let (message, help) = if chain.len() == 2 {
                        (
                            format!("constant '{to}' is defined in terms of itself"),
                            "give it a value that doesn't use it",
                        )
                    } else {
                        (
                            format!(
                                "constants are defined in terms of each other: {}",
                                chain.join(" uses ")
                            ),
                            "give one of them a value that doesn't use the others",
                        )
                    };
                    self.error(TypeError::new(message, *span).help(help));
                    // One report for the cycle: its constants are done.
                    for (n, _) in &path[start..] {
                        done.insert(n);
                    }
                    continue;
                }
                if done.contains(to) || !graph.contains_key(to) {
                    continue;
                }
                let (to, _) = graph.get_key_value(to).unwrap();
                on_path.insert(to);
                path.push((to, 0));
            }
        }
    }

    /// Whether `value`, the value of the constant `name` (at the top level
    /// of a module, or in a function), is a constant expression, having
    /// reported it if not.
    pub(super) fn constant(&mut self, name: &Id, value: &Expr, top_level: bool) -> bool {
        let Some((span, why)) = self.non_constant(value) else {
            return true;
        };
        self.error(
            TypeError::new(
                format!("the value of constant '{name}' must be a constant expression, but {why}"),
                span,
            )
            .help(format!(
                "use `let {name} = ...;`{} for a value that is worked out when the program runs",
                if top_level { " inside a function" } else { "" }
            ))
            .note(CONSTANT_NOTE),
        );
        false
    }

    /// Where `e` is not a constant expression and why, if anywhere.
    fn non_constant(&self, e: &Expr) -> Option<(Span, String)> {
        let span = e.span;
        let all = |es: &mut dyn Iterator<Item = &Expr>| {
            for x in es {
                if let Some(found) = self.non_constant(x) {
                    return Some(found);
                }
            }
            None
        };
        match &e.kind {
            Expression::Int(_)
            | Expression::Float(_)
            | Expression::String(_)
            | Expression::True
            | Expression::False
            | Expression::Void
            // Reported already.
            | Expression::Error(_) => None,
            Expression::Grouping(x) | Expression::Unary(_, x) | Expression::Field(x, ..) => {
                self.non_constant(x)
            }
            Expression::BinOp(a, _, b) | Expression::Index(a, b) => {
                self.non_constant(a).or_else(|| self.non_constant(b))
            }
            Expression::List(items) | Expression::Tuple(items) => all(&mut items.iter()),
            Expression::StructLit { fields, base, .. } => {
                all(&mut fields.iter().map(|f| &f.value).chain(base.as_deref()))
            }
            Expression::Var(name) => {
                let kind = self.lookup(name)?.kind;
                let why = match kind {
                    BindingKind::Const => return None,
                    BindingKind::Var => format!("'{name}' is a `var`, which can change"),
                    BindingKind::Let => format!("'{name}' is a variable, not a constant"),
                    BindingKind::Param => format!("'{name}' is a parameter"),
                    BindingKind::Pattern | BindingKind::Loop => {
                        format!("'{name}' is bound when the program runs")
                    }
                    BindingKind::Function | BindingKind::Variadic => {
                        format!("'{name}' is a function")
                    }
                };
                Some((span, why))
            }
            Expression::Path(t, v) if self.is_variant(t, v) => None,
            Expression::Path(t, v) => Some((span, format!("'{t}::{v}' is a function"))),
            Expression::Call(callee, args) => match &callee.kind {
                Expression::Path(t, v) if self.is_variant(t, v) => all(&mut args.iter()),
                _ => Some((span, "it calls a function".to_string())),
            },
            Expression::Template(parts) => parts.iter().find_map(|p| match p {
                TemplatePart::Text(_) => None,
                TemplatePart::Expr(x) => Some((
                    x.span,
                    "a value in a template string is turned into text by calling its `to_str`"
                        .to_string(),
                )),
            }),
            Expression::Closure(..) => Some((span, "it is a closure".to_string())),
            Expression::Assign(..) => Some((span, "it assigns to a variable".to_string())),
            Expression::If(..) => Some((span, "it is an `if`".to_string())),
            Expression::Match(..) => Some((span, "it is a `match`".to_string())),
            Expression::Try(..) => Some((span, "it uses `?`".to_string())),
        }
    }

    /// Whether `t::v` is a variant of the enum `t` rather than one of its
    /// associated functions, which come first.
    fn is_variant(&self, t: &Id, v: &Id) -> bool {
        self.method(t, v).is_none()
            && self
                .enums
                .get(t)
                .is_some_and(|e| e.variants.iter().any(|(n, _)| n == v))
    }
}

/// The names `e`, a constant expression, uses for which `is_const` holds,
/// with where.
fn constants_used(e: &Expr, is_const: &dyn Fn(&Id) -> bool, out: &mut Vec<(Id, Span)>) {
    let mut each = |es: &mut dyn Iterator<Item = &Expr>| {
        for x in es {
            constants_used(x, is_const, out);
        }
    };
    match &e.kind {
        Expression::Var(name) if is_const(name) => out.push((name.clone(), e.span)),
        Expression::Grouping(x) | Expression::Unary(_, x) | Expression::Field(x, ..) => {
            each(&mut std::iter::once(&**x))
        }
        Expression::BinOp(a, _, b) | Expression::Index(a, b) => each(&mut [&**a, &**b].into_iter()),
        Expression::List(items) | Expression::Tuple(items) | Expression::Call(_, items) => {
            each(&mut items.iter())
        }
        Expression::StructLit { fields, base, .. } => {
            each(&mut fields.iter().map(|f| &f.value).chain(base.as_deref()))
        }
        _ => {}
    }
}
