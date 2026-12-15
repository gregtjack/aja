//! Methods: `impl` blocks, method calls, and associated functions.
//!
//! An `impl` gives a struct or enum functions. One that takes `self` is a
//! method, called on a value (`p.norm()`); one that doesn't is an associated
//! function, called through the type (`Point::origin()`). Methods are always
//! called with `.`: there is no second way to call one, and a method isn't a
//! value until it is wrapped in a closure.
//!
//! An `impl` must be in the same program as its type (the prelude's types get
//! theirs in the prelude), so there is one place to look for a type's methods.
//! A generic type's `impl` declares the type's parameters and gives them as
//! its arguments, `impl<T> Option<T>`; a method can add its own, as in
//! `fn map<U>(self, f: (T) -> U) -> Option<U>`. Each method is checked once,
//! like a generic function, and compiled once, as a function whose first
//! parameter is `self`.

use std::collections::{HashMap, HashSet};

use super::{
    info::{DefKey, Shown, Target},
    key, plural, Checker, Class, FnContext, Generic, Ty, TypeError,
};
use crate::{
    ast::{types::Type, Definition, Expr, Id, Method, Program, Source, Span},
    diagnostic::closest_match,
};

/// A function defined in an `impl`.
#[derive(Debug, Clone)]
pub struct MethodInfo {
    /// The name it is compiled under, e.g. `Point::norm`.
    pub global: Id,
    /// The impl's type parameters, then the method's own.
    pub generics: Vec<Generic>,
    /// How many of `generics` are the impl's.
    pub impl_params: usize,
    /// Its type, a [`Ty::Fn`] whose first parameter is `self` for a method.
    pub ty: Ty,
    pub has_self: bool,
    pub param_names: Vec<Id>,
    /// Whether it is marked `pub`; if not, only code in `source`, the file
    /// it is defined in, can call it.
    pub public: bool,
    pub source: Source,
}

impl MethodInfo {
    /// Whether code at `at` can call it.
    fn visible(&self, at: Span, std: &HashSet<Source>) -> bool {
        self.public || super::data::same_package(std, at.start.source, self.source)
    }
}

/// The name a built-in type's methods are declared under (`str` for
/// `str::len`), if `t` is a built-in type that can have methods.
pub fn builtin_name(t: &Ty) -> Option<&'static str> {
    match t {
        Ty::Int(kind) => Some(kind.name()),
        Ty::Float => Some("float"),
        Ty::F32 => Some("f32"),
        Ty::Bool => Some("bool"),
        Ty::Str => Some("str"),
        _ => None,
    }
}

/// The built-in type whose methods are declared under `name`.
pub(super) fn builtin_ty(name: &str) -> Option<Ty> {
    match name {
        "float" => Some(Ty::Float),
        "f32" => Some(Ty::F32),
        "bool" => Some(Ty::Bool),
        "str" => Some(Ty::Str),
        name => crate::ast::types::IntKind::named(name).map(Ty::Int),
    }
}

/// A method whose body is still to be checked.
pub struct MethodBody<'p> {
    method: &'p Method,
    global: Id,
    params: Vec<Ty>,
    ret: Ty,
    generics: Vec<Generic>,
    /// The type `Self` names in it.
    pub(super) self_ty: Option<Ty>,
}

impl Checker {
    /// Check the impls of `program` and declare their functions, returning
    /// the bodies to check once every signature is known.
    pub fn declare_impls<'p>(&mut self, program: &'p Program) -> Vec<MethodBody<'p>> {
        let local: HashSet<&Id> = program
            .definitions
            .iter()
            .filter_map(|d| match d {
                Definition::Struct { name, .. } | Definition::Enum { name, .. } => Some(name),
                _ => None,
            })
            .collect();
        let mut bodies = Vec::new();
        let mut trait_impls = Vec::new();
        for def in &program.definitions {
            let Definition::Impl {
                type_params,
                trait_,
                target,
                methods,
            } = def
            else {
                continue;
            };
            if let Some(t) = trait_ {
                bodies.extend(self.declare_trait_impl(
                    type_params,
                    t,
                    target,
                    methods,
                    &local,
                    &mut trait_impls,
                ));
                continue;
            }
            let in_prelude = methods
                .first()
                .is_some_and(|m| m.name_span.start.source == Source::Prelude);
            let Some((type_name, impl_params)) =
                self.impl_target(type_params, target, &local, in_prelude, methods, false)
            else {
                continue;
            };
            let this = self.impl_self(&type_name, &impl_params);
            for m in methods {
                self.self_ty = Some(this.clone());
                let body = self.declare_method(&type_name, &impl_params, m);
                self.self_ty = None;
                if let Some(mut body) = body {
                    body.self_ty = Some(this.clone());
                    bodies.push(body);
                }
            }
        }
        self.check_supertraits(&trait_impls);
        bodies
    }

    /// The type an impl is for, and the names of its type parameters, or
    /// `None` (having reported why) if it can't have one. An impl of a
    /// trait (`for_trait`) can be for a built-in type or one defined
    /// elsewhere; [`Checker::declare_trait_impl`] decides whether it may.
    pub(super) fn impl_target(
        &mut self,
        type_params: &[crate::ast::TypeParam],
        target: &Type,
        local: &HashSet<&Id>,
        in_prelude: bool,
        methods: &[Method],
        for_trait: bool,
    ) -> Option<(Id, Vec<Generic>)> {
        let builtin = match target {
            Type::Int(kind) => Some(kind.name()),
            Type::Float => Some("float"),
            Type::F32 => Some("f32"),
            Type::Bool => Some("bool"),
            Type::String => Some("str"),
            _ => None,
        };
        if let Some(name) = builtin {
            if in_prelude || for_trait {
                return Some((name.into(), Vec::new()));
            }
            if let Some(m) = methods.first() {
                self.error(
                    TypeError::new(
                        format!("methods for '{name}' can only be defined in the prelude"),
                        m.name_span,
                    )
                    .help("write a function that takes it instead")
                    .note("a type's methods are all defined next to it, so there is one place to look for them"),
                );
            }
            return None;
        }
        let Type::Named(name, args, span) = target else {
            let shown = target.to_string();
            let span = type_params.first().map_or(Self::dummy_span(), |p| p.span);
            self.error(
                TypeError::new(format!("methods can't be defined for {shown}"), span)
                    .note("an impl is for a struct or enum; built-in types get their methods from the standard library"),
            );
            return None;
        };
        let params = match (self.structs.get(name), self.enums.get(name)) {
            (Some(s), _) => s.params.clone(),
            (_, Some(e)) => e.params.clone(),
            _ => {
                self.named_type(name, args, *span);
                return None;
            }
        };
        if !local.contains(name) && !for_trait {
            self.error(
                TypeError::new(format!("methods for '{name}' can only be defined where '{name}' is defined, in the prelude"), *span)
                    .help("write a function that takes it instead")
                    .note("a type's methods are all defined next to it, so there is one place to look for them"),
            );
            return None;
        }

        let declared = self.declare_type_params(type_params);
        let matches = args.len() == params.len()
            && declared.len() == params.len()
            && args
                .iter()
                .zip(&declared)
                .all(|(a, p)| matches!(a, Type::Named(n, xs, _) if *n == p.name && xs.is_empty()));
        let example = if params.is_empty() {
            format!("impl {name}")
        } else {
            let declared: Vec<String> = params.iter().map(Generic::declared).collect();
            let names: Vec<&str> = params.iter().map(|p| p.name.as_str()).collect();
            format!("impl<{}> {name}<{}>", declared.join(", "), names.join(", "))
        };
        if !matches {
            self.error(
                TypeError::new(format!("an impl for '{name}' must be for all of it: `{example}`"), *span)
                    .help(format!("write `{example} {{ ... }}`"))
                    .note("an impl declares the type's own type parameters and gives them, in order, as its arguments"),
            );
            return None;
        }
        // The type's bounds hold for every value of it, but are written
        // again so the impl says what its methods can rely on. An impl may
        // ask for more, for methods that need more of the type's arguments.
        if let Some((d, p)) = declared
            .iter()
            .zip(&params)
            .find(|(d, p)| !d.bounds.has(p.bounds))
        {
            let span = type_params
                .iter()
                .find(|t| t.name == d.name)
                .map_or(*span, |t| t.span);
            let wanted = Generic {
                name: d.name.clone(),
                bounds: d.bounds.meet(p.bounds),
            };
            self.error(
                TypeError::new(
                    format!("type parameter '{}' of the impl for '{name}' needs the bounds '{name}' gives it", d.name),
                    span,
                )
                .help(format!("write `{}`, as in `{example}`", wanted.declared()))
                .note("an impl repeats the bounds of its type's parameters, so they can be read where its methods are"),
            );
            return None;
        }
        Some((name.clone(), declared))
    }

    pub(super) fn declare_method<'p>(
        &mut self,
        type_name: &Id,
        impl_params: &[Generic],
        m: &'p Method,
    ) -> Option<MethodBody<'p>> {
        let global: Id = format!("{type_name}::{}", m.name).into();
        let clash = match (self.structs.get(type_name), self.enums.get(type_name)) {
            (Some(s), _) if s.fields.iter().any(|(f, _)| *f == m.name) => {
                Some(format!("struct '{type_name}' has a field named '{}', so it can't also have a method with that name", m.name))
            }
            (_, Some(e)) if e.variants.iter().any(|(v, _)| *v == m.name) => {
                Some(format!("enum '{type_name}' has a variant named '{}', so it can't also have a method with that name", m.name))
            }
            _ if self.methods.get(type_name).is_some_and(|ms| ms.contains_key(&m.name)) => {
                Some(format!("'{type_name}' already has a method named '{}'", m.name))
            }
            _ => None,
        };
        if let Some(message) = clash {
            self.error(TypeError::new(message, m.name_span).help("choose a different name"));
            return None;
        }

        let own: Vec<Generic> = self
            .declare_type_params(&m.type_params)
            .into_iter()
            .filter(|p| {
                let dup = impl_params.iter().any(|i| i.name == p.name);
                if dup {
                    let span = m
                        .type_params
                        .iter()
                        .find(|t| t.name == p.name)
                        .unwrap()
                        .span;
                    self.error(
                        TypeError::new(
                            format!(
                                "type parameter '{}' is already declared by the impl",
                                p.name
                            ),
                            span,
                        )
                        .help("use the impl's, or choose a different name"),
                    );
                }
                !dup
            })
            .collect();
        let generics: Vec<Generic> = impl_params.iter().chain(&own).cloned().collect();
        self.type_params = generics.clone();
        let this = builtin_ty(type_name).unwrap_or_else(|| {
            Ty::Named(
                type_name.clone(),
                impl_params
                    .iter()
                    .map(|p| Ty::Param(p.name.clone()))
                    .collect(),
            )
        });
        let params: Vec<Ty> = m
            .params
            .iter()
            .enumerate()
            .map(|(i, p)| match &p.t {
                _ if i == 0 && m.has_self => this.clone(),
                Some(t) => self.ty_from_ast(t),
                None => {
                    self.error(
                        TypeError::new(format!("parameter '{}' of '{global}' needs a type annotation", p.name), p.span)
                            .help(format!("add a type, for example `{}: int`", p.name))
                            .note("function signatures are always written out; types are inferred inside function bodies"),
                    );
                    Ty::Error
                }
            })
            .collect();
        let ret = m.rtype.as_ref().map_or(Ty::Void, |t| self.ty_from_ast(t));
        self.type_params.clear();
        let ty = Ty::Fn(params.clone(), Box::new(ret.clone()));
        self.require_used(&m.type_params, &[&ty], &format!("function '{global}'"));

        let info = MethodInfo {
            global: global.clone(),
            generics: generics.clone(),
            impl_params: impl_params.len(),
            ty,
            has_self: m.has_self,
            param_names: m.params.iter().map(|p| p.name.clone()).collect(),
            public: m.public,
            source: m.name_span.start.source,
        };
        self.def_at(
            DefKey::Method(type_name.clone(), m.name.clone()),
            m.name_span,
        );
        self.show_at(
            m.name_span,
            Shown::Value {
                name: Some(m.name.clone()),
                ty: info.ty.clone(),
                params: Some(info.param_names.clone()),
            },
        );
        self.methods
            .entry(type_name.clone())
            .or_default()
            .insert(m.name.clone(), info);
        Some(MethodBody {
            method: m,
            global,
            params,
            ret,
            generics,
            self_ty: None,
        })
    }

    /// Check the bodies of methods declared by [`Checker::declare_impls`].
    pub fn check_method_bodies(&mut self, bodies: Vec<MethodBody>) {
        for b in bodies {
            if b.method.native {
                continue;
            }
            let ctx = FnContext {
                name: Some(b.global.clone()),
                ret: b.ret,
                ret_declared: b.method.rtype.is_some(),
                span: b.method.name_span,
                try_reported: false,
            };
            self.type_params = b.generics;
            self.self_ty = b.self_ty;
            self.function(ctx, &b.method.params, &b.params, &b.method.body);
            self.type_params.clear();
            self.self_ty = None;
            self.report_unresolved();
        }
    }

    /// Record that `type_name`'s function `name`, `info`, is used at `span`.
    fn method_used(&mut self, type_name: &Id, name: &Id, info: &MethodInfo, span: Span) {
        let def = DefKey::Method(type_name.clone(), name.clone());
        self.use_at(span, Target::Key(def));
        self.show_at(
            span,
            Shown::Value {
                name: Some(name.clone()),
                ty: info.ty.clone(),
                params: Some(info.param_names.clone()),
            },
        );
    }

    pub fn method(&self, type_name: &Id, name: &Id) -> Option<&MethodInfo> {
        self.methods.get(type_name)?.get(name)
    }

    /// The names of a type's methods that code at `at` can call, sorted,
    /// for messages.
    fn method_names(&self, type_name: &Id, at: Span) -> Vec<Id> {
        let mut names: Vec<Id> = self.methods.get(type_name).map_or(Vec::new(), |ms| {
            ms.iter()
                .filter(|(_, info)| info.visible(at, &self.std_sources))
                .map(|(name, _)| name.clone())
                .collect()
        });
        names.sort();
        names
    }

    /// `obj.name(args)`: a method call, checked here (`Ok`, its result), or
    /// a call of a struct's field (`Err`, the field's type, to be called).
    pub fn method_call(
        &mut self,
        obj: &Expr,
        name: &Id,
        name_span: Span,
        callee: &Expr,
        args: &[Expr],
        span: Span,
    ) -> Result<Ty, Ty> {
        let t = self.expr(obj);
        self.access_at(name_span, &t);
        match self.settle(&t) {
            Ty::Named(n, targs) => {
                if let Some(info) = self.method(&n, name).cloned() {
                    self.method_used(&n, name, &info, name_span);
                    return Ok(self.call_method(&n, name, info, &targs, callee, args, span));
                }
                if name == "compare" {
                    return Ok(self.compare_method(&t, callee, args));
                }
                let is_field = self
                    .structs
                    .get(&n)
                    .is_some_and(|s| s.fields.iter().any(|(f, _)| f == name));
                if is_field {
                    return Err(self.field_on(&t, obj.span, name, name_span, callee.span));
                }
                let kind = if self.structs.contains_key(&n) {
                    "struct"
                } else {
                    "enum"
                };
                let methods = self.method_names(&n, name_span);
                let fields: Vec<Id> = self.structs.get(&n).map_or(Vec::new(), |s| {
                    s.fields.iter().map(|(f, _)| f.clone()).collect()
                });
                let help =
                    match closest_match(name, methods.iter().chain(&fields).map(|m| m.as_str())) {
                        Some(s) if methods.iter().any(|m| m == s) => {
                            format!("a method with a similar name exists: '{s}'")
                        }
                        Some(s) => format!("a field with a similar name exists: '{s}'"),
                        None if methods.is_empty() => format!(
                            "'{n}' has no methods; define them in an `impl {n} {{ ... }}` block"
                        ),
                        None => format!("its methods are: {}", methods.join(", ")),
                    };
                self.error(
                    TypeError::new(format!("{kind} '{n}' has no method '{name}'"), name_span)
                        .help(help),
                );
            }
            Ty::Error | Ty::Never => {}
            Ty::Var(_) => {
                self.error(
                    TypeError::new(
                        format!("type annotations needed: the type of this value must be known to call its method '{name}'"),
                        obj.span,
                    )
                    .help("annotate the variable or parameter it comes from, e.g. `p: Point`"),
                );
                self.poison(&[&t]);
            }
            other if name == "compare" && self.method_of(&other, name).is_none() => {
                return Ok(self.compare_method(&other, callee, args));
            }
            other => {
                if let Some(n) = builtin_name(&other) {
                    let n = Id::from(n);
                    if let Some(info) = self.method(&n, name).cloned() {
                        return Ok(self.call_method(&n, name, info, &[], callee, args, span));
                    }
                    let methods = self.method_names(&n, name_span);
                    let help = match closest_match(name, methods.iter().map(|m| m.as_str())) {
                        Some(s) => format!("a method with a similar name exists: '{s}'"),
                        None => format!("its methods are: {}", methods.join(", ")),
                    };
                    self.error(
                        TypeError::new(format!("{n} has no method '{name}'"), name_span).help(help),
                    );
                } else {
                    let shown = self.show(&other);
                    self.error(TypeError::new(
                        format!("{shown} has no method '{name}'"),
                        name_span,
                    ));
                }
            }
        }
        for a in args {
            self.expr(a);
        }
        Ok(Ty::Error)
    }

    /// The method a built-in type (`int`, `str`, ...) has named `name`.
    fn method_of(&self, t: &Ty, name: &Id) -> Option<&MethodInfo> {
        self.method(&Id::from(builtin_name(t)?), name)
    }

    /// `a.compare(b)`, for `a` of type `t`: the method every `Ord` type has
    /// (unless it defines its own), which gives an `Ordering`. It calls the
    /// prelude's `Ordering::of(a, b)`.
    fn compare_method(&mut self, t: &Ty, callee: &Expr, args: &[Expr]) -> Ty {
        let ordering = Ty::Named("Ordering".into(), Vec::new());
        if !self.constrain(t, Class::ORD.implied()) {
            let shown = self.show(t);
            let mut err = TypeError::new(
                format!("{shown} has no method 'compare', since it isn't Ord"),
                callee.span,
            );
            err = match self.zonk(t) {
                Ty::Param(p) => {
                    let wanted = Generic {
                        bounds: self.bounds_of(&p).meet(Class::ORD.implied()),
                        name: p.clone(),
                    };
                    err.help(format!(
                        "add a bound where '{p}' is declared: `{}`",
                        wanted.declared()
                    ))
                }
                Ty::Float | Ty::F32 => err
                    .note(self.unmet_note(t, Class::ORD))
                    .help("compare floats with '<' and '>'"),
                _ => err.note(self.unmet_note(t, Class::ORD)),
            };
            self.error(err);
            for a in args {
                self.expr(a);
            }
            return ordering;
        }
        match args {
            [other] => {
                let found = self.expr_expecting(other, t);
                self.expect(t, &found, other.span, |e, f| {
                    format!(
                        "mismatched types: 'compare' compares a value with another {e}, found {f}"
                    )
                });
            }
            _ => {
                self.error(TypeError::new(
                    format!(
                        "method 'compare' takes 1 argument but {} {} given",
                        args.len(),
                        if args.len() == 1 { "was" } else { "were" }
                    ),
                    callee.span,
                ));
                for a in args {
                    self.expr(a);
                }
            }
        }
        self.functions
            .insert(key(callee.span), "Ordering::of".into());
        ordering
    }

    #[allow(clippy::too_many_arguments)]
    fn call_method(
        &mut self,
        type_name: &Id,
        name: &Id,
        info: MethodInfo,
        targs: &[Ty],
        callee: &Expr,
        args: &[Expr],
        span: Span,
    ) -> Ty {
        if !info.has_self {
            self.error(
                TypeError::new(
                    format!("'{name}' is an associated function of '{type_name}', not a method, so it isn't called on a value"),
                    callee.span,
                )
                .help(format!("call it as `{type_name}::{name}(...)`")),
            );
            for a in args {
                self.expr(a);
            }
            return Ty::Error;
        }
        if !info.visible(callee.span, &self.std_sources) {
            self.private_method(type_name, name, &info, callee.span);
        }
        self.impl_bounds(type_name, &info, targs, callee.span);
        let map: HashMap<Id, Ty> = info
            .generics
            .iter()
            .enumerate()
            .map(|(i, g)| {
                (
                    g.name.clone(),
                    if i < info.impl_params {
                        targs[i].clone()
                    } else {
                        self.fresh(g.bounds)
                    },
                )
            })
            .collect();
        let Ty::Fn(params, ret) = Self::subst(&info.ty, &map) else {
            unreachable!()
        };
        let (params, names) = (&params[1..], &info.param_names[1..]);
        let what = format!("method '{}'", info.global);
        if params.len() != args.len() {
            self.error(TypeError::new(
                format!(
                    "{what} takes {} but {} {} given",
                    plural(params.len(), "argument"),
                    args.len(),
                    if args.len() == 1 { "was" } else { "were" },
                ),
                span,
            ));
            for a in args {
                self.expr(a);
            }
            return *ret;
        }
        for ((arg, param), pname) in args.iter().zip(params).zip(names) {
            let found = self.expr_expecting(arg, param);
            self.expect(param, &found, arg.span, |e, f| {
                format!("mismatched types: parameter '{pname}' of {what} expects {e}, found {f}")
            });
        }
        // What goes to another task can't reach a `var` of this one.
        let to_another_task = match info.global.as_str() {
            "std::task::Scope::spawn" => {
                Some("a task can't use a `var` of the task that spawns it")
            }
            "std::channel::Sender::send" => {
                Some("a value sent on a channel can't reach a `var` of the task sending it")
            }
            _ => None,
        };
        if let (Some(what), Some(value)) = (to_another_task, args.first()) {
            self.check_shared(value, what);
        }
        self.functions.insert(key(callee.span), info.global);
        *ret
    }

    /// Check that `targs`, the type arguments of a value whose method `info`
    /// is called at `span`, meet the bounds of the method's impl, which may
    /// ask more of them than the type does.
    fn impl_bounds(&mut self, type_name: &Id, info: &MethodInfo, targs: &[Ty], span: Span) {
        // The type's own bounds hold already: they are checked wherever the
        // type is written or made.
        let own: Vec<Class> = match (self.structs.get(type_name), self.enums.get(type_name)) {
            (Some(s), _) => s.params.iter().map(|p| p.bounds).collect(),
            (_, Some(e)) => e.params.iter().map(|p| p.bounds).collect(),
            _ => Vec::new(),
        };
        for (i, (g, t)) in info.generics[..info.impl_params]
            .iter()
            .zip(targs)
            .enumerate()
        {
            let extra = g.bounds.minus(own.get(i).copied().unwrap_or(Class::ANY));
            if extra == Class::ANY || self.constrain(t, g.bounds) {
                continue;
            }
            let shown = self.show(t);
            let note = self.unmet_note(t, g.bounds);
            self.error(
                TypeError::new(
                    format!(
                        "'{}' needs '{}' to be {}, but here it is {shown}",
                        info.global,
                        g.name,
                        g.bounds.show()
                    ),
                    span,
                )
                .note(note),
            );
        }
    }

    /// `Type::name` for an associated function: its type, for this use. `None`
    /// if `Type` has no function `name`, so the path is a variant.
    pub fn associated(&mut self, type_name: &Id, name: &Id, span: Span) -> Option<Ty> {
        let info = self.method(type_name, name)?.clone();
        if info.has_self {
            self.error(
                TypeError::new(
                    format!("'{name}' is a method of '{type_name}', so it is called on a value"),
                    span,
                )
                .help(format!("call it as `value.{name}(...)`, on a {type_name}")),
            );
            return Some(Ty::Error);
        }
        if !info.visible(span, &self.std_sources) {
            self.private_method(type_name, name, &info, span);
        }
        self.method_used(type_name, name, &info, span);
        self.functions.insert(key(span), info.global.clone());
        let ty = self.instantiate(&info.generics, &info.ty);
        let bytes = match (type_name.as_str(), name.as_str()) {
            ("Buffer", "new" | "with_capacity" | "filled" | "from") | ("Array", "from") => {
                Some(format!("{type_name}::bytes_{name}"))
            }
            _ => None,
        };
        if let Some(bytes) = bytes {
            self.byte_constructors.push((span, ty.clone(), Id::from(bytes.as_str())));
        }
        Some(ty)
    }

    fn private_method(&mut self, type_name: &Id, name: &Id, info: &MethodInfo, span: Span) {
        let what = if info.has_self {
            "method"
        } else {
            "associated function"
        };
        self.error(
            TypeError::new(format!("{what} '{name}' of '{type_name}' is private"), span).help(
                format!(
                    "only code in {} can call it; mark it 'pub' there to call it here",
                    super::data::owner(type_name, info.source)
                ),
            ),
        );
    }

    /// Check `e`, an expression in a template string, whose type must
    /// implement `Show`, as `str`, `int`, `float`, and `bool` do. Its
    /// `to_str` method is recorded for the backends to call.
    pub fn template_part(&mut self, e: &Expr) {
        const NOTE: &str =
            "an expression in a template string must be of a type that implements Show, \
                            as str, int, float, and bool do";
        let t = self.expr(e);
        let name: Id = match self.settle(&t) {
            Ty::Str | Ty::Error | Ty::Never => return,
            Ty::Named(n, _) => n,
            other => match builtin_name(&other) {
                Some(n) => n.into(),
                None => {
                    let shown = self.show(&other);
                    let mut err = TypeError::new(
                        format!("{shown} can't be put in a template string"),
                        e.span,
                    );
                    err = match other {
                        Ty::Var(_) => TypeError::new(
                            "type annotations needed: the type of this value must be known to put it in a template string",
                            e.span,
                        )
                        .help("annotate the variable or parameter it comes from, e.g. `x: int`"),
                        Ty::Param(p) => err.note(format!(
                            "'{p}' could be any type, and not every type implements Show"
                        )),
                        _ => err.note(NOTE),
                    };
                    self.error(err);
                    self.poison(&[&t]);
                    return;
                }
            },
        };
        let to_str = Id::from("to_str");
        if self.implements(&name, "Show") {
            let info = self
                .method(&name, &to_str)
                .expect("an impl of Show has to_str");
            self.templates.insert(key(e.span), info.global.clone());
            return;
        }
        let short = name.rsplit("::").next().unwrap_or(&name).to_string();
        let mut err = TypeError::new(
            format!("'{short}' can't be put in a template string, since it doesn't implement Show"),
            e.span,
        );
        err = if self.method(&name, &to_str).is_some() {
            err.help(format!(
                "move its method `to_str` into `impl Show for {short} {{ ... }}`"
            ))
            .note("a template calls `to_str` only on a type that implements Show")
        } else {
            err.help(format!(
                "write `impl Show for {short} {{ fn to_str(self) -> str {{ ... }} }}`"
            ))
            .note(NOTE)
        };
        self.error(err);
    }

    /// Whether the type named `type_name` has an impl of the prelude's
    /// trait `trait_name`.
    fn implements(&self, type_name: &Id, trait_name: &str) -> bool {
        self.impls
            .contains_key(&(Id::from(trait_name), type_name.clone()))
    }

    /// The type of the values a `for` loop over a value of type `t` (at
    /// `span`) goes over: `T` for an `Iter<T>`, or for a value whose type
    /// implements `IntoIter<T>`, whose `iter` the loop then calls.
    pub fn iter_item(&mut self, t: &Ty, span: Span) -> Ty {
        const HELP: &str = "a for loop goes over an Iter, such as a range `0..n`, \
                            or a value whose type implements IntoIter";
        match self.settle(t) {
            Ty::Named(n, args) if n == "Iter" => args[0].clone(),
            Ty::Named(n, targs) => {
                let iter = Id::from("iter");
                let info = match self.method(&n, &iter).cloned() {
                    Some(info) if self.implements(&n, "IntoIter") => info,
                    found => {
                        let short = n.rsplit("::").next().unwrap_or(&n).to_string();
                        let err = TypeError::new(
                            format!("'{short}' can't be looped over, since it doesn't implement IntoIter"),
                            span,
                        );
                        self.error(if found.is_some() {
                            err.help(format!("move its method `iter` into `impl IntoIter<...> for {short} {{ ... }}`"))
                                .note("a for loop calls `iter` only on a type that implements IntoIter")
                        } else {
                            err.help(format!(
                                "write `impl IntoIter<...> for {short} {{ fn iter(self) -> Iter<...> {{ ... }} }}`, or loop over an Iter"
                            ))
                        });
                        return Ty::Error;
                    }
                };
                self.impl_bounds(&n, &info, &targs, span);
                let map: HashMap<Id, Ty> = info
                    .generics
                    .iter()
                    .enumerate()
                    .map(|(i, g)| {
                        let t = if i < info.impl_params {
                            targs[i].clone()
                        } else {
                            self.fresh(g.bounds)
                        };
                        (g.name.clone(), t)
                    })
                    .collect();
                let Ty::Fn(params, ret) = Self::subst(&info.ty, &map) else {
                    unreachable!("a method's type is a function type")
                };
                match self.resolve(&ret) {
                    Ty::Named(r, item) if r == "Iter" && info.has_self && params.len() == 1 => {
                        if !info.visible(span, &self.std_sources) {
                            self.private_method(&n, &Id::from("iter"), &info, span);
                        }
                        self.for_iters.insert(key(span), info.global.clone());
                        item[0].clone()
                    }
                    _ => {
                        let shown = self.show(&info.ty);
                        self.error(
                            TypeError::new(format!("'{n}' can't be looped over"), span)
                                .help(format!(
                                    "for a for loop to use it, '{n}::iter' must be a method that takes only `self` and returns an Iter"
                                ))
                                .note(format!("'{}' has type {shown}", info.global)),
                        );
                        Ty::Error
                    }
                }
            }
            Ty::Error | Ty::Never => Ty::Error,
            Ty::Var(_) => {
                self.error(
                    TypeError::new(
                        "type annotations needed: the type of this value must be known to loop over it",
                        span,
                    )
                    .help("annotate the variable or parameter it comes from"),
                );
                self.poison(&[t]);
                Ty::Error
            }
            other => {
                let shown = self.show(&other);
                self.error(
                    TypeError::new(format!("{shown} can't be looped over"), span).help(HELP),
                );
                Ty::Error
            }
        }
    }

    /// A help message for `obj.name` without a call when `name` is a method.
    pub fn method_not_called(&self, type_name: &Id, name: &Id) -> Option<String> {
        let info = self.method(type_name, name)?;
        Some(if info.has_self {
            format!("'{name}' is a method, so it must be called: `.{name}(...)`; to pass it around, wrap it in a closure")
        } else {
            format!("'{name}' is an associated function, called as `{type_name}::{name}(...)`")
        })
    }
}
