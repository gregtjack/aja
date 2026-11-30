//! Traits: `trait Show { fn to_str(self) -> str; }`, implemented for a type
//! with `impl Show for Point { ... }` (see `plans/traits.md`).
//!
//! A trait lists methods, with `Self` standing for the type that
//! implements it. An impl of a trait gives each of them, with the signature
//! the trait declares once `Self` and the trait's type parameters are
//! replaced. Its methods become the type's own, called with `.` like any
//! other, and compiled the same way, so on a type that is known they cost
//! nothing extra. (Traits as bounds, and default methods, come later.)
//!
//! There is at most one impl of a trait for a type, whatever the trait's
//! arguments, and it is in the file that defines the trait or the file that
//! defines the type, so there are two places to look for it.

use std::collections::{HashMap, HashSet};

use super::{info::DefKey, methods::MethodBody, Checker, Class, Generic, Ty, TypeError};
use crate::{
    ast::{types::Type, Definition, Id, Method, Program, Source, Span, TraitMethod, TypeParam},
    diagnostic::closest_match,
    prelude,
};

/// A trait, as declared.
#[derive(Debug, Clone)]
pub struct TraitInfo {
    /// Its own type parameters: the `T` of `trait IntoIter<T>`.
    pub params: Vec<Generic>,
    /// The traits every type that implements it must implement too.
    pub supers: Vec<Id>,
    pub methods: Vec<TraitMethodInfo>,
    /// Whether it is marked `pub`, which makes the methods of its impls
    /// public too.
    pub public: bool,
    /// The file it is defined in.
    pub source: Source,
}

/// A method a trait declares.
#[derive(Debug, Clone)]
pub struct TraitMethodInfo {
    pub name: Id,
    /// The method's own type parameters.
    pub generics: Vec<Generic>,
    /// Its type, a [`Ty::Fn`], in which `Self` and the trait's type
    /// parameters are [`Ty::Param`]s.
    pub ty: Ty,
    pub has_self: bool,
    pub param_names: Vec<Id>,
}

/// An impl of a trait for a type.
#[derive(Debug, Clone)]
pub struct ImplInfo {
    /// The trait's type arguments, in terms of the impl's type parameters:
    /// what the trait's parameters are for the type, once traits can be
    /// bounds.
    #[allow(dead_code)]
    pub args: Vec<Ty>,
}

/// The name `Self` has as a type parameter of a trait.
const SELF: &str = "Self";

impl Checker {
    /// Declare the traits of `program`, once its types are declared and
    /// before its impls are.
    pub fn declare_traits(&mut self, program: &Program) {
        let mut accepted = Vec::new();
        for def in &program.definitions {
            let Definition::Trait {
                public,
                name,
                name_span,
                type_params,
                ..
            } = def
            else {
                continue;
            };
            let message = if Type::try_from(name.to_string()).is_ok() {
                Some(format!(
                    "'{name}' is a built-in type, so it can't be a trait's name"
                ))
            } else if Class::NAMES.iter().any(|(n, _)| *n == name.as_str()) {
                Some(format!(
                    "'{name}' is a built-in trait, so it can't be redefined"
                ))
            } else if self
                .traits
                .get(name)
                .is_some_and(|t| t.source == Source::Prelude)
                || prelude::is_prelude_type(name)
                    && (self.structs.contains_key(name) || self.enums.contains_key(name))
            {
                Some(format!(
                    "'{name}' is defined in the prelude, so it can't be redefined"
                ))
            } else if self.structs.contains_key(name)
                || self.enums.contains_key(name)
                || self.traits.contains_key(name)
            {
                Some(format!("'{name}' is defined more than once"))
            } else {
                None
            };
            if let Some(message) = message {
                self.error(TypeError::new(message, *name_span).help("choose a different name"));
                continue;
            }
            self.def_at(DefKey::Type(name.clone()), *name_span);
            let params = self.trait_params(type_params);
            self.traits.insert(
                name.clone(),
                TraitInfo {
                    params,
                    supers: Vec::new(),
                    methods: Vec::new(),
                    public: *public,
                    source: name_span.start.source,
                },
            );
            accepted.push(def);
        }

        // Every trait is named now, so supertraits can be looked up.
        for def in accepted {
            let Definition::Trait {
                name,
                supers,
                methods,
                ..
            } = def
            else {
                unreachable!()
            };
            let supers = self.trait_supers(name, supers);
            let methods = self.trait_methods(name, methods);
            let info = self.traits.get_mut(name).expect("declared above");
            info.supers = supers;
            info.methods = methods;
        }
        self.supertrait_cycles(program);
    }

    /// A trait's type parameters, which can't be named `Self`.
    fn trait_params(&mut self, type_params: &[TypeParam]) -> Vec<Generic> {
        if let Some(p) = type_params.iter().find(|p| p.name == SELF) {
            self.error(
                TypeError::new("'Self' can't be the name of a type parameter", p.span)
                    .help("choose a different name")
                    .note("in a trait, 'Self' is the type that implements it"),
            );
        }
        self.declare_type_params(type_params)
    }

    /// The traits `trait name: A + B` requires.
    fn trait_supers(&mut self, name: &Id, supers: &[(Id, Span)]) -> Vec<Id> {
        let mut found = Vec::new();
        for (s, span) in supers {
            if self.traits.contains_key(s) {
                self.use_at(*span, super::info::Target::Key(DefKey::Type(s.clone())));
                if !found.contains(s) {
                    found.push(s.clone());
                }
            } else if Class::NAMES.iter().any(|(n, _)| *n == s.as_str()) {
                self.error(
                    TypeError::new(format!("trait '{name}' can't require the built-in trait '{s}'"), *span)
                        .note("a type has Eq, Hash, and Ord by its shape, so a trait can't ask for them yet"),
                );
            } else {
                self.not_a_trait(s, *span);
            }
        }
        found
    }

    /// Report a supertrait that is, through others, the trait itself.
    fn supertrait_cycles(&mut self, program: &Program) {
        for def in &program.definitions {
            let Definition::Trait {
                name, name_span, ..
            } = def
            else {
                continue;
            };
            let mut seen = HashSet::new();
            let mut work: Vec<Id> = self
                .traits
                .get(name)
                .map_or(Vec::new(), |t| t.supers.clone());
            while let Some(t) = work.pop() {
                if t == *name {
                    self.error(
                        TypeError::new(format!("trait '{name}' requires itself"), *name_span)
                            .help("remove one of the traits it requires")
                            .note("a trait can't be among the traits it requires, directly or through others"),
                    );
                    if let Some(info) = self.traits.get_mut(name) {
                        info.supers.clear();
                    }
                    break;
                }
                if seen.insert(t.clone()) {
                    work.extend(self.traits.get(&t).map_or(Vec::new(), |i| i.supers.clone()));
                }
            }
        }
    }

    /// The methods a trait declares, with `Self` and its type parameters
    /// left as parameters.
    fn trait_methods(&mut self, trait_name: &Id, methods: &[TraitMethod]) -> Vec<TraitMethodInfo> {
        let trait_params = self.traits[trait_name].params.clone();
        let mut found: Vec<TraitMethodInfo> = Vec::new();
        for TraitMethod {
            method: m,
            has_default,
        } in methods
        {
            if found.iter().any(|f| f.name == m.name) {
                self.error(
                    TypeError::new(
                        format!("trait '{trait_name}' declares '{}' more than once", m.name),
                        m.name_span,
                    )
                    .help("remove one of them"),
                );
                continue;
            }
            if *has_default {
                self.error(
                    TypeError::new(
                        format!("method '{}' of trait '{trait_name}' can't have a body yet", m.name),
                        m.name_span,
                    )
                    .help(format!("end its signature with ';', and give the method in each impl of '{trait_name}'"))
                    .note("default methods come with traits as bounds"),
                );
            }
            let own = self.declare_type_params(&m.type_params);
            let mut generics = vec![Generic {
                name: SELF.into(),
                bounds: Class::ANY,
            }];
            generics.extend(trait_params.iter().cloned());
            generics.extend(own.iter().cloned());
            self.type_params = generics;
            let params: Vec<Ty> = m
                .params
                .iter()
                .enumerate()
                .map(|(i, p)| match &p.t {
                    _ if i == 0 && m.has_self => Ty::Param(SELF.into()),
                    Some(t) => self.ty_from_ast(t),
                    None => {
                        self.error(
                            TypeError::new(
                                format!(
                                    "parameter '{}' of '{trait_name}::{}' needs a type annotation",
                                    p.name, m.name
                                ),
                                p.span,
                            )
                            .help(format!("add a type, for example `{}: int`", p.name)),
                        );
                        Ty::Error
                    }
                })
                .collect();
            let ret = m.rtype.as_ref().map_or(Ty::Void, |t| self.ty_from_ast(t));
            self.type_params.clear();
            let ty = Ty::Fn(params, Box::new(ret));
            self.require_used(
                &m.type_params,
                &[&ty],
                &format!("method '{trait_name}::{}'", m.name),
            );
            self.def_at(
                DefKey::Method(trait_name.clone(), m.name.clone()),
                m.name_span,
            );
            found.push(TraitMethodInfo {
                name: m.name.clone(),
                generics: own,
                ty,
                has_self: m.has_self,
                param_names: m.params.iter().map(|p| p.name.clone()).collect(),
            });
        }
        found
    }

    /// Report that `name`, at `span`, where a trait is expected, isn't one.
    fn not_a_trait(&mut self, name: &Id, span: Span) {
        let err = if self.structs.contains_key(name) || self.enums.contains_key(name) {
            TypeError::new(format!("'{name}' is a type, not a trait"), span)
        } else {
            let names: Vec<&str> = self.traits.keys().map(|n| n.as_str()).collect();
            let err = TypeError::new(format!("cannot find trait '{name}'"), span);
            match closest_match(name, names) {
                Some(t) => err.help(format!("did you mean '{t}'?")),
                None => err,
            }
        };
        self.error(err);
    }

    /// The type `Self` names where it is written at `span`: the type of the
    /// impl it is in.
    pub(super) fn self_type(&mut self, args: &[Type], span: Span) -> Ty {
        match self.self_ty.clone() {
            Some(t) if args.is_empty() => t,
            Some(t) => {
                let shown = self.show(&t);
                self.error(
                    TypeError::new("'Self' takes no type arguments", span)
                        .help("write `Self`")
                        .note(format!("here, 'Self' is {shown}")),
                );
                Ty::Error
            }
            None => {
                self.error(
                    TypeError::new("'Self' can only be used in a trait or an impl", span)
                        .help("write the type's name"),
                );
                Ty::Error
            }
        }
    }

    /// Check `impl trait_ for target { methods }` and declare its methods
    /// as the type's, returning their bodies to check.
    pub(super) fn declare_trait_impl<'p>(
        &mut self,
        type_params: &[TypeParam],
        trait_: &Type,
        target: &Type,
        methods: &'p [Method],
        local: &HashSet<&Id>,
        declared: &mut Vec<(Id, Id, Span)>,
    ) -> Vec<MethodBody<'p>> {
        let Type::Named(trait_name, trait_args, trait_span) = trait_ else {
            let shown = trait_.to_string();
            let span = methods.first().map_or(Self::dummy_span(), |m| m.name_span);
            self.error(TypeError::new(format!("{shown} is not a trait"), span));
            return Vec::new();
        };
        let trait_span = *trait_span;
        if Class::NAMES.iter().any(|(n, _)| *n == trait_name.as_str()) {
            self.error(
                TypeError::new(format!("'{trait_name}' can't be implemented by hand"), trait_span)
                    .help("to sort by something else, use `sort_by`; for a map, choose a key that compares as you want")
                    .note("a type has Eq, Hash, and Ord by its shape, so `==` and `<` never run code you can't see"),
            );
            return Vec::new();
        }
        let Some(info) = self.traits.get(trait_name).cloned() else {
            let mut err = TypeError::new(format!("cannot find trait '{trait_name}'"), trait_span);
            if self.structs.contains_key(trait_name) || self.enums.contains_key(trait_name) {
                err = TypeError::new(format!("'{trait_name}' is a type, not a trait"), trait_span)
                    .help(format!("to give '{trait_name}' methods of its own, write `impl {trait_name} {{ ... }}`"));
            } else {
                let names: Vec<&str> = self.traits.keys().map(|n| n.as_str()).collect();
                if let Some(t) = closest_match(trait_name, names) {
                    err = err.help(format!("did you mean '{t}'?"));
                }
            }
            self.error(err);
            return Vec::new();
        };
        self.use_at(
            trait_span,
            super::info::Target::Key(DefKey::Type(trait_name.clone())),
        );

        let in_prelude = trait_span.start.source == Source::Prelude;
        let Some((type_name, impl_params)) =
            self.impl_target(type_params, target, local, in_prelude, methods, true)
        else {
            return Vec::new();
        };

        // Where it may be: with the trait, or with the type.
        let here = trait_span.start.source;
        let type_source = match (self.structs.get(&type_name), self.enums.get(&type_name)) {
            (Some(s), _) => s.source,
            (_, Some(e)) => e.source,
            _ => Source::Prelude,
        };
        if here != info.source && here != type_source {
            let short = |n: &Id| n.rsplit("::").next().unwrap_or(n).to_string();
            let (t, ty) = (short(trait_name), short(&type_name));
            self.error(
                TypeError::new(
                    format!(
                        "an impl of '{t}' for '{ty}' must be in {}, where '{t}' is defined, or in {}, where '{ty}' is defined",
                        place(trait_name, info.source),
                        place(&type_name, type_source),
                    ),
                    trait_span,
                )
                .help("move it to one of those modules")
                .note("so there are only two places to look for a type's impl of a trait"),
            );
            return Vec::new();
        }

        self.type_params = impl_params.clone();
        let args: Vec<Ty> = trait_args.iter().map(|a| self.ty_from_ast(a)).collect();
        self.type_params.clear();
        if args.len() != info.params.len() {
            let declared: Vec<String> = info.params.iter().map(Generic::declared).collect();
            let shape = if declared.is_empty() {
                trait_name.to_string()
            } else {
                format!("{trait_name}<{}>", declared.join(", "))
            };
            self.error(
                TypeError::new(
                    format!(
                        "trait '{trait_name}' takes {} but {} {} given",
                        super::plural(info.params.len(), "type argument"),
                        args.len(),
                        if args.len() == 1 { "was" } else { "were" },
                    ),
                    trait_span,
                )
                .note(format!("'{trait_name}' is declared as `{shape}`")),
            );
            return Vec::new();
        }

        let key = (trait_name.clone(), type_name.clone());
        if self.impls.contains_key(&key) {
            self.error(
                TypeError::new(
                    format!("'{type_name}' already implements '{trait_name}'"),
                    trait_span,
                )
                .help("remove one of the impls")
                .note(
                    "a type has at most one impl of a trait, whatever the trait's type arguments",
                ),
            );
            return Vec::new();
        }
        self.impls.insert(key, ImplInfo { args: args.clone() });
        declared.push((trait_name.clone(), type_name.clone(), trait_span));

        let this = self.impl_self(&type_name, &impl_params);
        // `Self` and the trait's parameters, as this impl gives them.
        let mut map: HashMap<Id, Ty> = info
            .params
            .iter()
            .map(|g| g.name.clone())
            .zip(args)
            .collect();
        map.insert(SELF.into(), this.clone());

        let mut bodies = Vec::new();
        for m in methods {
            let Some(wanted) = info.methods.iter().find(|w| w.name == m.name) else {
                let names: Vec<&str> = info.methods.iter().map(|w| w.name.as_str()).collect();
                let mut err = TypeError::new(
                    format!("'{}' is not a method of trait '{trait_name}'", m.name),
                    m.name_span,
                );
                err = match closest_match(&m.name, names.iter().copied()) {
                    Some(n) => err.help(format!("did you mean '{n}'?")),
                    None => err.help(format!(
                        "give '{type_name}' methods of its own in `impl {type_name} {{ ... }}`"
                    )),
                };
                self.error(err);
                continue;
            };
            self.self_ty = Some(this.clone());
            let body = self.declare_method(&type_name, &impl_params, m);
            self.self_ty = None;
            let Some(mut body) = body else {
                continue;
            };
            body.self_ty = Some(this.clone());
            let methods = self.methods.get_mut(&type_name).expect("just declared");
            let given = methods.get_mut(&m.name).expect("just declared");
            given.public = info.public;
            let given = given.clone();

            // The trait's signature, with this impl's types and the method's
            // own type parameters as the impl's method names them.
            let own = &given.generics[given.impl_params..];
            let mut map = map.clone();
            for (w, g) in wanted.generics.iter().zip(own) {
                map.insert(w.name.clone(), Ty::Param(g.name.clone()));
            }
            let expected = Self::subst(&wanted.ty, &map);
            let same_generics = own.len() == wanted.generics.len()
                && own
                    .iter()
                    .zip(&wanted.generics)
                    .all(|(a, b)| a.bounds == b.bounds);
            if !same_generics || given.has_self != wanted.has_self || given.ty != expected {
                let renamed: Vec<Generic> = wanted
                    .generics
                    .iter()
                    .zip(
                        own.iter()
                            .map(|g| g.name.clone())
                            .chain(std::iter::repeat_with(|| Id::from(""))),
                    )
                    .map(|(w, name)| Generic {
                        name: if name.is_empty() {
                            w.name.clone()
                        } else {
                            name
                        },
                        bounds: w.bounds,
                    })
                    .collect();
                let sig = self.show_signature(
                    &m.name,
                    &renamed,
                    &expected,
                    &wanted.param_names,
                    wanted.has_self,
                );
                let found = self.show_signature(
                    &m.name,
                    own,
                    &given.ty,
                    &given.param_names,
                    given.has_self,
                );
                self.error(
                    TypeError::new(
                        format!(
                            "method '{}' doesn't match its declaration in trait '{trait_name}'",
                            m.name
                        ),
                        m.name_span,
                    )
                    .help(format!("write `{sig}`"))
                    .note(format!("found `{found}`")),
                );
                continue;
            }
            bodies.push(body);
        }
        let missing: Vec<&TraitMethodInfo> = info
            .methods
            .iter()
            .filter(|w| !methods.iter().any(|m| m.name == w.name))
            .collect();
        if let Some(first) = missing.first() {
            let names: Vec<String> = missing.iter().map(|w| format!("'{}'", w.name)).collect();
            let mut map = map.clone();
            map.insert(SELF.into(), this.clone());
            let ty = Self::subst(&first.ty, &map);
            let sig = self.show_signature(
                &first.name,
                &first.generics,
                &ty,
                &first.param_names,
                first.has_self,
            );
            let span = target_span(target).unwrap_or(trait_span);
            self.error(
                TypeError::new(
                    format!(
                        "the impl of '{trait_name}' for '{type_name}' is missing {} {}",
                        if missing.len() == 1 {
                            "method"
                        } else {
                            "methods"
                        },
                        names.join(", "),
                    ),
                    span,
                )
                .help(format!("add `{sig} {{ ... }}`")),
            );
        }
        bodies
    }

    /// Check that each impl in `declared` (trait, type, where) has the
    /// impls its trait's supertraits require.
    pub(super) fn check_supertraits(&mut self, declared: &[(Id, Id, Span)]) {
        for (trait_name, type_name, span) in declared {
            let supers = self
                .traits
                .get(trait_name)
                .map_or(Vec::new(), |t| t.supers.clone());
            for s in supers {
                if !self.impls.contains_key(&(s.clone(), type_name.clone())) {
                    self.error(
                        TypeError::new(
                            format!("'{type_name}' implements '{trait_name}' but not '{s}', which '{trait_name}' requires"),
                            *span,
                        )
                        .help(format!("add `impl {s} for {type_name} {{ ... }}`")),
                    );
                }
            }
        }
    }

    /// The type an impl's methods take as `self`.
    pub(super) fn impl_self(&self, type_name: &Id, impl_params: &[Generic]) -> Ty {
        super::methods::builtin_ty(type_name).unwrap_or_else(|| {
            Ty::Named(
                type_name.clone(),
                impl_params
                    .iter()
                    .map(|p| Ty::Param(p.name.clone()))
                    .collect(),
            )
        })
    }

    /// A method's signature as it is written: `fn map<U>(self, f: (T) -> U) -> List<U>`.
    fn show_signature(
        &self,
        name: &Id,
        generics: &[Generic],
        ty: &Ty,
        param_names: &[Id],
        has_self: bool,
    ) -> String {
        let Ty::Fn(params, ret) = ty else {
            return name.to_string();
        };
        let params: Vec<String> = params
            .iter()
            .enumerate()
            .map(|(i, p)| match param_names.get(i) {
                _ if i == 0 && has_self => "self".to_string(),
                Some(n) => format!("{n}: {}", self.show(p)),
                None => self.show(p),
            })
            .collect();
        let generics = if generics.is_empty() {
            String::new()
        } else {
            let gs: Vec<String> = generics.iter().map(Generic::declared).collect();
            format!("<{}>", gs.join(", "))
        };
        let ret = match **ret {
            Ty::Void => String::new(),
            ref r => format!(" -> {}", self.show(r)),
        };
        format!("fn {name}{generics}({}){ret}", params.join(", "))
    }
}

/// The module something defined in `source` with the global name `name` is
/// in, for messages: "module 'geo'" for `geo::Point`.
fn place(name: &str, source: Source) -> String {
    match (source, name.rsplit_once("::")) {
        (Source::Prelude, _) => "the prelude".to_string(),
        (_, Some((module, _))) => format!("module '{module}'"),
        (_, None) => "the file being run".to_string(),
    }
}

fn target_span(t: &Type) -> Option<Span> {
    match t {
        Type::Named(_, _, span) => Some(*span),
        _ => None,
    }
}
