//! What the checker finds out about each place in a program, for tools that
//! show it rather than run it: the type of each expression and binding,
//! where each name used is defined, and which fields and methods the value
//! before a `.` has. A language server answers hover, go to definition, and
//! completion from it.
//!
//! The checker records it only when asked (see [`check_modules_with_info`]),
//! and records it even when it finds errors, since code being edited
//! usually has some. A type that the errors left unknown shows as `_`.
//!
//! [`check_modules_with_info`]: super::check_modules_with_info

use std::collections::{HashMap, HashSet};

use super::{data::same_package, methods::builtin_name, Checker, Ty};
use crate::ast::{Id, Location, Source, Span};

/// Something a use can refer to that may be defined after it, so is looked
/// up once the whole program has been checked.
#[derive(Debug, Clone, PartialEq, Eq, Hash)]
pub(super) enum DefKey {
    /// A struct or enum.
    Type(Id),
    /// A struct's field: the struct, then the field.
    Field(Id, Id),
    /// An enum's variant.
    Variant(Id, Id),
    /// A method or associated function: the type, then the function.
    Method(Id, Id),
}

/// Where a use's definition is.
#[derive(Debug, Clone)]
pub(super) enum Target {
    At(Span),
    Key(DefKey),
}

/// What to show for a place in the source.
#[derive(Debug, Clone)]
pub(super) enum Shown {
    /// A value: an expression, or a name bound to one. A function's
    /// parameter names, when known, are shown in its signature.
    Value {
        name: Option<Id>,
        ty: Ty,
        params: Option<Vec<Id>>,
    },
    /// A struct or enum, named where it is defined or used.
    Type(Id),
}

/// What the checker has recorded so far, with types not yet solved.
#[derive(Debug, Clone, Default)]
pub(super) struct Recorder {
    shown: Vec<(Span, Shown)>,
    uses: Vec<(Span, Target)>,
    /// The name after each `.`, and the type of the value before it.
    accesses: Vec<(Span, Ty)>,
    /// Each `Type::name`, and the type.
    paths: Vec<(Span, Id)>,
    defs: HashMap<DefKey, Span>,
}

/// A field or method of a type, offered after a `.`.
#[derive(Debug, Clone, PartialEq)]
pub struct Member {
    pub name: Id,
    pub kind: MemberKind,
    /// Its type as written: `int` for a field, `fn norm(self) -> int` for
    /// a method.
    pub detail: String,
    public: bool,
    source: Source,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub enum MemberKind {
    Field,
    Method,
    /// An enum's variant, after `Shape::`.
    Variant,
    /// An associated function, after `Point::`.
    Function,
}

/// What can follow a `.` on a value of some type.
#[derive(Debug, Clone)]
enum Access {
    /// A struct, enum, or built-in type, by the name its members are kept
    /// under.
    Named(Id),
    /// A tuple, with its values' types.
    Tuple(Vec<String>),
}

/// What the checker found out about each place in a program.
#[derive(Debug, Clone, Default)]
pub struct Info {
    hovers: Vec<(Span, String)>,
    definitions: Vec<(Span, Span)>,
    accesses: Vec<(Span, Access)>,
    members: HashMap<Id, Vec<Member>>,
    paths: Vec<(Span, Id)>,
    /// What can follow `Type::` for each type: its variants (in the order
    /// they are declared), then its associated functions (by name).
    statics: HashMap<Id, Vec<Member>>,
    std_sources: HashSet<Source>,
    /// Each top-level function's and type's signature, by global name.
    signatures: HashMap<Id, String>,
}

/// Whether `span` holds the position `at` (in `source`, by line and
/// column), counting the position just after its end when `end` is set.
fn holds(span: &Span, source: Source, at: (u32, u32), end: bool) -> bool {
    let start = (span.start.line, span.start.col);
    let stop = (span.end.line, span.end.col);
    span.start.source == source && start <= at && (at < stop || (end && at == stop))
}

/// The narrowest of `items` whose span holds `at`.
fn narrowest<T>(
    items: &[(Span, T)],
    source: Source,
    at: (u32, u32),
    end: bool,
) -> Option<&(Span, T)> {
    items
        .iter()
        .filter(|(s, _)| holds(s, source, at, end))
        .min_by_key(|(s, _)| s.end.pos.saturating_sub(s.start.pos))
}

impl Info {
    /// How the top-level function or type whose global name is `global`
    /// (`std::io::stdout`) is declared: `fn stdout() -> std::io::Writer`,
    /// or `struct Writer`.
    pub fn signature(&self, global: &str) -> Option<&str> {
        self.signatures.get(global).map(String::as_str)
    }

    /// What to show for the place at `at`: the type of the narrowest
    /// expression or binding there, or the type named there, with where it
    /// is.
    pub fn hover(&self, at: Location) -> Option<(Span, &str)> {
        let key = (at.line, at.col);
        narrowest(&self.hovers, at.source, key, false)
            .or_else(|| narrowest(&self.hovers, at.source, key, true))
            .map(|(s, h)| (*s, h.as_str()))
    }

    /// Where the name at `at` is defined.
    pub fn definition(&self, at: Location) -> Option<Span> {
        let key = (at.line, at.col);
        narrowest(&self.definitions, at.source, key, false)
            .or_else(|| narrowest(&self.definitions, at.source, key, true))
            .map(|(_, d)| *d)
    }

    /// Where what the name at `at` refers to (or, at a definition, what it
    /// defines) is defined, and every use of it.
    pub fn references(&self, at: Location) -> Vec<Span> {
        let key = (at.line, at.col);
        let def = self.definition(at).or_else(|| {
            self.definitions
                .iter()
                .map(|(_, d)| *d)
                .filter(|d| holds(d, at.source, key, true))
                .min_by_key(|d| d.end.pos.saturating_sub(d.start.pos))
        });
        let Some(def) = def else {
            return Vec::new();
        };
        let mut refs: Vec<Span> = self
            .definitions
            .iter()
            .filter(|(_, d)| *d == def)
            .map(|(u, _)| *u)
            .collect();
        refs.push(def);
        refs.sort_by_key(|s| (s.start.source, s.start.pos, s.end.pos));
        refs.dedup();
        refs
    }

    /// The fields and methods that code at `at` can use on the value
    /// before the `.` whose name (perhaps partly written) is at `at`, or
    /// `None` if `at` isn't after a `.`.
    pub fn members(&self, at: Location) -> Option<Vec<&Member>> {
        let (_, access) = narrowest(&self.accesses, at.source, (at.line, at.col), true)?;
        let members = match access {
            Access::Named(name) => self.members.get(name).map_or_else(Vec::new, |ms| {
                ms.iter()
                    .filter(|m| m.public || same_package(&self.std_sources, at.source, m.source))
                    .collect()
            }),
            Access::Tuple(_) => Vec::new(),
        };
        Some(members)
    }

    /// The variants and associated functions that code at `at` can use of
    /// the type before the `::` whose name (perhaps partly written) is at
    /// `at`, or `None` if `at` isn't in such a path.
    pub fn type_members(&self, at: Location) -> Option<Vec<&Member>> {
        let (_, name) = narrowest(&self.paths, at.source, (at.line, at.col), true)?;
        Some(self.statics.get(name).map_or_else(Vec::new, |ms| {
            ms.iter()
                .filter(|m| m.public || same_package(&self.std_sources, at.source, m.source))
                .collect()
        }))
    }

    /// The values of the tuple before the `.` at `at`, as `(index, type)`,
    /// if the value there is a tuple.
    pub fn tuple_members(&self, at: Location) -> Option<Vec<(usize, &str)>> {
        match narrowest(&self.accesses, at.source, (at.line, at.col), true)? {
            (_, Access::Tuple(items)) => {
                Some(items.iter().map(String::as_str).enumerate().collect())
            }
            _ => None,
        }
    }
}

impl Checker {
    /// Start recording what [`Info`] holds.
    pub(super) fn record(&mut self) {
        self.recorder = Some(Box::default());
    }

    /// Whether what happens at `span` is worth recording: not in the
    /// prelude or the standard library, whose files no one edits.
    fn records(&self, span: Span) -> bool {
        self.recorder.is_some()
            && span.start.source != Source::Prelude
            && !self.std_sources.contains(&span.start.source)
    }

    /// Record what to show at `span`.
    pub(super) fn show_at(&mut self, span: Span, shown: Shown) {
        if self.records(span) {
            self.recorder.as_mut().unwrap().shown.push((span, shown));
        }
    }

    /// Record that the name at `span` refers to `target`.
    pub(super) fn use_at(&mut self, span: Span, target: Target) {
        if self.records(span) {
            self.recorder.as_mut().unwrap().uses.push((span, target));
        }
    }

    /// Record a definition that uses may refer to by `key`.
    pub(super) fn def_at(&mut self, key: DefKey, span: Span) {
        if let Some(r) = &mut self.recorder {
            r.defs.entry(key).or_insert(span);
        }
    }

    /// Record that `span` is a path `type_name::...`.
    pub(super) fn path_at(&mut self, span: Span, type_name: &Id) {
        if self.records(span) {
            let r = self.recorder.as_mut().unwrap();
            r.paths.push((span, type_name.clone()));
        }
    }

    /// Record that the name at `span` follows a `.` after a value of type
    /// `t`.
    pub(super) fn access_at(&mut self, span: Span, t: &Ty) {
        if self.records(span) {
            self.recorder
                .as_mut()
                .unwrap()
                .accesses
                .push((span, t.clone()));
        }
    }

    /// A value's name and type as it is shown: `x: int`, or
    /// `fn add(a: int, b: int) -> int` for a function whose parameter
    /// names are known.
    fn show_value(&self, name: Option<&Id>, t: &Ty, params: Option<&Vec<Id>>) -> String {
        match (name, self.zonk(t), params) {
            (Some(name), Ty::Fn(tys, ret), Some(params)) if params.len() == tys.len() => {
                let short = name.rsplit("::").next().unwrap_or(name);
                let params: Vec<String> = params
                    .iter()
                    .zip(&tys)
                    .map(|(p, t)| match p.as_str() {
                        "self" => "self".to_string(),
                        _ => format!("{p}: {}", self.show(t)),
                    })
                    .collect();
                let ret = match *ret {
                    Ty::Void => String::new(),
                    ret => format!(" -> {}", self.show(&ret)),
                };
                format!("fn {short}({}){ret}", params.join(", "))
            }
            (Some(name), t, _) => format!("{name}: {}", self.show(&t)),
            (None, t, _) => self.show(&t),
        }
    }

    /// A struct or enum as it is declared, by the name it has in its own
    /// module: `struct Pair<A, B>` for `geo::Pair`.
    fn show_type(&self, global: &Id) -> String {
        let name = global.rsplit("::").next().unwrap_or(global);
        let (keyword, params) = match (self.structs.get(global), self.enums.get(global)) {
            (Some(s), _) => ("struct", &s.params),
            (_, Some(e)) => ("enum", &e.params),
            _ => return name.to_string(),
        };
        if params.is_empty() {
            format!("{keyword} {name}")
        } else {
            let params: Vec<String> = params.iter().map(|g| g.declared()).collect();
            format!("{keyword} {name}<{}>", params.join(", "))
        }
    }

    /// Each top-level function's and type's signature, by global name.
    fn signatures(&self) -> HashMap<Id, String> {
        let functions = self.user_fns.iter().filter_map(|name| {
            let b = self.scopes[0].get(name)?;
            let shown = self.show_value(Some(name), &b.ty, self.param_names.get(name));
            Some((name.clone(), shown))
        });
        let types = self
            .structs
            .keys()
            .chain(self.enums.keys())
            .map(|name| (name.clone(), self.show_type(name)));
        functions.chain(types).collect()
    }

    /// The fields (in the order they are declared) and then the methods (by
    /// name) of every type, for completion.
    fn all_members(&self) -> HashMap<Id, Vec<Member>> {
        let mut all: HashMap<Id, Vec<Member>> = HashMap::new();
        for (name, info) in &self.structs {
            let fields = info.fields.iter().map(|(f, t)| Member {
                name: f.clone(),
                kind: MemberKind::Field,
                detail: self.show(t),
                public: !info.private.contains(f),
                source: info.source,
            });
            all.entry(name.clone()).or_default().extend(fields);
        }
        for (type_name, methods) in &self.methods {
            let mut methods: Vec<Member> = methods
                .iter()
                .filter(|(_, m)| m.has_self)
                .map(|(name, m)| Member {
                    name: name.clone(),
                    kind: MemberKind::Method,
                    detail: self.show_value(Some(name), &m.ty, Some(&m.param_names)),
                    public: m.public,
                    source: m.source,
                })
                .collect();
            methods.sort_by(|a, b| a.name.cmp(&b.name));
            all.entry(type_name.clone()).or_default().extend(methods);
        }
        all
    }

    /// The variants and then the associated functions of every type, for
    /// completion after `Type::`.
    fn all_statics(&self) -> HashMap<Id, Vec<Member>> {
        let mut all: HashMap<Id, Vec<Member>> = HashMap::new();
        for (name, info) in &self.enums {
            let variants = info.variants.iter().map(|(v, tys)| {
                let detail = if tys.is_empty() {
                    v.to_string()
                } else {
                    let tys: Vec<String> = tys.iter().map(|t| self.show(t)).collect();
                    format!("{v}({})", tys.join(", "))
                };
                // A variant is as public as its enum, which code that can
                // name the enum can use.
                Member {
                    name: v.clone(),
                    kind: MemberKind::Variant,
                    detail,
                    public: true,
                    source: Source::Prelude,
                }
            });
            all.entry(name.clone()).or_default().extend(variants);
        }
        for (type_name, methods) in &self.methods {
            let mut functions: Vec<Member> = methods
                .iter()
                .filter(|(_, m)| !m.has_self)
                .map(|(name, m)| Member {
                    name: name.clone(),
                    kind: MemberKind::Function,
                    detail: self.show_value(Some(name), &m.ty, Some(&m.param_names)),
                    public: m.public,
                    source: m.source,
                })
                .collect();
            functions.sort_by(|a, b| a.name.cmp(&b.name));
            all.entry(type_name.clone()).or_default().extend(functions);
        }
        all
    }

    /// What has been recorded, with every type solved as far as the
    /// program allows.
    pub(super) fn take_info(&mut self) -> Info {
        let Some(recorder) = self.recorder.take() else {
            return Info::default();
        };
        let hovers = recorder
            .shown
            .iter()
            .map(|(span, shown)| {
                let text = match shown {
                    Shown::Value { name, ty, params } => {
                        self.show_value(name.as_ref(), ty, params.as_ref())
                    }
                    Shown::Type(name) => self.show_type(name),
                };
                (*span, text)
            })
            .collect();
        let definitions = recorder
            .uses
            .iter()
            .filter_map(|(span, target)| {
                let def = match target {
                    Target::At(def) => *def,
                    Target::Key(key) => *recorder.defs.get(key)?,
                };
                Some((*span, def))
            })
            .collect();
        let accesses = recorder
            .accesses
            .iter()
            .filter_map(|(span, t)| {
                let access = match self.zonk(t) {
                    Ty::Named(name, _) => Access::Named(name),
                    Ty::Tuple(items) => Access::Tuple(items.iter().map(|t| self.show(t)).collect()),
                    t => Access::Named(builtin_name(&t)?.into()),
                };
                Some((*span, access))
            })
            .collect();
        Info {
            hovers,
            definitions,
            accesses,
            members: self.all_members(),
            paths: recorder.paths.clone(),
            statics: self.all_statics(),
            std_sources: self.std_sources.clone(),
            signatures: self.signatures(),
        }
    }
}
