//! A file's outline: its functions, tests, types, and methods.

use aja_frontend::{
    ast::{test_of, Definition, Source, Span},
    lexer::tokenize_source,
    parse::Parser,
};
use lsp_types::{DocumentSymbol, SymbolKind};

use crate::text::range;

/// The definitions in `text`, or none if it can't be parsed.
pub fn outline(text: &str) -> Vec<DocumentSymbol> {
    let Ok(tokens) = tokenize_source(text, Source::MAIN) else {
        return Vec::new();
    };
    let Ok(program) = Parser::new(tokens.into_iter()).parse() else {
        return Vec::new();
    };
    let symbol = |name: String, kind, detail: Option<String>, span: Span, children| {
        #[allow(deprecated)]
        DocumentSymbol {
            name,
            detail,
            kind,
            tags: None,
            deprecated: None,
            range: range(text, span),
            selection_range: range(text, span),
            children,
        }
    };
    program
        .definitions
        .iter()
        .map(|def| match def {
            Definition::Function {
                name, name_span, ..
            } => match test_of(name) {
                Some((_, test)) => symbol(
                    format!("test \"{test}\""),
                    SymbolKind::EVENT,
                    None,
                    *name_span,
                    None,
                ),
                None => symbol(
                    name.to_string(),
                    SymbolKind::FUNCTION,
                    None,
                    *name_span,
                    None,
                ),
            },
            Definition::Const {
                name, name_span, t, ..
            } => symbol(
                name.to_string(),
                SymbolKind::CONSTANT,
                t.as_ref().map(|t| t.to_string()),
                *name_span,
                None,
            ),
            Definition::Struct {
                name,
                name_span,
                fields,
                ..
            } => {
                let fields = fields
                    .iter()
                    .map(|f| {
                        let detail = Some(f.t.to_string());
                        symbol(f.name.to_string(), SymbolKind::FIELD, detail, f.span, None)
                    })
                    .collect();
                symbol(
                    name.to_string(),
                    SymbolKind::STRUCT,
                    None,
                    *name_span,
                    Some(fields),
                )
            }
            Definition::Enum {
                name,
                name_span,
                variants,
                ..
            } => {
                let variants = variants
                    .iter()
                    .map(|v| {
                        symbol(
                            v.name.to_string(),
                            SymbolKind::ENUM_MEMBER,
                            None,
                            v.span,
                            None,
                        )
                    })
                    .collect();
                symbol(
                    name.to_string(),
                    SymbolKind::ENUM,
                    None,
                    *name_span,
                    Some(variants),
                )
            }
            Definition::Trait {
                name,
                name_span,
                methods,
                ..
            } => {
                let children = methods
                    .iter()
                    .map(|m| {
                        let m = &m.method;
                        let kind = if m.has_self {
                            SymbolKind::METHOD
                        } else {
                            SymbolKind::FUNCTION
                        };
                        symbol(m.name.to_string(), kind, None, m.name_span, None)
                    })
                    .collect();
                symbol(
                    name.to_string(),
                    SymbolKind::INTERFACE,
                    None,
                    *name_span,
                    Some(children),
                )
            }
            Definition::Impl {
                trait_,
                target,
                methods,
                ..
            } => {
                let children: Vec<DocumentSymbol> = methods
                    .iter()
                    .map(|m| {
                        let kind = if m.has_self {
                            SymbolKind::METHOD
                        } else {
                            SymbolKind::FUNCTION
                        };
                        symbol(m.name.to_string(), kind, None, m.name_span, None)
                    })
                    .collect();
                // An impl has no name of its own to point at, so it spans
                // its methods' names.
                let span = match (methods.first(), methods.last()) {
                    (Some(first), Some(last)) => first.name_span.to(last.name_span),
                    _ => target_span(target).unwrap_or_else(empty_span),
                };
                let title = match trait_ {
                    Some(t) => format!("impl {t} for {target}"),
                    None => format!("impl {target}"),
                };
                symbol(title, SymbolKind::NAMESPACE, None, span, Some(children))
            }
        })
        .collect()
}

fn target_span(t: &aja_frontend::ast::types::Type) -> Option<Span> {
    match t {
        aja_frontend::ast::types::Type::Named(_, _, span) => Some(*span),
        _ => None,
    }
}

fn empty_span() -> Span {
    let at = aja_frontend::ast::Location::new(0, 1, 1);
    Span::new(at, at)
}
