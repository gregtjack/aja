//! Converting between where the front end says things are (a line and a
//! column, both counted from 1, the column in characters) and where an
//! editor does (a line counted from 0, and a column in UTF-16 code units,
//! the protocol's default).

use aja_frontend::ast::{Location, Source, Span};
use lsp_types::{Position, Range};

/// The `line`th line of `text`, counting from 0, without its newline.
fn line(text: &str, line: u32) -> &str {
    text.split('\n').nth(line as usize).unwrap_or("")
}

/// The editor's position for the 1-based `line` and character `col`.
pub fn position(text: &str, line_no: u32, col: u32) -> Position {
    let line_no = line_no.max(1) - 1;
    let character = line(text, line_no)
        .chars()
        .take(col.max(1) as usize - 1)
        .map(char::len_utf16)
        .sum::<usize>();
    Position::new(line_no, character as u32)
}

/// The editor's range for `span`, whose text is `text`.
pub fn range(text: &str, span: Span) -> Range {
    Range::new(
        position(text, span.start.line, span.start.col),
        position(text, span.end.line, span.end.col),
    )
}

/// The front end's location for the editor's `pos` in `text`, in `source`.
/// Only its line and column are meaningful.
pub fn location(text: &str, pos: Position, source: Source) -> Location {
    let mut units = 0;
    let mut col = 1;
    for c in line(text, pos.line).chars() {
        if units >= pos.character as usize {
            break;
        }
        units += c.len_utf16();
        col += 1;
    }
    Location {
        line: pos.line + 1,
        col,
        pos: 0,
        source,
    }
}

/// The byte offset in `text` of the editor's `pos`, or the end of `text`
/// if it is past it.
pub fn offset(text: &str, pos: Position) -> usize {
    let mut start = 0;
    for _ in 0..pos.line {
        match text[start..].find('\n') {
            Some(i) => start += i + 1,
            None => return text.len(),
        }
    }
    let mut units = 0;
    for (i, c) in text[start..].char_indices() {
        if units >= pos.character as usize || c == '\n' {
            return start + i;
        }
        units += c.len_utf16();
    }
    text.len()
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn columns_are_counted_in_utf16_units() {
        let text = "let a = 1;\nlet é😀x = 2;\n";
        // `x` is the 7th character of the second line: after `let `, `é`
        // (one unit), and `😀` (two).
        assert_eq!(position(text, 2, 7), Position::new(1, 7));
        let at = location(text, Position::new(1, 7), Source::MAIN);
        assert_eq!((at.line, at.col), (2, 7));
        assert_eq!(&text[offset(text, Position::new(1, 7))..][..1], "x");
    }

    #[test]
    fn positions_past_the_end_are_clamped() {
        let text = "ab\ncd";
        assert_eq!(offset(text, Position::new(0, 10)), 2);
        assert_eq!(offset(text, Position::new(5, 0)), text.len());
    }
}
