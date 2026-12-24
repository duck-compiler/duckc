//! Renders the source lines of a diagnostic with their labels.

use super::render::display_path;
use super::{Diagnostic, Label};
use crate::source::{FileId, SourceFile, SourceMap};

const TAB_REPLACEMENT: &str = "    ";

#[derive(Clone, Copy, Debug)]
pub(super) enum Color {
    Red,
    Yellow,
    Blue,
    Gray,
}

#[derive(Clone, Copy, Debug)]
pub(super) struct Painter {
    pub colors: bool,
}

impl Painter {
    pub(super) fn paint(self, color: Color, text: &str) -> String {
        if !self.colors {
            return text.to_string();
        }

        let code = match color {
            Color::Red => "31",
            Color::Yellow => "33",
            Color::Blue => "34",
            Color::Gray => "90",
        };

        format!("\u{1b}[{code}m{text}\u{1b}[0m")
    }
}

/// A label on one line, in terminal columns. A multi-line label marks the rest of its first line.
struct Mark<'diagnostic> {
    start: usize,
    end: usize,
    message: &'diagnostic str,
    color: Color,
}

impl Mark<'_> {
    /// The column of the connector to the message.
    fn middle(&self) -> usize {
        (self.start + self.end - 1) / 2
    }
}

struct MarkedLine<'diagnostic> {
    /// Zero-based.
    number: u32,
    marks: Vec<Mark<'diagnostic>>,
}

/// Returns the width of the line number gutter.
pub(super) fn write_excerpts(
    output: &mut String,
    diagnostic: &Diagnostic,
    source_map: &SourceMap,
    painter: Painter,
) -> usize {
    let mut files: Vec<FileId> = Vec::new();
    for label in std::iter::once(&diagnostic.primary).chain(&diagnostic.secondary) {
        if !files.contains(&label.span.file) {
            files.push(label.span.file);
        }
    }

    let excerpts: Vec<_> = files
        .iter()
        .map(|file| {
            (
                *file,
                marked_lines(diagnostic, *file, source_map.file(*file)),
            )
        })
        .collect();
    let numbers = excerpts.iter().flat_map(|(_, lines)| lines);
    let highest = numbers.map(|line| line.number + 1).max().unwrap_or(1);
    let margin = highest.to_string().len() + 1;
    let gray = |text: &str| painter.paint(Color::Gray, text);
    let indent = " ".repeat(margin);
    for (index, (file, lines)) in excerpts.iter().enumerate() {
        let of_file = |label: &&Label| label.span.file == *file;
        let first = std::iter::once(&diagnostic.primary)
            .chain(&diagnostic.secondary)
            .find(of_file)
            .unwrap_or(&diagnostic.primary);
        let position = source_map.start_position(first.span);
        let place = format!(
            "{}:{}:{}",
            display_path(source_map, *file),
            position.line + 1,
            position.column + 1
        );

        let corner = if index == 0 { "╭" } else { "├" };
        output.push_str(&format!(
            "{indent} {} {place} {}\n",
            gray(&format!("{corner}─[")),
            gray("]")
        ));

        output.push_str(&format!("{indent} {}\n", gray("│")));
        let mut previous = None;
        for line in lines {
            if previous.is_some_and(|previous| previous + 1 < line.number) {
                output.push_str(&format!("{indent} {}\n", gray("┆")));
            }

            previous = Some(line.number);
            let text =
                line_text(source_map.file(*file), line.number).replace('\t', TAB_REPLACEMENT);
            let number = gray(&format!("{:>margin$} │", line.number + 1));
            output.push_str(format!("{number} {text}").trim_end());
            output.push('\n');

            for row in mark_rows(&line.marks, painter) {
                output.push_str(&format!("{indent} {} {row}\n", gray("·")));
            }
        }
    }

    margin
}

fn marked_lines<'diagnostic>(
    diagnostic: &'diagnostic Diagnostic,
    file: FileId,
    source: &SourceFile,
) -> Vec<MarkedLine<'diagnostic>> {
    let primary = std::iter::once((&diagnostic.primary, Color::Red));
    let secondary = diagnostic
        .secondary
        .iter()
        .map(|label| (label, Color::Blue));
    let mut lines: Vec<MarkedLine<'_>> = Vec::new();
    for (label, color) in primary.chain(secondary) {
        if label.span.file != file {
            continue;
        }

        let start = source.line_index.line_column(label.span.start);
        let end = source.line_index.line_column(label.span.end);
        let text = line_text(source, start.line);
        let last = if end.line == start.line {
            end.column as usize
        } else {
            text.len()
        };

        let first = (start.column as usize).min(text.len());
        let before = width(&text[..first]);
        let marked = width(&text[first..last.clamp(first, text.len())]);
        let mark = Mark {
            start: before,
            end: before + marked.max(1),
            message: &label.message,
            color,
        };

        match lines.iter_mut().find(|line| line.number == start.line) {
            Some(line) => line.marks.push(mark),
            None => lines.push(MarkedLine {
                number: start.line,
                marks: vec![mark],
            }),
        }
    }

    lines.sort_by_key(|line| line.number);

    for line in &mut lines {
        line.marks.sort_by_key(|mark| (mark.middle(), mark.start));
    }

    lines
}

fn line_text(source: &SourceFile, line: u32) -> &str {
    source.text.lines().nth(line as usize).unwrap_or("")
}

/// The rows below a source line: the underlines, then one row per message, rightmost first.
fn mark_rows(marks: &[Mark<'_>], painter: Painter) -> Vec<String> {
    let mut underline = Row::default();
    let mut longest_first: Vec<&Mark<'_>> = marks.iter().collect();
    longest_first.sort_by_key(|mark| std::cmp::Reverse(mark.end - mark.start));

    for mark in longest_first {
        for column in mark.start..mark.end {
            underline.put(column, '─', mark.color);
        }
    }

    for mark in marks.iter().filter(|mark| !mark.message.is_empty()) {
        underline.put(mark.middle(), '┬', mark.color);
    }

    let mut rows = vec![underline.text(painter)];
    for (index, mark) in marks.iter().enumerate().rev() {
        for (line, message) in mark.message.lines().enumerate() {
            let mut row = Row::default();
            for open in &marks[..index] {
                if !open.message.is_empty() {
                    row.put(open.middle(), '│', open.color);
                }
            }

            let is_first = line == 0;
            row.put(mark.middle(), if is_first { '╰' } else { ' ' }, mark.color);

            row.put(
                mark.middle() + 1,
                if is_first { '─' } else { ' ' },
                mark.color,
            );

            rows.push(format!("{} {message}", row.text(painter)));
        }
    }

    rows
}

/// One terminal line that is assembled piece by piece.
#[derive(Default)]
struct Row {
    cells: Vec<Option<(char, Color)>>,
}

impl Row {
    fn put(&mut self, column: usize, symbol: char, color: Color) {
        if self.cells.len() <= column {
            self.cells.resize(column + 1, None);
        }

        self.cells[column] = Some((symbol, color));
    }

    fn text(&self, painter: Painter) -> String {
        self.cells
            .iter()
            .map(|cell| match cell {
                Some((symbol, color)) => painter.paint(*color, &symbol.to_string()),
                None => " ".to_string(),
            })
            .collect()
    }
}

/// The number of terminal columns of `text`.
fn width(text: &str) -> usize {
    text.chars()
        .map(|character| match u32::from(character) {
            0x09 => TAB_REPLACEMENT.len(),
            // Combining characters, which take no column.
            0x300..=0x36f | 0x200b..=0x200f | 0xfe00..=0xfe0f => 0,
            // East Asian wide characters and most emoji.
            0x1100..=0x115f
            | 0x2e80..=0xa4cf
            | 0xac00..=0xd7a3
            | 0xf900..=0xfaff
            | 0xfe30..=0xfe6f
            | 0xff00..=0xff60
            | 0x1f300..=0x1f64f
            | 0x1f680..=0x1f6ff
            | 0x1f900..=0x1f9ff
            | 0x20000..=0x3fffd => 2,
            _ => 1,
        })
        .sum()
}

#[cfg(test)]
mod tests {
    use crate::diagnostics::render::{RenderOptions, render_report};
    use crate::diagnostics::{Diagnostic, Label, codes};
    use crate::source::{SourceMap, Span};

    #[test]
    fn labels_on_one_line_hang_below_each_other() {
        let mut source_map = SourceMap::new();
        let text = "fn main() {\n\tlet größe: Int = \"drei\";\n\n\n}\n";
        let file = source_map.add_file("main.duck", text).unwrap();
        let place = |part: &str| {
            let start = text.find(part).unwrap();
            Span::new(file, start as u32, (start + part.len()) as u32)
        };

        let label = Label::new(place("\"drei\""), "this is a String");
        let diagnostic = Diagnostic::error(codes::MISMATCHED_TYPES, "mismatched types", label)
            .with_secondary(place("Int"), "expected because of this")
            .with_secondary(
                Span::new(file, text.len() as u32 - 2, text.len() as u32),
                "the end",
            );

        let report = render_report(&[diagnostic], &source_map, RenderOptions { colors: false });

        let expected = "\
[E0201] Error: mismatched types
   ╭─[ main.duck:2:21 ]
   │
 2 │     let größe: Int = \"drei\";
   ·                ─┬─   ──┬───
   ·                 │      ╰─ this is a String
   ·                 ╰─ expected because of this
   ┆
 5 │ }
   · ┬
   · ╰─ the end
───╯
";
        assert_eq!(report, expected, "\n{report}");
    }
}
