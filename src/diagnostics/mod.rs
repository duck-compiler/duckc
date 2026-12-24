//! Diagnostics as plain data. Phases return them; the CLI and the language server show them (see [`render`]).
//! Fixes are text edits. Editors offer them as quick fixes.

pub mod codes;
pub mod render;
mod snippet;
pub(crate) mod spelling;

pub use codes::DiagnosticCode;

use crate::source::Span;

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub enum Severity {
    Error,
    Warning,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Label {
    pub span: Span,
    pub message: String,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Diagnostic {
    pub severity: Severity,
    pub code: DiagnosticCode,
    pub message: String,
    /// Its span decides the line of a test annotation.
    pub primary: Label,
    pub secondary: Vec<Label>,
    pub notes: Vec<String>,
    pub help: Option<String>,
    /// Alternatives, each of which solves the problem.
    pub fixes: Vec<Fix>,
    /// For mistakes that usually repeat throughout a file. The terminal shows the first one and counts the others.
    pub is_shown_once: bool,
}

impl Diagnostic {
    pub fn error(code: DiagnosticCode, message: impl Into<String>, primary: Label) -> Self {
        Self::new(Severity::Error, code, message, primary)
    }

    pub fn warning(code: DiagnosticCode, message: impl Into<String>, primary: Label) -> Self {
        Self::new(Severity::Warning, code, message, primary)
    }

    /// Style warnings, such as an unused variable. Most tests ignore them.
    pub fn is_lint(&self) -> bool {
        self.code.is_lint
    }

    fn new(
        severity: Severity,
        code: DiagnosticCode,
        message: impl Into<String>,
        primary: Label,
    ) -> Self {
        Self {
            severity,
            code,
            message: message.into(),
            primary,
            secondary: Vec::new(),
            notes: Vec::new(),
            help: None,
            fixes: Vec::new(),
            is_shown_once: matches!(code, codes::UNKNOWN_NAME | codes::MUTABLE_ACCESS_REQUIRED),
        }
    }

    pub fn with_secondary(mut self, span: Span, message: impl Into<String>) -> Self {
        self.secondary.push(Label::new(span, message));
        self
    }

    pub fn with_note(mut self, note: impl Into<String>) -> Self {
        self.notes.push(note.into());
        self
    }

    pub fn with_help(mut self, help: impl Into<String>) -> Self {
        self.help = Some(help.into());
        self
    }

    /// Suggests the name that `written` was probably meant to be.
    pub fn with_correction(self, written: Span, name: &str) -> Self {
        self.with_help(format!("did you mean `{name}`?"))
            .with_fix(Fix::new(
                format!("Write `{name}`"),
                Edit::replace(written, name),
            ))
    }

    pub fn with_fix(self, fix: Fix) -> Self {
        self.with_fixes([fix])
    }

    pub fn with_fixes(mut self, fixes: impl IntoIterator<Item = Fix>) -> Self {
        self.fixes.extend(fixes);
        self
    }
}

impl Label {
    pub fn new(span: Span, message: impl Into<String>) -> Self {
        Self {
            span,
            message: message.into(),
        }
    }
}

/// One way to solve a problem. All edits belong together.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Fix {
    /// An instruction: "Remove `mut`".
    pub title: String,
    pub edits: Vec<Edit>,
}

impl Fix {
    pub fn new(title: impl Into<String>, edit: Edit) -> Self {
        Self {
            title: title.into(),
            edits: vec![edit],
        }
    }
}

/// Replaces the text at `span`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Edit {
    pub span: Span,
    /// Additional lines have no indentation. [`Edit::indented`] adds it.
    pub replacement: String,
}

impl Edit {
    pub fn replace(span: Span, replacement: impl Into<String>) -> Self {
        Self {
            span,
            replacement: replacement.into(),
        }
    }

    pub fn remove(span: Span) -> Self {
        Self::replace(span, "")
    }

    pub fn insert_before(span: Span, text: impl Into<String>) -> Self {
        Self::replace(Span::empty_at(span.file, span.start), text)
    }

    /// The replacement, indented like the line it starts in.
    pub fn indented(&self, source: &str) -> String {
        let before = &source[..self.span.start as usize];
        let line = &before[before.rfind('\n').map_or(0, |index| index + 1)..];
        let indentation = &line[..line.len() - line.trim_start_matches([' ', '\t']).len()];
        let last = self.replacement.matches('\n').count();
        let mut text = String::new();
        for (index, line) in self.replacement.split('\n').enumerate() {
            if index > 0 {
                text.push('\n');

                // The code after the edit follows the last line break.
                if !line.is_empty() || index == last {
                    text.push_str(indentation);
                }
            }

            text.push_str(line);
        }

        text
    }
}

/// Applies edits to one source text. If edits overlap, only the first is applied.
pub fn apply_edits<'edits>(source: &str, edits: impl IntoIterator<Item = &'edits Edit>) -> String {
    let mut edits: Vec<&Edit> = edits.into_iter().collect();
    edits.sort_by_key(|edit| (edit.span.start, edit.span.end));
    edits.dedup();
    let mut result = String::with_capacity(source.len());
    let mut position = 0;
    for edit in edits {
        let range = edit.span.byte_range();
        if range.start < position {
            continue;
        }

        result.push_str(&source[position..range.start]);
        result.push_str(&edit.indented(source));
        position = range.end;
    }

    result.push_str(&source[position..]);
    result
}

pub(crate) fn has_errors(diagnostics: &[Diagnostic]) -> bool {
    diagnostics
        .iter()
        .any(|diagnostic| diagnostic.severity == Severity::Error)
}

/// The plural ending: `1 argument`, `2 arguments`.
pub(crate) fn plural(count: usize) -> &'static str {
    if count == 1 { "" } else { "s" }
}

/// `` `a`, `b` ``
pub(crate) fn quoted_list<Item: std::fmt::Display>(
    items: impl IntoIterator<Item = Item>,
) -> String {
    let quoted: Vec<String> = items.into_iter().map(|item| format!("`{item}`")).collect();
    quoted.join(", ")
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::collections::TypedIndex;
    use crate::source::FileId;

    fn span(start: u32, end: u32) -> Span {
        Span::new(FileId::from_index(0), start, end)
    }

    #[test]
    fn edits_apply_in_any_order_and_only_once() {
        let edits = [
            Edit::replace(span(6, 9), "X"),
            Edit::remove(span(0, 2)),
            Edit::remove(span(0, 2)),
            Edit::replace(span(1, 4), "overlaps"),
        ];

        assert_eq!(apply_edits("abcdefghij", &edits), "cdefXj");
    }

    #[test]
    fn further_lines_get_the_indentation_of_the_first() {
        let source = "a\n    b\n";
        let edit = Edit::insert_before(span(6, 7), "one\n\ntwo\n");
        assert_eq!(
            apply_edits(source, [&edit]),
            "a\n    one\n\n    two\n    b\n"
        );
    }
}
