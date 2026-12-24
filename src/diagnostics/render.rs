//! Renders diagnostics as text for terminals and snapshot files.

use super::snippet::{Color, Painter, write_excerpts};
use super::{Diagnostic, Severity};
use crate::source::{FileId, SourceMap};

#[derive(Clone, Copy, Debug)]
pub struct RenderOptions {
    pub colors: bool,
}

/// The full report with source excerpts.
pub fn render_report(
    diagnostics: &[Diagnostic],
    source_map: &SourceMap,
    options: RenderOptions,
) -> String {
    let mut output = String::new();
    for (index, diagnostic) in diagnostics.iter().enumerate() {
        // A missing `use` or a `const` that should be `let` is reported at every use. The terminal only shows the first.
        let is_same = |other: &&Diagnostic| {
            other.is_shown_once
                && other.secondary.iter().eq(&diagnostic.secondary)
                && other.message == diagnostic.message
                && other.help == diagnostic.help
                && other.primary.span.file == diagnostic.primary.span.file
        };

        if diagnostics[..index].iter().any(|other| is_same(&other)) {
            continue;
        }

        let mut diagnostic = diagnostic.clone();
        let repeated = diagnostics[index + 1..].iter().filter(is_same).count();
        if repeated > 0 {
            let place = if repeated == 1 { "place" } else { "places" };
            let note = format!("the same at {repeated} more {place} in this file");
            diagnostic.notes.push(note);
        }

        write_report(&mut output, &diagnostic, source_map, options);
    }

    output
}

/// One line per diagnostic: `path:line:column: error[E0201]: message`.
pub fn render_short(diagnostic: &Diagnostic, source_map: &SourceMap) -> String {
    let position = source_map.start_position(diagnostic.primary.span);
    format!(
        "{}:{}:{}: {}[{}]: {}",
        display_path(source_map, diagnostic.primary.span.file),
        position.line + 1,
        position.column + 1,
        severity_word(diagnostic.severity),
        diagnostic.code,
        diagnostic.message
    )
}

pub fn severity_word(severity: Severity) -> &'static str {
    match severity {
        Severity::Error => "error",
        Severity::Warning => "warning",
    }
}

fn write_report(
    output: &mut String,
    diagnostic: &Diagnostic,
    source_map: &SourceMap,
    options: RenderOptions,
) {
    let painter = Painter {
        colors: options.colors,
    };

    let (kind, color) = match diagnostic.severity {
        Severity::Error => ("Error", Color::Red),
        Severity::Warning => ("Warning", Color::Yellow),
    };

    let head = painter.paint(color, &format!("[{}] {kind}:", diagnostic.code));
    output.push_str(&format!("{head} {}\n", diagnostic.message));
    let margin = write_excerpts(output, diagnostic, source_map, painter);
    let bar = painter.paint(Color::Gray, &format!("{} │", " ".repeat(margin)));
    let notes = diagnostic.notes.iter().map(|note| ("Note", note));
    let help = diagnostic.help.iter().map(|help| ("Help", help));
    for (title, text) in notes.chain(help) {
        output.push_str(&format!("{bar}\n"));

        for (index, line) in text.lines().enumerate() {
            let title = if index == 0 {
                painter.paint(Color::Blue, &format!("{title}:"))
            } else {
                " ".repeat(title.len() + 1)
            };

            output.push_str(&format!("{bar} {title} {line}\n"));
        }
    }

    let end = painter.paint(Color::Gray, &format!("{}╯", "─".repeat(margin + 1)));
    output.push_str(&format!("{end}\n"));
}

pub(super) fn display_path(source_map: &SourceMap, file: FileId) -> String {
    source_map.file(file).path.display().to_string()
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::diagnostics::{Label, codes};
    use crate::source::Span;

    fn sample() -> (SourceMap, Diagnostic) {
        let mut source_map = SourceMap::new();
        let file = source_map
            .add_file(
                "main.duck",
                "fn main() {\n    let count: Int = \"three\";\n}\n",
            )
            .unwrap();
        let diagnostic = Diagnostic::error(
            codes::MISMATCHED_TYPES,
            "mismatched types",
            Label::new(Span::new(file, 33, 40), "this is a String"),
        )
        .with_secondary(Span::new(file, 27, 30), "expected because of this")
        .with_help("use `parse_int` to convert the text");
        (source_map, diagnostic)
    }

    #[test]
    fn an_unknown_name_is_shown_once() {
        let (source_map, sample) = sample();
        let file = sample.primary.span.file;
        let unknown = |start| {
            let label = Label::new(Span::new(file, start, start + 2), "not found");
            Diagnostic::error(codes::UNKNOWN_NAME, "cannot find `it`", label)
        };

        let diagnostics = [unknown(0), sample, unknown(16), unknown(20)];
        let report = render_report(&diagnostics, &source_map, RenderOptions { colors: false });
        assert_eq!(report.matches("cannot find `it`").count(), 1, "{report}");

        assert!(
            report.contains("the same at 2 more places in this file"),
            "{report}"
        );
    }

    #[test]
    fn only_what_is_marked_is_shown_once() {
        let (source_map, mut sample) = sample();
        let options = RenderOptions { colors: false };
        let count = |diagnostic: &Diagnostic| {
            let twice = [diagnostic.clone(), diagnostic.clone()];
            let report = render_report(&twice, &source_map, options);
            report.matches("Error: mismatched types").count()
        };

        assert_eq!(count(&sample), 2);
        sample.is_shown_once = true;
        assert_eq!(count(&sample), 1);
    }

    #[test]
    fn short_form_has_one_based_position_and_code() {
        let (source_map, diagnostic) = sample();

        assert_eq!(
            render_short(&diagnostic, &source_map),
            "main.duck:2:22: error[E0201]: mismatched types"
        );
    }

    #[test]
    fn report_without_colors_contains_all_parts() {
        let (source_map, diagnostic) = sample();

        let report = render_report(&[diagnostic], &source_map, RenderOptions { colors: false });

        assert!(
            report.contains("[E0201] Error: mismatched types"),
            "{report}"
        );

        assert!(report.contains("main.duck:2:22"), "{report}");
        assert!(report.contains("this is a String"), "{report}");
        assert!(report.contains("expected because of this"), "{report}");

        assert!(
            report.contains("Help: use `parse_int` to convert the text"),
            "{report}"
        );

        assert!(
            !report.contains('\u{1b}'),
            "no escape codes expected: {report:?}"
        );
    }
}
