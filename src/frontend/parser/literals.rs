//! Values of literal tokens: escapes, integer ranges and format string interpolations.

use super::Parser;
use super::expected::Expected;
use crate::diagnostics::codes::{INVALID_LITERAL, UNEXPECTED_TOKEN, UNTERMINATED};
use crate::diagnostics::{Diagnostic, Edit, Fix, Label, Severity};
use crate::frontend::ast::{Expr, ExprKind, FormatPart};
use crate::frontend::lexer::{Lexer, escape_len};
use crate::frontend::token::{Token, TokenKind};

impl<'src> Parser<'src> {
    /// `255`, `1_000`, `0xff` or `0b1010`.
    pub(super) fn int_value(&mut self, token: Token) -> u64 {
        let text = self.text(token);
        let (digits, radix) = match text.get(..2) {
            Some("0x") => (&text[2..], 16),
            Some("0b") => (&text[2..], 2),
            Some("0o") => (&text[2..], 8),
            _ => (text, 10),
        };

        let is_well_placed =
            !digits.starts_with('_') && !digits.ends_with('_') && !digits.contains("__");
        let cleaned = digits.replace('_', "");
        let all_digits = !cleaned.is_empty() && cleaned.chars().all(|digit| digit.is_digit(radix));
        if !is_well_placed || !all_digits {
            self.error_at(
                INVALID_LITERAL,
                token.span,
                "this is not a number; write digits, `0x...`, `0b...` or `0o...`, with `_` only between digits",
            );

            return 0;
        }

        u64::from_str_radix(&cleaned, radix).unwrap_or_else(|_| {
            self.error_at(
                INVALID_LITERAL,
                token.span,
                "this integer does not fit into 64 bits",
            );

            0
        })
    }

    pub(super) fn string_value(&mut self, token: Token) -> String {
        let terminated = matches!(token.kind, TokenKind::String { terminated: true });
        let (content, start) = self.literal_content(token, 1, terminated, "string");
        self.unescape(content, start)
    }

    pub(super) fn char_value(&mut self, token: Token) -> char {
        let terminated = matches!(token.kind, TokenKind::Char { terminated: true });
        let (content, content_start) =
            self.literal_content(token, 1, terminated, "character literal");
        let value = self.unescape(content, content_start);
        let mut characters = value.chars();
        if let (Some(character), None) = (characters.next(), characters.next()) {
            return character;
        }

        if terminated {
            let message = "a character literal must contain exactly one character";
            let label = Label::new(token.span, format!("this has {}", value.chars().count()));
            let text = format!("\"{}\"", content.replace('"', "\\\""));
            self.report(
                Diagnostic::error(INVALID_LITERAL, message, label)
                    .with_help("a text is written in `\"`")
                    .with_fix(Fix::new(
                        "Write it as a text",
                        Edit::replace(token.span, text),
                    )),
            );
        }

        '\0'
    }

    /// The text between the quotes and its offset. Reports an unterminated literal.
    fn literal_content(
        &mut self,
        token: Token,
        prefix_length: usize,
        terminated: bool,
        what: &str,
    ) -> (&'src str, usize) {
        let start = token.span.start as usize + prefix_length;
        let end = token.span.end as usize - usize::from(terminated);

        if !terminated {
            let opening = self.span(token.span.start as usize, start);
            self.error_at(
                UNTERMINATED,
                opening,
                format!("this {what} is never closed"),
            );
        }

        (&self.lexer.source[start..end.max(start)], start)
    }

    /// Resolves escapes in `raw`, which starts at byte `raw_start` of the file.
    fn unescape(&mut self, raw: &str, raw_start: usize) -> String {
        let mut value = String::with_capacity(raw.len());
        let mut characters = raw.char_indices();
        while let Some((index, character)) = characters.next() {
            if character != '\\' {
                value.push(character);
                continue;
            }

            let Some((_, escaped)) = characters.next() else {
                break;
            };

            let resolved = match escaped {
                '0' => '\0',
                'n' => '\n',
                't' => '\t',
                'r' => '\r',
                '\\' | '"' | '\'' | '{' | '}' => escaped,
                'u' => {
                    let start = raw_start + index;
                    let number = raw[index + 2..]
                        .strip_prefix('{')
                        .and_then(|rest| rest.split_once('}'))
                        .filter(|(digits, _)| !digits.is_empty());
                    let Some((digits, _)) = number else {
                        self.error_at(
                            INVALID_LITERAL,
                            self.span(start, start + 2),
                            "`\\u` needs the number of a character in braces, e.g. `\\u{1f986}`",
                        );

                        continue;
                    };

                    let len = "\\u{}".len() + digits.len();
                    while characters.offset() < index + len && characters.next().is_some() {}

                    let is_hexadecimal = digits.bytes().all(|digit| digit.is_ascii_hexdigit());
                    let code = u32::from_str_radix(digits, 16).ok();
                    match code.filter(|_| is_hexadecimal).and_then(char::from_u32) {
                        Some(character) => character,
                        None => {
                            self.error_at(
                                INVALID_LITERAL,
                                self.span(start, start + len),
                                format!("no character has the hexadecimal number `{digits}`"),
                            );

                            char::REPLACEMENT_CHARACTER
                        }
                    }
                }
                _ => {
                    let start = raw_start + index;
                    let span = self.span(start, start + 1 + escaped.len_utf8());
                    self.error_at(
                        INVALID_LITERAL,
                        span,
                        format!("unknown escape sequence `\\{escaped}`"),
                    );

                    escaped
                }
            };

            value.push(resolved);
        }

        value
    }

    pub(super) fn format_string_parts(&mut self, token: Token) -> Vec<FormatPart> {
        let terminated = matches!(token.kind, TokenKind::FormatString { terminated: true });
        let (content, content_start) = self.literal_content(token, 2, terminated, "format string");
        let diagnostics_before = self.diagnostics.len();
        let content_end = content_start + content.len();
        let mut parts = Vec::new();
        let mut text_start = content_start;
        let mut position = content_start;
        while position < content_end {
            match self.lexer.source.as_bytes()[position] {
                b'\\' => position += escape_len(&self.lexer.source[position..content_end]),
                b'{' => {
                    self.push_format_text(&mut parts, text_start, position);
                    let (expr, after) = self.parse_interpolation(position, content_end);
                    parts.push(FormatPart::Expr(expr));
                    position = after;
                    text_start = after;
                }
                _ => position += 1,
            }
        }

        self.push_format_text(
            &mut parts,
            text_start,
            content_end.min(position.max(text_start)),
        );

        if !terminated {
            // The literal is already reported, so errors inside its interpolations are noise.
            self.diagnostics.truncate(diagnostics_before);
        }

        parts
    }

    fn push_format_text(&mut self, parts: &mut Vec<FormatPart>, start: usize, end: usize) {
        if start >= end {
            return;
        }

        let raw = &self.lexer.source[start..end];
        let text = self.unescape(raw, start);
        parts.push(FormatPart::Text {
            text,
            span: self.span(start, end),
        });
    }

    /// Parses `{ expr }`, whose `{` is at `open`, in a format string or in markup that ends at `limit`.
    /// Returns the expression and the offset after the `}`.
    pub(super) fn parse_interpolation(&mut self, open: usize, limit: usize) -> (Expr, usize) {
        let lexer = Lexer::with_range(self.lexer.source, self.lexer.file, open + 1, limit);
        let mut inner = Parser::new(lexer, &mut *self.symbols);
        inner.depth = self.depth;
        inner.open_elements = std::mem::take(&mut self.open_elements);

        let expr = if inner.is_at(TokenKind::CloseBrace) {
            let span = inner.span(open + 1, inner.current.span.start as usize);
            inner.error_at(UNEXPECTED_TOKEN, span, "expected an expression inside `{}`");

            Expr {
                kind: ExprKind::Error,
                span,
            }
        } else {
            inner.parse_expr()
        };

        if !inner.is_at(TokenKind::CloseBrace) {
            inner.error_expected(Expected::Token(TokenKind::CloseBrace));
        }

        let close = inner.is_at(TokenKind::CloseBrace).then_some(inner.current);
        let is_too_deep = inner.is_too_deep;
        let mut diagnostics = inner.diagnostics;
        self.open_elements = inner.open_elements;

        let after = match close {
            Some(close) => close.span.end as usize,
            None if is_too_deep => limit,
            None => {
                // The parser got lost, so only its first error is reliable.
                let first_error = diagnostics
                    .iter()
                    .position(|diagnostic| diagnostic.severity == Severity::Error);
                diagnostics.truncate(first_error.map_or(0, |index| index + 1));

                let after = self.lexer.find_closing_brace(open, limit);
                if after.is_none() {
                    diagnostics.clear();
                    let span = self.span(open, open + 1);
                    self.error_at(UNTERMINATED, span, "this `{` is never closed");
                }

                after.unwrap_or(limit)
            }
        };

        for diagnostic in diagnostics {
            self.report(diagnostic);
        }

        if is_too_deep {
            self.give_up();
        }

        (expr, after)
    }
}
