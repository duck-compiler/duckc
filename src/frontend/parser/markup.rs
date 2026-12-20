//! Markup (ADR 0006), scanned from the source text, because text between tags has no Duck tokens.
//! Every `{ ... }` in children and attribute values is a Duck expression, which can contain markup again.

use super::Parser;
use crate::diagnostics::codes::{MISMATCHED_CLOSING_TAG, UNEXPECTED_TOKEN, UNTERMINATED};
use crate::diagnostics::{Diagnostic, Label};
use crate::frontend::ast::{
    Ident, MarkupAttribute, MarkupAttributeValue, MarkupElement, MarkupNode, StringLiteral,
};
use crate::source::Symbol;

/// Elements without a closing tag in HTML.
const VOID_ELEMENTS: &[&str] = &[
    "area", "base", "br", "col", "embed", "hr", "img", "input", "link", "meta", "source", "track",
    "wbr",
];

impl<'src> Parser<'src> {
    /// Parses the element, fragment or declaration at the current `<` and continues lexing after it.
    pub(super) fn parse_markup(&mut self) -> MarkupNode {
        let mut position = self.current.span.start as usize;
        let errors_before = self.error_count;
        let node = self.markup_tag(&mut position);

        let has_errors = self.error_count > errors_before;
        if has_errors
            && !self.open_elements.is_empty()
            && self.markup_rest(position).starts_with("</")
        {
            // The tag closes an element outside of the braces around this markup, so the code in the braces ends here.
            position = self.lexer.end;
        }

        self.jump_to(position);
        node
    }

    /// Parses the tag at `position` with its children.
    fn markup_tag(&mut self, position: &mut usize) -> MarkupNode {
        let start = *position;
        let rest = self.markup_rest(start);
        if let Some(declaration) = rest.strip_prefix("<!") {
            let terminator = if declaration.starts_with("--") {
                "-->"
            } else {
                ">"
            };

            let end = declaration
                .find(terminator)
                .map(|found| start + 2 + found + terminator.len());
            let end = end.unwrap_or_else(|| {
                let span = self.span(start, start + 2);
                self.error_at(UNTERMINATED, span, "this declaration is never closed");
                self.lexer.end
            });

            *position = end;

            return MarkupNode::Declaration {
                text: self.lexer.source[start..end].to_owned(),
                span: self.span(start, end),
            };
        }

        if rest.starts_with("<>") {
            *position = start + 2;
            self.open_elements.push(Symbol::EMPTY);
            let children = self.markup_children(position);
            self.open_elements.pop();
            self.markup_closing_tag(position, None, start);

            return MarkupNode::Fragment {
                children,
                span: self.span(start, *position),
            };
        }

        let name = self.markup_name(start + 1);
        *position = name.span.end as usize;
        if self.symbols.text(name.name).ends_with("::") {
            let span = self.span(*position - 2, *position);
            self.error_at(UNEXPECTED_TOKEN, span, "expected a name after `::`");
        }

        let attributes = self.markup_attributes(position);
        let rest = self.markup_rest(*position);
        let self_closing = rest.starts_with("/>");
        if self_closing {
            *position += 2;
        } else if rest.starts_with('>') {
            *position += 1;
        } else {
            let span = self.span(start, start + 1);
            self.error_at(UNTERMINATED, span, "this tag is never closed with `>`");
            *position = self.lexer.end;
        }

        let mut element = MarkupElement {
            name,
            attributes,
            children: Vec::new(),
            self_closing,
            closing_name: None,
            span: self.span(start, *position),
        };

        let name = self.symbols.text(element.name.name).to_ascii_lowercase();
        let is_void = !element.is_component(self.symbols) && VOID_ELEMENTS.contains(&name.as_str());
        if self_closing || is_void || *position >= self.lexer.end {
            return MarkupNode::Element(element);
        }

        let first_error = self.diagnostics.len();
        self.open_elements.push(element.name.name);

        element.children = if element.has_raw_text(self.symbols) {
            self.markup_raw_text(position, &name)
        } else {
            self.markup_children(position)
        };

        self.open_elements.pop();

        if !self.markup_rest(*position).starts_with("</") && !self.is_too_deep {
            // The element swallowed the code after it, so errors in there are noise.
            self.diagnostics.truncate(first_error);
        }

        element.closing_name = self.markup_closing_tag(position, Some(&element.name), start);
        element.span = self.span(start, *position);
        MarkupNode::Element(element)
    }

    /// Children up to the next `</`.
    fn markup_children(&mut self, position: &mut usize) -> Vec<MarkupNode> {
        let limit = self.lexer.end;
        let mut children = Vec::new();
        let mut text = String::new();
        let mut text_start = *position;
        self.enter(self.span(*position, *position));
        while *position < limit && !self.is_too_deep {
            let rest = self.markup_rest(*position);
            if rest.starts_with("</") {
                break;
            }

            if rest.starts_with("//") && self.starts_line(*position) {
                // A line comment, which is not part of the page.
                self.flush_markup_text(&mut children, &mut text, text_start, *position);
                *position += rest.find('\n').unwrap_or(rest.len());
                text_start = *position;
                continue;
            }

            let is_interpolation = rest.starts_with('{');
            let is_tag = starts_tag(rest);
            if !is_interpolation && !is_tag {
                if rest.starts_with("\\{") {
                    text.push('{');
                    *position += 2;
                } else {
                    let character = rest.chars().next().unwrap_or(' ');
                    text.push(character);
                    *position += character.len_utf8();
                }

                continue;
            }

            self.flush_markup_text(&mut children, &mut text, text_start, *position);

            if is_interpolation {
                let (expr, after) = self.parse_interpolation(*position, limit);
                children.push(MarkupNode::Expr(expr));
                *position = after;
            } else {
                children.push(self.markup_tag(position));
            }

            text_start = *position;
        }

        self.depth -= 1;
        self.flush_markup_text(&mut children, &mut text, text_start, *position);
        children
    }

    /// The content of `<script>` or `<style>` up to `</name`. `name` is in lowercase.
    fn markup_raw_text(&mut self, position: &mut usize, name: &str) -> Vec<MarkupNode> {
        let start = *position;
        let limit = self.lexer.end;
        let closing = format!("</{name}");
        let end = self.lexer.source[start..limit]
            .to_ascii_lowercase()
            .find(&closing)
            .map_or(limit, |found| start + found);
        *position = end;

        if start == end {
            return Vec::new();
        }

        vec![MarkupNode::Text {
            text: self.lexer.source[start..end].to_owned(),
            span: self.span(start, end),
        }]
    }

    /// Parses `</name>` and checks it against `opening`, which is `None` for a fragment. Returns the name of the closing tag.
    fn markup_closing_tag(
        &mut self,
        position: &mut usize,
        opening: Option<&Ident>,
        element_start: usize,
    ) -> Option<Ident> {
        let limit = self.lexer.end;
        if !self.markup_rest(*position).starts_with("</") {
            let span = self.span(element_start, element_start + 1);
            self.error_at(UNTERMINATED, span, "this markup element is never closed");
            *position = limit;
            self.is_recovering = true;
            return None;
        }

        let tag_start = *position;
        let name = self.markup_name(tag_start + 2);
        let mut end = name.span.end as usize;
        end += self.markup_rest(end).len() - self.markup_rest(end).trim_start().len();
        if self.markup_rest(end).starts_with('>') {
            end += 1;
        } else {
            let span = self.span(tag_start, end);
            self.error_at(UNEXPECTED_TOKEN, span, "expected `>` after the closing tag");
        }

        *position = end;

        let expected = opening.map_or("", |opening| self.symbols.text(opening.name));
        if self.symbols.text(name.name) != expected {
            let tag_span = self.span(tag_start, end);

            let written = if expected.is_empty() {
                "</>".to_owned()
            } else {
                format!("</{expected}>")
            };

            let mut diagnostic = Diagnostic::error(
                MISMATCHED_CLOSING_TAG,
                format!(
                    "expected `{written}`, found `</{}>`",
                    self.symbols.text(name.name)
                ),
                Label::new(tag_span, format!("expected `{written}`")),
            );

            diagnostic = match opening {
                Some(opening) => diagnostic.with_secondary(opening.span, "opened here"),
                None => diagnostic
                    .with_secondary(self.span(element_start, element_start + 2), "opened here"),
            };

            self.report(diagnostic);

            if self.open_elements.contains(&name.name) {
                // It closes an outer element, so this one has no closing tag.
                *position = tag_start;
                return None;
            }
        }

        (name.name != Symbol::EMPTY).then_some(name)
    }

    /// Attributes up to `>` or `/>`, which are not consumed.
    fn markup_attributes(&mut self, position: &mut usize) -> Vec<MarkupAttribute> {
        let limit = self.lexer.end;
        let mut attributes = Vec::new();
        loop {
            let rest = self.markup_rest(*position);
            *position += rest.len() - rest.trim_start().len();
            let rest = self.markup_rest(*position);
            if *position >= limit || rest.starts_with('>') || rest.starts_with("/>") {
                return attributes;
            }

            let start = *position;
            let name = self.markup_name(start);
            if name.name == Symbol::EMPTY {
                let character_len = rest.chars().next().map_or(1, char::len_utf8);
                let span = self.span(start, start + character_len);
                self.error_at(UNEXPECTED_TOKEN, span, "expected an attribute name");
                *position += character_len;
                continue;
            }

            *position = name.span.end as usize;
            let value = if self.markup_rest(*position).starts_with('=') {
                *position += 1;
                Some(self.markup_attribute_value(position))
            } else {
                None
            };

            attributes.push(MarkupAttribute {
                name,
                value,
                span: self.span(start, *position),
            });
        }
    }

    fn markup_attribute_value(&mut self, position: &mut usize) -> MarkupAttributeValue {
        let start = *position;
        let limit = self.lexer.end;
        let rest = self.markup_rest(start);
        if rest.starts_with('{') {
            let (expr, after) = self.parse_interpolation(start, limit);
            *position = after;
            return MarkupAttributeValue::Expr(expr);
        }

        let (value_start, value_end, end) = match rest.chars().next() {
            Some(quote @ ('"' | '\'')) => match rest[1..].find(quote) {
                Some(found) => (start + 1, start + 1 + found, start + 2 + found),
                None => {
                    let span = self.span(start, start + 1);
                    self.error_at(UNTERMINATED, span, "this attribute value is never closed");
                    (start + 1, limit, limit)
                }
            },
            Some('f') if rest[1..].starts_with('"') => {
                let length = rest[2..].find('"').map_or(rest.len(), |found| found + 3);
                let span = self.span(start, start + length);
                let diagnostic = Diagnostic::error(
                    UNEXPECTED_TOKEN,
                    "an attribute with a format string needs braces",
                    Label::new(span, "read as a plain text"),
                );

                let correction = format!("{{{}}}", &rest[..length]);
                self.report(diagnostic.with_correction(span, &correction));
                (start, start + length, start + length)
            }
            _ => {
                let length = rest
                    .find(|character: char| character.is_whitespace() || character == '>')
                    .unwrap_or(rest.len());
                let length = if rest[..length].ends_with('/') && rest[length..].starts_with('>') {
                    length - 1
                } else {
                    length
                };

                (start, start + length, start + length)
            }
        };

        *position = end;

        MarkupAttributeValue::Text(StringLiteral {
            value: self.lexer.source[value_start..value_end].to_owned(),
            span: self.span(start, end),
        })
    }

    /// A tag or attribute name, possibly empty.
    fn markup_name(&mut self, start: usize) -> Ident {
        let rest = self.markup_rest(start);
        let length = rest
            .find(|character: char| {
                !(character.is_alphanumeric() || matches!(character, '-' | '_' | ':' | '.' | '@'))
            })
            .unwrap_or(rest.len());
        let text = rest[..length].to_string();
        // `ast::Path::of_tag` needs the segments of a path.
        if text.contains("::") {
            for segment in text.trim_start_matches("::").split("::") {
                self.symbols.intern(segment);
            }
        }

        Ident {
            name: self.symbols.intern(&text),
            span: self.span(start, start + length),
        }
    }

    fn markup_rest(&self, position: usize) -> &'src str {
        let limit = self.lexer.end;
        &self.lexer.source[position.min(limit)..limit]
    }

    /// Whether only whitespace precedes `position` on its line.
    fn starts_line(&self, position: usize) -> bool {
        let before = &self.lexer.source[..position];
        let line_start = before.rfind('\n').map_or(0, |newline| newline + 1);
        before[line_start..].trim().is_empty()
    }

    fn flush_markup_text(
        &self,
        children: &mut Vec<MarkupNode>,
        text: &mut String,
        start: usize,
        end: usize,
    ) {
        if start < end {
            children.push(MarkupNode::Text {
                text: std::mem::take(text),
                span: self.span(start, end),
            });
        }
    }
}

/// In text, `<` starts a tag only before a letter, `!` or `>` (a fragment).
fn starts_tag(rest: &str) -> bool {
    let Some(name) = rest.strip_prefix('<') else {
        return false;
    };

    let name = name.strip_prefix("::").unwrap_or(name);
    name.starts_with(|first: char| first.is_ascii_alphabetic())
        || rest.starts_with("<!")
        || rest.starts_with("<>")
}
