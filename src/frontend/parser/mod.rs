//! Recursive descent parser. Expressions use precedence climbing (see `expressions.rs`).
//!
//! Errors never abort parsing. The parser reports a diagnostic, produces an `Error` node and skips to the next `;`, `}` or item keyword.

mod expected;
mod expressions;
mod items;
mod literals;
mod markup;
mod patterns;
mod statements;
mod types;

use self::expected::Expected;
use crate::diagnostics::{Diagnostic, DiagnosticCode, Edit, Fix, Label, Severity, codes};
use crate::frontend::ast::{Ident, Module};
use crate::frontend::lexer::Lexer;
use crate::frontend::token::{Token, TokenKind};
use crate::source::{FileId, Span, Symbol, Symbols};

#[derive(Debug)]
pub struct ParseResult {
    pub module: Module,
    /// All comments outside of tokens in source order, including doc comments.
    /// Comments inside format strings, markup and raw text are part of those.
    pub comments: Vec<Span>,
    pub diagnostics: Vec<Diagnostic>,
}

pub fn parse_module(source: &str, file: FileId, symbols: &mut Symbols) -> ParseResult {
    let mut parser = Parser::new(Lexer::new(source, file), symbols);
    let module = parser.parse_module();
    ParseResult {
        module,
        comments: parser.comments,
        diagnostics: parser.diagnostics,
    }
}

pub(crate) struct Parser<'src> {
    lexer: Lexer<'src>,
    symbols: &'src mut Symbols,
    current: Token,
    /// End offset of the last consumed token, for messages like "expected `;` after this".
    previous_end: usize,
    /// The last three consumed tokens, latest first. `None` at the start and after raw text.
    consumed: [Option<Token>; 3],
    pending_docs: Vec<Token>,
    comments: Vec<Span>,
    diagnostics: Vec<Diagnostic>,
    /// Offset of the last reported error. Each position gets at most one error.
    last_error_offset: Option<u32>,
    /// Number of errors so far, including suppressed duplicates. Speculative parsing compares it.
    error_count: usize,
    /// Set after an unexpected token until the next statement or item, to avoid follow-up errors.
    is_recovering: bool,
    /// What `name {` starts, which differs in the heads of `if`, `while`, `for` and `match`.
    brace_after_name: BraceAfterName,
    /// The enclosing markup elements, innermost last, with an empty name for fragments.
    /// In the braces of an interpolation, they include the elements around it.
    open_elements: Vec<Symbol>,
    /// Whether a type after `as` is parsed, where a `<` can also be a comparison.
    is_in_cast: bool,
    /// The number of [`Self::enter`] calls around the current token.
    depth: usize,
    /// Set when [`MAX_DEPTH`] is exceeded. The rest of the file is skipped then, and nothing else is reported.
    is_too_deep: bool,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum BraceAfterName {
    StructLiteral,
    /// In the head of `if`, `while` and `for`. A block cannot start with `field:`, so `Name { field: ... }` is still a struct literal.
    Block,
    /// In the head of `match`, where arms like `user: User => ...` follow.
    Arms,
}

/// How deep code can be nested. The compiler recurses over the tree, so deeper code would overflow the stack.
/// Long chains such as `a + b + c` count too, because each operator contains the ones before it.
const MAX_DEPTH: usize = 1000;

/// Parser state for backtracking. Restoring it drops the diagnostics reported since.
#[derive(Clone)]
struct Snapshot<'src> {
    lexer: Lexer<'src>,
    current: Token,
    previous_end: usize,
    consumed: [Option<Token>; 3],
    pending_docs: Vec<Token>,
    comments_len: usize,
    diagnostics_len: usize,
    last_error_offset: Option<u32>,
    error_count: usize,
    is_recovering: bool,
    is_too_deep: bool,
}

impl<'src> Parser<'src> {
    fn new(lexer: Lexer<'src>, symbols: &'src mut Symbols) -> Self {
        let start = lexer.position;
        let mut parser = Self {
            current: Token {
                kind: TokenKind::EndOfFile,
                span: lexer.span(start, start),
            },
            lexer,
            symbols,
            previous_end: start,
            consumed: [None; 3],
            pending_docs: Vec::new(),
            comments: Vec::new(),
            diagnostics: Vec::new(),
            last_error_offset: None,
            error_count: 0,
            is_recovering: false,
            open_elements: Vec::new(),
            brace_after_name: BraceAfterName::StructLiteral,
            is_in_cast: false,
            depth: 0,
            is_too_deep: false,
        };

        parser.fetch_current();
        parser
    }

    fn text(&self, token: Token) -> &'src str {
        &self.lexer.source[token.span.byte_range()]
    }

    fn span(&self, start: usize, end: usize) -> Span {
        self.lexer.span(start, end)
    }

    fn span_from(&self, start: Span) -> Span {
        self.span(
            start.start as usize,
            self.previous_end.max(start.end as usize),
        )
    }

    fn fetch_current(&mut self) {
        self.drop_pending_docs();

        loop {
            let before = self.lexer.position;
            let token = self.lexer.next_token();
            self.collect_comments(before, token.span.start as usize);

            if token.kind == TokenKind::DocComment {
                self.comments.push(token.span);
                self.pending_docs.push(token);
            } else {
                self.current = token;
                return;
            }
        }
    }

    /// Reports doc comments that no definition has taken. After a syntax error, they may belong to code that was skipped.
    fn drop_pending_docs(&mut self) {
        let docs = std::mem::take(&mut self.pending_docs);
        let Some(first) = docs.first().filter(|_| self.error_count == 0) else {
            return;
        };

        let first_slashes = docs.iter().map(|doc| {
            let start = doc.span.start as usize;
            Edit::remove(self.span(start, start + 1))
        });
        let fix = Fix {
            title: "Write it as a comment".to_string(),
            edits: first_slashes.collect(),
        };

        self.report(
            Diagnostic::warning(
                codes::STRAY_DOC_COMMENT,
                "this doc comment documents nothing",
                Label::new(first.span, "no definition or field follows"),
            )
            .with_fix(fix),
        );
    }

    /// Only whitespace and comments can be between two tokens.
    fn collect_comments(&mut self, start: usize, end: usize) {
        // Most tokens are adjacent or separated by one space.
        if end < start + 2 {
            return;
        }

        let mut position = start;
        while let Some(found) = self.lexer.source[position..end].find("//") {
            let comment = position + found;
            let length = self.lexer.source[comment..end].find('\n');
            position = length.map_or(end, |length| comment + length);
            self.comments.push(self.span(comment, position));
        }
    }

    fn advance(&mut self) -> Token {
        let consumed = self.current;
        if consumed.kind != TokenKind::EndOfFile {
            self.previous_end = consumed.span.end as usize;
            self.consumed = [Some(consumed), self.consumed[0], self.consumed[1]];
            self.fetch_current();
        }

        consumed
    }

    /// Continues lexing at `offset`, after raw text such as Go blocks or markup.
    fn jump_to(&mut self, offset: usize) {
        self.previous_end = offset;
        self.consumed = [None; 3];
        self.lexer.set_position(offset);
        self.fetch_current();
    }

    fn is_at(&self, kind: TokenKind) -> bool {
        self.current.kind == kind
    }

    fn at_identifier(&self, text: &str) -> bool {
        self.current.kind == TokenKind::Identifier && self.text(self.current) == text
    }

    fn eat(&mut self, kind: TokenKind) -> Option<Token> {
        self.is_at(kind).then(|| self.advance())
    }

    /// Consumes `kind` or reports that it is missing.
    fn expect(&mut self, kind: TokenKind) -> Option<Token> {
        if let Some(token) = self.eat(kind) {
            return Some(token);
        }

        self.error_expected(Expected::Token(kind));
        None
    }

    /// The token `distance` positions after `current`.
    fn peek(&self, distance: usize) -> Token {
        let mut lexer = self.lexer.clone();
        let mut token = self.current;
        let mut remaining = distance;
        while remaining > 0 {
            token = lexer.next_token();
            if token.kind != TokenKind::DocComment {
                remaining -= 1;
            }

            if token.kind == TokenKind::EndOfFile {
                break;
            }
        }

        token
    }

    fn snapshot(&self) -> Snapshot<'src> {
        Snapshot {
            lexer: self.lexer.clone(),
            current: self.current,
            previous_end: self.previous_end,
            consumed: self.consumed,
            pending_docs: self.pending_docs.clone(),
            comments_len: self.comments.len(),
            diagnostics_len: self.diagnostics.len(),
            last_error_offset: self.last_error_offset,
            error_count: self.error_count,
            is_recovering: self.is_recovering,
            is_too_deep: self.is_too_deep,
        }
    }

    fn restore(&mut self, snapshot: Snapshot<'src>) {
        self.lexer = snapshot.lexer;
        self.current = snapshot.current;
        self.previous_end = snapshot.previous_end;
        self.consumed = snapshot.consumed;
        self.pending_docs = snapshot.pending_docs;
        self.comments.truncate(snapshot.comments_len);
        self.diagnostics.truncate(snapshot.diagnostics_len);
        self.last_error_offset = snapshot.last_error_offset;
        self.error_count = snapshot.error_count;
        self.is_recovering = snapshot.is_recovering;
        self.is_too_deep = snapshot.is_too_deep;
    }

    /// Called at `span` by everything that can contain itself, which decreases `depth` again when it is done.
    fn enter(&mut self, span: Span) {
        self.depth += 1;
        if self.depth > MAX_DEPTH && !self.is_too_deep {
            self.error_at(
                codes::NESTED_TOO_DEEPLY,
                span,
                format!("this code is nested more than {MAX_DEPTH} levels deep"),
            );
            self.give_up();
        }
    }

    /// Skips the rest of the input, so that everything that is being parsed ends.
    fn give_up(&mut self) {
        self.is_too_deep = true;
        self.jump_to(self.lexer.end);
    }

    fn report(&mut self, diagnostic: Diagnostic) {
        if diagnostic.severity == Severity::Error {
            self.error_count += 1;
        }

        self.push_diagnostic(diagnostic);
    }

    /// Reports a problem that does not affect the parse, such as a tag with empty parentheses.
    /// Speculative parsing does not count it as an error.
    fn report_recovered(&mut self, diagnostic: Diagnostic) {
        self.push_diagnostic(diagnostic);
    }

    fn push_diagnostic(&mut self, diagnostic: Diagnostic) {
        let offset = diagnostic.primary.span.start;
        if self.last_error_offset == Some(offset) || self.is_too_deep {
            return;
        }

        self.last_error_offset = Some(offset);
        self.diagnostics.push(diagnostic);
    }

    fn error_expected(&mut self, expected: Expected) {
        if std::mem::replace(&mut self.is_recovering, true) {
            self.error_count += 1;
            return;
        }

        let found = self.current;
        let message = format!("expected {expected}, found {}", found.kind.describe());

        let label = if found.kind == TokenKind::EndOfFile {
            Label::new(found.span, format!("expected {expected}"))
        } else {
            Label::new(found.span, "unexpected here")
        };

        self.report(Diagnostic::error(codes::UNEXPECTED_TOKEN, message, label));
    }

    fn error_at(&mut self, code: DiagnosticCode, span: Span, message: impl Into<String>) {
        let message = message.into();
        self.report(Diagnostic::error(
            code,
            message.clone(),
            Label::new(span, message),
        ));
    }

    fn expect_identifier(&mut self) -> Ident {
        if self.is_at(TokenKind::Identifier) {
            let token = self.advance();
            return self.ident_from(token);
        }

        self.error_expected(Expected::Token(TokenKind::Identifier));
        self.missing_ident()
    }

    fn ident_from(&mut self, token: Token) -> Ident {
        Ident {
            name: self.symbols.intern(self.text(token)),
            span: token.span,
        }
    }

    /// Placeholder for a missing name, with an empty span.
    fn missing_ident(&self) -> Ident {
        Ident {
            name: Symbol::EMPTY,
            span: self.span(self.previous_end, self.previous_end),
        }
    }

    /// The name of a tag or field, which can be a keyword.
    fn expect_word(&mut self, expected: Expected) -> Ident {
        if self.is_word(self.current) {
            let token = self.advance();
            return self.ident_from(token);
        }

        self.error_expected(expected);
        self.missing_ident()
    }

    /// Whether `token` is an identifier or keyword.
    fn is_word(&self, token: Token) -> bool {
        token.kind == TokenKind::Identifier || TokenKind::keyword(self.text(token)).is_some()
    }

    /// Skips the bracketed group at the current token.
    fn skip_balanced(&mut self) {
        let mut depth = 0usize;
        loop {
            match self.current.kind {
                TokenKind::OpenBrace | TokenKind::OpenParen | TokenKind::OpenBracket => depth += 1,
                TokenKind::CloseBrace | TokenKind::CloseParen | TokenKind::CloseBracket => {
                    depth = depth.saturating_sub(1);
                    if depth == 0 {
                        self.advance();
                        return;
                    }
                }
                TokenKind::EndOfFile => return,
                _ => {}
            }

            self.advance();

            if depth == 0 {
                return;
            }
        }
    }

    /// Error recovery: skips to the end of the statement, its block or the line, so that one mistake gives one message.
    fn skip_rest_of_statement(&mut self) {
        while self.consumed[0].is_none_or(|token| token.kind != TokenKind::Semicolon) {
            let end = self.previous_end;
            match self.current.kind {
                TokenKind::CloseBrace | TokenKind::EndOfFile => return,
                TokenKind::Semicolon => {
                    self.advance();
                }
                _ if self.lexer.source[end..self.current.span.start as usize].contains('\n') => {
                    return;
                }
                _ => self.skip_balanced(),
            }
        }
    }

    fn parse_module(&mut self) -> Module {
        let items = self.parse_items(TokenKind::EndOfFile);
        self.drop_pending_docs();
        let end = self.lexer.end;
        Module {
            items,
            span: self.span(0, end),
        }
    }
}

#[cfg(test)]
mod tests;
