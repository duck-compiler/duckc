use super::expected::Expected;
use super::{BraceAfterName, Parser};
use crate::diagnostics::codes::{INVALID_LITERAL, UNEXPECTED_TOKEN};
use crate::diagnostics::{Diagnostic, Edit, Fix, Label};
use crate::frontend::ast::*;
use crate::frontend::raw_block::RawBlockKind;
use crate::frontend::token::TokenKind;
use crate::source::{Span, Symbol};

/// Precedence of infix operators, from loosest to tightest. See docs/grammar.md.
#[derive(Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Debug)]
enum Precedence {
    Or,
    And,
    Equality,
    Comparison,
    Range,
    /// `+` and `-`, and as in Go also `|` and `^`.
    Additive,
    /// `*`, `/` and `%`, and as in Go also `&`, `<<` and `>>`.
    Multiplicative,
    /// `->` and `as`, so `a -> f() as Int -> g()` reads from left to right.
    Pipe,
}

#[derive(Clone, Copy, Debug)]
enum Infix {
    Binary(BinaryOperatorKind),
    Cast,
    Pipe,
}

impl Parser<'_> {
    pub(super) fn parse_expr(&mut self) -> Expr {
        let target = self.parse_binary(Precedence::Or);
        let Some(kind) = assign_operator(self.current.kind) else {
            return target;
        };

        let operator = AssignOperator {
            kind,
            span: self.advance().span,
        };

        self.enter(operator.span);
        let value = self.parse_expr();
        self.depth -= 1;

        Expr {
            span: target.span.cover(value.span),
            kind: ExprKind::Assign {
                operator,
                target: Box::new(target),
                value: Box::new(value),
            },
        }
    }

    /// Like `parse_expr`, but `name {` ends the expression instead of starting a struct literal, so that `{` can open the body.
    pub(super) fn parse_condition(&mut self, brace: BraceAfterName) -> Expr {
        let outer = std::mem::replace(&mut self.brace_after_name, brace);
        let mut condition = self.parse_expr();
        self.brace_after_name = outer;

        // The formatter restores the parentheses where they are needed.
        while let ExprKind::Parenthesized(inner) = condition.kind {
            condition = *inner;
        }

        condition
    }

    /// Allows struct literals again, inside brackets of a condition.
    pub(super) fn nested<T>(&mut self, parse: impl FnOnce(&mut Self) -> T) -> T {
        let outer = std::mem::replace(&mut self.brace_after_name, BraceAfterName::StructLiteral);
        let result = parse(self);
        self.brace_after_name = outer;
        result
    }

    fn parse_binary(&mut self, minimum: Precedence) -> Expr {
        let left = self.parse_prefix();
        self.parse_binary_rest(left, minimum)
    }

    /// Continues with the operators after `left`.
    pub(super) fn parse_rest_of_expr(&mut self, left: Expr) -> Expr {
        self.parse_binary_rest(left, Precedence::Or)
    }

    fn parse_binary_rest(&mut self, mut left: Expr, minimum: Precedence) -> Expr {
        let outer_depth = self.depth;
        while let Some((infix, precedence, token_count)) = self.current_infix() {
            if precedence < minimum {
                break;
            }

            let operator_start = self.current.span;
            self.enter(operator_start);

            for _ in 0..token_count {
                self.advance();
            }

            let operator_span = self.span_from(operator_start);

            left = match infix {
                Infix::Cast => {
                    // `|` and `&` after the type are operators, so a union needs parentheses.
                    let is_in_outer_cast = std::mem::replace(&mut self.is_in_cast, true);
                    let type_expr = self.parse_reference_type();
                    self.is_in_cast = is_in_outer_cast;

                    Expr {
                        span: left.span.cover(type_expr.span),
                        kind: ExprKind::Cast {
                            value: Box::new(left),
                            type_expr,
                        },
                    }
                }
                Infix::Pipe => {
                    let mut call = self.parse_prefix();

                    // In `a -> f()?`, the `?` belongs to the result of the pipe.
                    let mut try_spans = Vec::new();
                    while let ExprKind::Try(inner) = call.kind {
                        try_spans.push(call.span);
                        call = *inner;
                    }

                    if !matches!(call.kind, ExprKind::Call { .. } | ExprKind::Error) {
                        self.error_at(
                            UNEXPECTED_TOKEN,
                            call.span,
                            "expected a function call after `->`",
                        );
                    }

                    let start = left.span;
                    let mut pipe = Expr {
                        span: start.cover(call.span),
                        kind: ExprKind::Pipe {
                            value: Box::new(left),
                            call: Box::new(call),
                        },
                    };

                    for try_span in try_spans.into_iter().rev() {
                        pipe = Expr {
                            span: start.cover(try_span),
                            kind: ExprKind::Try(Box::new(pipe)),
                        };
                    }

                    pipe
                }
                Infix::Binary(kind) => {
                    let right = self.parse_binary(next_precedence(precedence));
                    Expr {
                        span: left.span.cover(right.span),
                        kind: ExprKind::Binary {
                            operator: BinaryOperator {
                                kind,
                                span: operator_span,
                            },
                            left: Box::new(left),
                            right: Box::new(right),
                        },
                    }
                }
            };
        }

        self.depth = outer_depth;
        left
    }

    fn at_range(&self) -> bool {
        let next = self.peek(1);
        self.is_at(TokenKind::Dot)
            && next.kind == TokenKind::Dot
            && next.span.start == self.current.span.end
    }

    /// The infix operator at the current token with its precedence and token count. `<<`, `>>` and `..` are two adjacent tokens each.
    fn current_infix(&self) -> Option<(Infix, Precedence, usize)> {
        use BinaryOperatorKind as Operator;

        let adjacent_twin = |kind: TokenKind| {
            let next = self.peek(1);
            next.kind == kind && next.span.start == self.current.span.end
        };

        let twin = match self.current.kind {
            TokenKind::Less => Some((Operator::ShiftLeft, Precedence::Multiplicative)),
            TokenKind::Greater => Some((Operator::ShiftRight, Precedence::Multiplicative)),
            TokenKind::Dot => Some((Operator::Range, Precedence::Range)),
            _ => None,
        };

        if let Some((operator, precedence)) = twin
            && adjacent_twin(self.current.kind)
        {
            return Some((Infix::Binary(operator), precedence, 2));
        }

        let (infix, precedence) = match self.current.kind {
            TokenKind::As => (Infix::Cast, Precedence::Pipe),
            TokenKind::Or => (Infix::Binary(Operator::Or), Precedence::Or),
            TokenKind::And => (Infix::Binary(Operator::And), Precedence::And),
            TokenKind::EqualsEquals => (Infix::Binary(Operator::Equal), Precedence::Equality),
            TokenKind::BangEquals => (Infix::Binary(Operator::NotEqual), Precedence::Equality),
            TokenKind::Less => (Infix::Binary(Operator::Less), Precedence::Comparison),
            TokenKind::LessEquals => (Infix::Binary(Operator::LessEqual), Precedence::Comparison),
            TokenKind::Greater => (Infix::Binary(Operator::Greater), Precedence::Comparison),
            TokenKind::GreaterEquals => (
                Infix::Binary(Operator::GreaterEqual),
                Precedence::Comparison,
            ),
            TokenKind::Plus => (Infix::Binary(Operator::Add), Precedence::Additive),
            TokenKind::Minus => (Infix::Binary(Operator::Subtract), Precedence::Additive),
            TokenKind::Star => (
                Infix::Binary(Operator::Multiply),
                Precedence::Multiplicative,
            ),
            TokenKind::Slash => (Infix::Binary(Operator::Divide), Precedence::Multiplicative),
            TokenKind::Percent => (
                Infix::Binary(Operator::Remainder),
                Precedence::Multiplicative,
            ),
            TokenKind::Ampersand => (Infix::Binary(Operator::BitAnd), Precedence::Multiplicative),
            TokenKind::Pipe => (Infix::Binary(Operator::BitOr), Precedence::Additive),
            TokenKind::Caret => (Infix::Binary(Operator::BitXor), Precedence::Additive),
            TokenKind::ThinArrow => (Infix::Pipe, Precedence::Pipe),
            _ => return None,
        };

        Some((infix, precedence, 1))
    }

    pub(super) fn parse_prefix(&mut self) -> Expr {
        let kind = match self.current.kind {
            TokenKind::Bang => UnaryOperatorKind::Not,
            TokenKind::Minus => UnaryOperatorKind::Negate,
            TokenKind::Tilde => UnaryOperatorKind::BitNot,
            TokenKind::Star => UnaryOperatorKind::Deref,
            TokenKind::Ampersand => UnaryOperatorKind::Reference,
            _ => {
                let atom = self.parse_atom();
                return self.parse_postfix(atom);
            }
        };

        let operator = UnaryOperator {
            kind,
            span: self.advance().span,
        };

        self.enter(operator.span);
        let operand = self.parse_prefix();
        self.depth -= 1;

        Expr {
            span: operator.span.cover(operand.span),
            kind: ExprKind::Unary {
                operator,
                operand: Box::new(operand),
            },
        }
    }

    pub(super) fn parse_postfix(&mut self, mut expr: Expr) -> Expr {
        let outer_depth = self.depth;
        loop {
            let start = expr.span;
            self.enter(self.current.span);

            let kind = match self.current.kind {
                TokenKind::OpenParen => {
                    let arguments = self.parse_arguments();
                    ExprKind::Call {
                        callee: Box::new(expr),
                        type_arguments: Vec::new(),
                        arguments,
                    }
                }
                TokenKind::OpenBracket => {
                    self.advance();
                    let index = self.nested(Self::parse_expr);
                    self.expect(TokenKind::CloseBracket);

                    ExprKind::Index {
                        target: Box::new(expr),
                        index: Box::new(index),
                    }
                }
                TokenKind::Dot if !self.at_range() => {
                    self.advance();

                    let field = if self.is_at(TokenKind::Int) {
                        let token = self.advance();
                        self.ident_from(token)
                    } else {
                        self.expect_word(Expected::FieldName)
                    };

                    ExprKind::Field {
                        target: Box::new(expr),
                        field,
                    }
                }
                TokenKind::Question => {
                    self.advance();
                    ExprKind::Try(Box::new(expr))
                }
                TokenKind::Less
                    if matches!(expr.kind, ExprKind::Path(_) | ExprKind::Field { .. }) =>
                {
                    match self.try_generic_suffix(expr) {
                        Ok(kind) => kind,
                        Err(unchanged) => {
                            expr = unchanged;
                            break;
                        }
                    }
                }
                _ => break,
            };

            expr = Expr {
                kind,
                span: self.span_from(start),
            };
        }

        self.depth = outer_depth;
        expr
    }

    /// `name<T>(...)` or `Name<T> { ... }`. Returns the expression unchanged if `<` is a comparison.
    fn try_generic_suffix(&mut self, expr: Expr) -> Result<ExprKind, Expr> {
        let snapshot = self.snapshot();

        let Some(type_arguments) = self.try_parse_type_arguments() else {
            return Err(expr);
        };

        if self.is_at(TokenKind::OpenParen) {
            let arguments = self.parse_arguments();
            return Ok(ExprKind::Call {
                callee: Box::new(expr),
                type_arguments,
                arguments,
            });
        }

        if let ExprKind::Path(path) = &expr.kind
            && self.at_struct_literal_body()
        {
            let fields = self.parse_field_inits();
            return Ok(ExprKind::Struct {
                path: path.clone(),
                type_arguments,
                fields,
            });
        }

        self.restore(snapshot);
        Err(expr)
    }

    fn parse_arguments(&mut self) -> Vec<Expr> {
        self.advance();
        self.nested(|parser| parser.parse_list(TokenKind::CloseParen, Self::parse_expr))
    }

    pub(super) fn parse_atom(&mut self) -> Expr {
        if self.is_at(TokenKind::Int) {
            return self.parse_number();
        }

        let start = self.current.span;
        self.enter(start);

        let kind = match self.current.kind {
            TokenKind::True | TokenKind::False => {
                ExprKind::Bool(self.advance().kind == TokenKind::True)
            }
            TokenKind::Char { .. } => {
                let token = self.advance();
                ExprKind::Char(self.char_value(token))
            }
            TokenKind::String { .. } => {
                let token = self.advance();
                ExprKind::String(self.string_value(token))
            }
            TokenKind::FormatString { .. } => {
                let token = self.advance();
                ExprKind::FormatString(self.format_string_parts(token))
            }
            TokenKind::Identifier | TokenKind::ColonColon => self.parse_path_or_struct_literal(),
            TokenKind::Dot => {
                self.advance();
                let name = self.expect_word(Expected::TagName);
                let payload = self.parse_tag_payload(
                    &name,
                    |parser| parser.nested(Self::parse_expr),
                    |elements, span| Expr {
                        kind: ExprKind::Tuple(elements),
                        span,
                    },
                );

                ExprKind::Tag { name, payload }
            }
            TokenKind::OpenParen => self.parse_parenthesized_or_tuple(),
            TokenKind::OpenBracket => {
                self.advance();

                ExprKind::Array(
                    self.nested(|parser| {
                        parser.parse_list(TokenKind::CloseBracket, Self::parse_expr)
                    }),
                )
            }
            TokenKind::OpenBrace if self.at_duck_literal() => {
                ExprKind::Duck(self.parse_field_inits())
            }
            TokenKind::OpenBrace => ExprKind::Block(self.parse_block()),
            TokenKind::Fn => ExprKind::Lambda(Box::new(self.parse_lambda())),
            TokenKind::If => ExprKind::If(Box::new(self.parse_if())),
            TokenKind::While => {
                self.advance();
                let condition = self.parse_condition(BraceAfterName::Block);
                let body = self.parse_block();
                ExprKind::While {
                    condition: Box::new(condition),
                    body,
                }
            }
            TokenKind::For => ExprKind::For(Box::new(self.parse_for())),
            TokenKind::Match => ExprKind::Match(Box::new(self.parse_match())),
            TokenKind::Return => {
                self.advance();
                let value = self
                    .at_expression_start()
                    .then(|| Box::new(self.parse_expr()));
                ExprKind::Return(value)
            }
            TokenKind::Break => {
                self.advance();
                ExprKind::Break
            }
            TokenKind::Continue => {
                self.advance();
                ExprKind::Continue
            }
            TokenKind::Defer => {
                self.advance();
                ExprKind::Defer(Box::new(self.parse_deferred_call()))
            }
            TokenKind::Async => {
                self.advance();
                ExprKind::Async(Box::new(self.parse_deferred_call()))
            }
            TokenKind::Go => {
                self.advance();
                ExprKind::GoBlock(self.parse_raw_block(RawBlockKind::Go))
            }
            // No prefix operator starts with `<`, so this is markup.
            TokenKind::Less => ExprKind::Markup(Box::new(self.parse_markup())),
            _ => {
                self.error_expected(Expected::Expression);

                if !self.at_closing_token() {
                    self.advance();
                }

                ExprKind::Error
            }
        };

        self.depth -= 1;

        Expr {
            kind,
            span: self.span_from(start),
        }
    }

    pub(super) fn at_closing_token(&self) -> bool {
        matches!(
            self.current.kind,
            TokenKind::CloseBrace
                | TokenKind::CloseParen
                | TokenKind::CloseBracket
                | TokenKind::Semicolon
                | TokenKind::Comma
                | TokenKind::EndOfFile
        )
    }

    pub(super) fn at_expression_start(&self) -> bool {
        !self.at_closing_token() && !matches!(self.current.kind, TokenKind::FatArrow)
    }

    /// `1`, or `1.5`, which is three adjacent tokens.
    fn parse_number(&mut self) -> Expr {
        let integer = self.advance();
        let dot = self.current;
        let fraction = self.peek(1);
        let is_float = dot.kind == TokenKind::Dot
            && dot.span.start == integer.span.end
            && fraction.kind == TokenKind::Int
            && fraction.span.start == dot.span.end;
        if !is_float {
            return Expr {
                kind: ExprKind::Int(self.int_value(integer)),
                span: integer.span,
            };
        }

        self.advance();
        self.advance();
        let span = integer.span.cover(fraction.span);
        let value = self.lexer.source[span.byte_range()]
            .replace('_', "")
            .parse::<f64>()
            .unwrap_or_else(|_| {
                self.error_at(
                    INVALID_LITERAL,
                    span,
                    "this is not a number; write digits, with `_` only between them",
                );

                0.0
            });

        Expr {
            kind: ExprKind::Float(value),
            span,
        }
    }

    fn parse_path_or_struct_literal(&mut self) -> ExprKind {
        let path = self.parse_path();
        let needs_parentheses = self.brace_after_name == BraceAfterName::Block
            && self.is_at(TokenKind::OpenBrace)
            && self.at_duck_literal()
            && self.is_struct_literal_in_head();
        if needs_parentheses || self.at_struct_literal_body() {
            let fields = self.parse_field_inits();

            if needs_parentheses {
                self.report_bare_struct_literal(self.span_from(path.span));
            }

            return ExprKind::Struct {
                path,
                type_arguments: Vec::new(),
                fields,
            };
        }

        ExprKind::Path(path)
    }

    /// Whether `{ field: ... }` in the head of an `if`, `while` or `for` is a struct literal.
    /// It is one if the rest of the head or the block follows.
    /// Otherwise it is the block, as in `if flag { name: 0 }`, which completion produces (`lsp::query::complete`).
    fn is_struct_literal_in_head(&self) -> bool {
        let mut lexer = self.lexer.clone();
        let mut depth = 1;
        while depth > 0 {
            match lexer.next_token().kind {
                TokenKind::OpenBrace => depth += 1,
                TokenKind::CloseBrace => depth -= 1,
                TokenKind::EndOfFile => return false,
                _ => {}
            }
        }

        let next = std::iter::repeat_with(|| lexer.next_token())
            .find(|token| token.kind != TokenKind::DocComment)
            .map_or(TokenKind::EndOfFile, |token| token.kind);
        !matches!(
            next,
            TokenKind::CloseBrace | TokenKind::Semicolon | TokenKind::EndOfFile
        )
    }

    /// `for item in List { items } { ... }`: the first `{` would open the block.
    fn report_bare_struct_literal(&mut self, literal: Span) {
        let mut fix = Fix::new("Put it into parentheses", Edit::insert_before(literal, "("));
        let end = Span::empty_at(literal.file, literal.end);
        fix.edits.push(Edit::insert_before(end, ")"));

        self.report_recovered(
            Diagnostic::error(
                UNEXPECTED_TOKEN,
                "a struct literal in front of a block needs parentheses",
                Label::new(literal, "write `(...)` around it"),
            )
            .with_fix(fix),
        );
    }

    /// `Name {}` or `Name { field: ... }`.
    fn at_struct_literal_body(&self) -> bool {
        if self.brace_after_name != BraceAfterName::StructLiteral
            || !self.is_at(TokenKind::OpenBrace)
        {
            return false;
        }

        let next = self.peek(1);
        if next.kind == TokenKind::CloseBrace {
            return true;
        }

        self.is_word(next)
            && matches!(
                self.peek(2).kind,
                TokenKind::Colon | TokenKind::Comma | TokenKind::CloseBrace
            )
    }

    /// `{ name: ...` or `{ name, ...`. `{ name }` is a block.
    pub(super) fn at_duck_literal(&self) -> bool {
        self.is_word(self.peek(1))
            && matches!(self.peek(2).kind, TokenKind::Colon | TokenKind::Comma)
    }

    /// `{ name: value, ... }` of struct and duck literals.
    /// `{ name }` is short for `{ name: name }`; the value gets the span of the name.
    fn parse_field_inits(&mut self) -> Vec<FieldInit> {
        self.advance();

        self.nested(|parser| {
            parser.parse_list(TokenKind::CloseBrace, |parser| {
                let is_keyword = !parser.is_at(TokenKind::Identifier);
                let name = parser.expect_word(Expected::FieldName);
                let value = if parser.eat(TokenKind::Colon).is_some() {
                    parser.parse_expr()
                } else {
                    if is_keyword && name.name != Symbol::EMPTY {
                        let keyword = parser.symbols.text(name.name);
                        let message = format!(
                            "`{keyword}` needs a value: no variable can have this name, because it is a keyword"
                        );
                        parser.error_at(UNEXPECTED_TOKEN, name.span, message);
                    }

                    Expr {
                        span: name.span,
                        kind: ExprKind::Path(Path::of_name(&name)),
                    }
                };

                FieldInit {
                    span: parser.span_from(name.span),
                    name,
                    value,
                }
            })
        })
    }

    /// The operand of `async` or `defer`. A block ends it, so `.wait()` in `async { ... }.wait()` is called on the channel.
    fn parse_deferred_call(&mut self) -> Expr {
        if self.is_at(TokenKind::OpenBrace) && !self.at_duck_literal() {
            let block = self.parse_block();
            return Expr {
                span: block.span,
                kind: ExprKind::Block(block),
            };
        }

        self.parse_expr()
    }

    /// Comma-separated elements up to and including `closing`.
    pub(super) fn parse_list<T>(
        &mut self,
        closing: TokenKind,
        mut parse_element: impl FnMut(&mut Self) -> T,
    ) -> Vec<T> {
        let mut elements = Vec::new();
        while !self.is_at(closing) && !self.is_at(TokenKind::EndOfFile) {
            elements.push(parse_element(self));

            if closing == TokenKind::Greater {
                self.split_greater();
            }

            if self.eat(TokenKind::Comma).is_none() {
                break;
            }
        }

        self.expect(closing);
        elements
    }

    /// `(value)` directly after a tag name. `(first, second)` is a tuple payload (ADR 0014), which `tuple` builds.
    pub(super) fn parse_tag_payload<T>(
        &mut self,
        name: &Ident,
        mut parse: impl FnMut(&mut Self) -> T,
        tuple: impl FnOnce(Vec<T>, Span) -> T,
    ) -> Option<Box<T>> {
        if !self.is_at(TokenKind::OpenParen) || self.current.span.start != name.span.end {
            return None;
        }

        // The last three tokens are the name, its dot and the token before the tag.
        let is_after_block =
            self.consumed[2].is_some_and(|token| token.kind == TokenKind::CloseBrace);
        let start = self.advance().span;
        if self.eat(TokenKind::CloseParen).is_some() {
            self.report_empty_payload(name, self.span_from(start), is_after_block);
            return None;
        }

        let first = parse(self);
        if self.eat(TokenKind::Comma).is_none() || self.is_at(TokenKind::CloseParen) {
            self.expect(TokenKind::CloseParen);
            return Some(Box::new(first));
        }

        let mut elements = vec![first];
        elements.extend(self.parse_list(TokenKind::CloseParen, parse));
        Some(Box::new(tuple(elements, self.span_from(start))))
    }

    /// `.done()` with nothing in `parens`. After a block it was meant as a method call.
    fn report_empty_payload(&mut self, name: &Ident, parens: Span, is_after_block: bool) {
        let label = Label::new(parens, "no value in here");

        let message = format!(
            "the tag `.{}` has parentheses without a value",
            self.symbols.text(name.name)
        );

        let mut diagnostic = Diagnostic::error(UNEXPECTED_TOKEN, message, label);
        diagnostic = if is_after_block {
            diagnostic.with_help(format!(
                "to call a method on the block before it, put that into parentheses: `({{ ... }}).{}()`",
                self.symbols.text(name.name)
            ))
        } else {
            let title = "Remove the parentheses";
            diagnostic.with_fix(Fix::new(title, Edit::remove(parens)))
        };

        self.report_recovered(diagnostic);
    }

    fn parse_parenthesized_or_tuple(&mut self) -> ExprKind {
        self.advance();

        self.nested(|parser| {
            if parser.eat(TokenKind::CloseParen).is_some() {
                return ExprKind::Tuple(Vec::new());
            }

            let first = parser.parse_expr();
            if parser.eat(TokenKind::CloseParen).is_some() {
                return ExprKind::Parenthesized(Box::new(first));
            }

            let mut elements = vec![first];
            if parser.eat(TokenKind::Comma).is_some() {
                elements.extend(parser.parse_list(TokenKind::CloseParen, Self::parse_expr));
            } else {
                parser.expect(TokenKind::CloseParen);
            }

            ExprKind::Tuple(elements)
        })
    }

    fn parse_lambda(&mut self) -> Lambda {
        self.advance();
        let mut params = Vec::new();
        if self.expect(TokenKind::OpenParen).is_some() {
            params = self.parse_list(TokenKind::CloseParen, |parser| {
                let name = parser.expect_identifier();
                let type_expr = parser.eat(TokenKind::Colon).map(|_| parser.parse_type());
                LambdaParam {
                    span: parser.span_from(name.span),
                    name,
                    type_expr,
                }
            });
        }

        let return_type = self.eat(TokenKind::ThinArrow).map(|_| self.parse_type());
        let body = self.nested(Self::parse_block);
        Lambda {
            params,
            return_type,
            body,
        }
    }
}

fn assign_operator(kind: TokenKind) -> Option<AssignOperatorKind> {
    let operator = match kind {
        TokenKind::Equals => AssignOperatorKind::Assign,
        TokenKind::PlusEquals => AssignOperatorKind::Add,
        TokenKind::MinusEquals => AssignOperatorKind::Subtract,
        TokenKind::StarEquals => AssignOperatorKind::Multiply,
        TokenKind::SlashEquals => AssignOperatorKind::Divide,
        TokenKind::PercentEquals => AssignOperatorKind::Remainder,
        TokenKind::ShiftLeftEquals => AssignOperatorKind::ShiftLeft,
        TokenKind::ShiftRightEquals => AssignOperatorKind::ShiftRight,
        _ => return None,
    };

    Some(operator)
}

/// The minimum precedence of the right operand, which makes operators left-associative.
/// Never called for `Pipe`: the right side is a single call or a type, and `parse_binary_rest` chains `a -> f() -> g()`.
fn next_precedence(precedence: Precedence) -> Precedence {
    match precedence {
        Precedence::Or => Precedence::And,
        Precedence::And => Precedence::Equality,
        Precedence::Equality => Precedence::Comparison,
        Precedence::Comparison => Precedence::Range,
        Precedence::Range => Precedence::Additive,
        Precedence::Additive => Precedence::Multiplicative,
        Precedence::Multiplicative | Precedence::Pipe => Precedence::Pipe,
    }
}
