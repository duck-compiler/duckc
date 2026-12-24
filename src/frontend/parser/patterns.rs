use super::Parser;
use super::expected::Expected;
use crate::diagnostics::codes::{INVALID_LITERAL, UNEXPECTED_TOKEN};
use crate::frontend::ast::*;
use crate::frontend::token::TokenKind;

impl Parser<'_> {
    pub(super) fn parse_pattern(&mut self) -> Pattern {
        let first = self.parse_single_pattern();
        self.parse_alternatives_after(first)
    }

    fn parse_alternatives_after(&mut self, first: Pattern) -> Pattern {
        if !self.is_at(TokenKind::Pipe) {
            return first;
        }

        let start = first.span;
        let mut alternatives = vec![first];
        while self.eat(TokenKind::Pipe).is_some() {
            alternatives.push(self.parse_single_pattern());
        }

        Pattern {
            kind: PatternKind::Alternatives(alternatives),
            span: self.span_from(start),
        }
    }

    fn parse_single_pattern(&mut self) -> Pattern {
        let start = self.current.span;
        self.enter(start);

        let kind = match self.current.kind {
            _ if self.at_identifier("_") => {
                self.advance();
                PatternKind::Wildcard
            }
            TokenKind::Identifier if self.peek(1).kind == TokenKind::Colon => {
                let name = self.expect_identifier();
                self.advance();

                PatternKind::TypedBinding {
                    name,
                    type_expr: self.parse_type(),
                }
            }
            TokenKind::Dot => {
                self.advance();
                let name = self.expect_word(Expected::TagName);
                let payload =
                    self.parse_tag_payload(&name, Self::parse_pattern, |elements, span| Pattern {
                        kind: PatternKind::Tuple(elements),
                        span,
                    });

                PatternKind::Tag { name, payload }
            }
            TokenKind::OpenParen if self.at_tuple_pattern() => {
                self.advance();
                PatternKind::Tuple(self.parse_list(TokenKind::CloseParen, Self::parse_pattern))
            }
            TokenKind::Int
            | TokenKind::Minus
            | TokenKind::True
            | TokenKind::False
            | TokenKind::Char { .. }
            | TokenKind::String { .. } => PatternKind::Literal(Box::new(self.parse_literal())),
            TokenKind::Identifier if self.at_single_name() => {
                PatternKind::Name(self.expect_identifier())
            }
            // A `|` separates patterns here, so `Int[] | 5` works like `5 | Int[]`.
            _ => PatternKind::Type(self.parse_intersection_type()),
        };

        self.depth -= 1;

        Pattern {
            kind,
            span: self.span_from(start),
        }
    }

    /// A single name, such as `user` in `.some(user)`. Name resolution decides whether it binds the value or names a type.
    fn at_single_name(&self) -> bool {
        !self.at_identifier("_")
            && matches!(
                self.peek(1).kind,
                TokenKind::CloseParen
                    | TokenKind::Comma
                    | TokenKind::Pipe
                    | TokenKind::FatArrow
                    | TokenKind::If
            )
    }

    /// A number, string, character or boolean. `Float` literals are reported, because comparing them for equality is rarely intended.
    /// Does not parse a full expression:
    /// `at_next_arm` tries a pattern in the middle of an arm body, so nested matches would be parsed twice per level.
    fn parse_literal(&mut self) -> Expr {
        let minus = self.eat(TokenKind::Minus);
        let start = minus.map_or(self.current.span, |minus| minus.span);

        let value = match self.current.kind {
            TokenKind::Int
            | TokenKind::True
            | TokenKind::False
            | TokenKind::Char { .. }
            | TokenKind::String { .. } => self.parse_atom(),
            TokenKind::Identifier => {
                let path = self.parse_path();
                Expr {
                    span: path.span,
                    kind: ExprKind::Path(path),
                }
            }
            _ => Expr {
                span: start,
                kind: ExprKind::Error,
            },
        };

        let literal = match minus {
            Some(minus) => Expr {
                span: minus.span.cover(value.span),
                kind: ExprKind::Unary {
                    operator: UnaryOperator {
                        kind: UnaryOperatorKind::Negate,
                        span: minus.span,
                    },
                    operand: Box::new(value),
                },
            },
            None => value,
        };

        let number = match &literal.kind {
            ExprKind::Unary { operand, .. } => &operand.kind,
            kind => kind,
        };

        match number {
            ExprKind::Float(_) => self.error_at(
                INVALID_LITERAL,
                literal.span,
                "a pattern cannot be a `Float`; compare in a guard: `value if value < 0.5 => ...`",
            ),
            ExprKind::Int(_) => {}
            _ if minus.is_some() => self.error_at(
                UNEXPECTED_TOKEN,
                literal.span,
                "expected a number after `-`",
            ),
            _ => {}
        }

        literal
    }

    /// `(Int, String)` is a tuple. `(Map<String, Int>)` and `(Int, String)[]` are types.
    fn at_tuple_pattern(&self) -> bool {
        let mut lexer = self.lexer.clone();
        let mut token = self.current;
        let mut depth = 0_usize;
        let mut has_comma = false;
        loop {
            match token.kind {
                TokenKind::OpenParen
                | TokenKind::OpenBracket
                | TokenKind::OpenBrace
                | TokenKind::Less => depth += 1,
                TokenKind::CloseParen
                | TokenKind::CloseBracket
                | TokenKind::CloseBrace
                | TokenKind::Greater => {
                    depth -= 1;
                    if depth == 0 {
                        return has_comma && lexer.next_token().kind != TokenKind::OpenBracket;
                    }
                }
                TokenKind::Comma if depth == 1 => has_comma = true,
                TokenKind::FatArrow
                | TokenKind::If
                | TokenKind::Semicolon
                | TokenKind::EndOfFile => return has_comma,
                _ => {}
            }

            token = lexer.next_token();
        }
    }
}
