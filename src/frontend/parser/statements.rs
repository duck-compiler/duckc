//! Blocks, statements, `if`, `while`, `for` and `match`.

use super::expected::Expected;
use super::{BraceAfterName, Parser};
use crate::diagnostics::codes::{UNEXPECTED_TOKEN, UNTERMINATED};
use crate::frontend::ast::*;
use crate::frontend::token::TokenKind;

impl Parser<'_> {
    pub(super) fn parse_if(&mut self) -> IfExpr {
        self.advance();
        let condition = self.parse_condition(BraceAfterName::Block);
        let then_block = self.parse_block();

        let else_branch = self.eat(TokenKind::Else).map(|_| {
            let start = self.current.span;

            self.enter(start);
            let kind = if self.is_at(TokenKind::If) {
                ExprKind::If(Box::new(self.parse_if()))
            } else {
                ExprKind::Block(self.parse_block())
            };

            self.depth -= 1;

            Expr {
                kind,
                span: self.span_from(start),
            }
        });

        IfExpr {
            condition,
            then_block,
            else_branch,
        }
    }

    pub(super) fn parse_for(&mut self) -> ForExpr {
        self.advance();
        let binding = self.parse_binding();
        self.expect(TokenKind::In);
        let iterable = self.parse_condition(BraceAfterName::Block);
        let body = self.parse_block();
        ForExpr {
            binding,
            iterable,
            body,
        }
    }

    pub(super) fn parse_match(&mut self) -> MatchExpr {
        self.advance();
        let scrutinee = self.parse_condition(BraceAfterName::Arms);
        let arms = match self.expect(TokenKind::OpenBrace) {
            Some(_) => self.nested(Self::parse_match_arms),
            None => Vec::new(),
        };

        MatchExpr { scrutinee, arms }
    }

    /// The arms up to and including the `}`.
    fn parse_match_arms(&mut self) -> Vec<MatchArm> {
        let mut arms = Vec::new();
        while !self.is_at(TokenKind::CloseBrace) && !self.is_at(TokenKind::EndOfFile) {
            let before = self.current.span.start;
            let arm = self.parse_match_arm();
            let needs_comma = !arm.body.kind.is_block_like();
            arms.push(arm);

            if self.eat(TokenKind::Comma).is_none() {
                if needs_comma && !self.is_at(TokenKind::CloseBrace) {
                    self.error_expected(Expected::CommaOrCloseBrace);
                }

                if self.current.span.start == before {
                    self.advance();
                }
            }
        }

        self.expect(TokenKind::CloseBrace);
        arms
    }

    fn parse_match_arm(&mut self) -> MatchArm {
        let pattern = self.parse_pattern();
        let guard = self.eat(TokenKind::If).map(|_| self.parse_expr());

        self.expect(TokenKind::FatArrow);
        let body = self.parse_arm_body();
        MatchArm {
            span: pattern.span.cover(body.span),
            pattern,
            guard,
            body,
        }
    }

    /// No comma is needed after a block, so the next pattern may follow its `}`:
    /// `.tag(value) =>`, `-1 =>`, `(1, _) =>` and `&User =>` do not continue the body.
    fn parse_arm_body(&mut self) -> Expr {
        if !self.at_block_like_statement() {
            return self.parse_expr();
        }

        let atom = self.parse_atom();
        if self.at_next_arm() {
            return atom;
        }

        let expr = self.parse_postfix(atom);
        self.parse_rest_of_expr(expr)
    }

    fn at_next_arm(&mut self) -> bool {
        if !matches!(
            self.current.kind,
            TokenKind::Dot | TokenKind::Minus | TokenKind::OpenParen | TokenKind::Ampersand
        ) {
            return false;
        }

        let before = self.snapshot();
        self.parse_pattern();
        let is_arm = matches!(self.current.kind, TokenKind::FatArrow | TokenKind::If);
        self.restore(before);
        is_arm
    }

    pub(super) fn parse_block(&mut self) -> Block {
        let start = self.current.span;
        let mut statements = Vec::new();
        let mut tail = None;
        if self.expect(TokenKind::OpenBrace).is_none() {
            return Block {
                statements,
                tail,
                span: self.span(self.previous_end, self.previous_end),
            };
        }

        let outer = std::mem::replace(&mut self.brace_after_name, BraceAfterName::StructLiteral);
        let was_recovering = self.is_recovering;

        while !self.is_at(TokenKind::CloseBrace) && !self.is_at(TokenKind::EndOfFile) {
            if let Some(previous_tail) = tail.take() {
                // It was not the last expression, so its `;` is missing.
                statements.push(expression_statement(*previous_tail, false));
            }

            let before = self.current.span.start;
            let errors_before = self.error_count;
            self.is_recovering = false;

            if self.eat(TokenKind::Semicolon).is_some() {
                continue;
            }

            if matches!(self.current.kind, TokenKind::Let | TokenKind::Const) {
                statements.push(self.parse_let());

                if self.is_recovering {
                    self.skip_rest_of_statement();
                }

                continue;
            }

            let expr = if self.at_block_like_statement() {
                self.parse_block_like_statement()
            } else {
                self.parse_expr()
            };

            if let Some(semicolon) = self.eat(TokenKind::Semicolon) {
                statements.push(Stmt {
                    span: expr.span.cover(semicolon.span),
                    kind: StmtKind::Expr {
                        expr,
                        has_semicolon: true,
                    },
                });
            } else if self.is_at(TokenKind::CloseBrace) || expr.kind.is_block_like() {
                tail = Some(Box::new(expr));

                if self.is_recovering {
                    self.skip_rest_of_statement();
                }
            } else {
                if self.error_count == errors_before && !matches!(expr.kind, ExprKind::Error) {
                    let position = self.span(self.previous_end, self.previous_end);
                    self.error_at(
                        UNEXPECTED_TOKEN,
                        position,
                        format!(
                            "expected `;` after this expression, found {}",
                            self.current.kind.describe()
                        ),
                    );
                }

                statements.push(expression_statement(expr, false));

                if self.current.span.start == before {
                    self.advance();
                }

                self.skip_rest_of_statement();
            }
        }

        self.brace_after_name = outer;

        if self.eat(TokenKind::CloseBrace).is_some() {
            self.is_recovering = was_recovering;
        } else {
            // Another unclosed bracket already swallowed the rest of the file.
            let last = self.diagnostics.last();
            self.is_recovering = last.is_some_and(|last| last.code == UNTERMINATED);
            self.error_expected(Expected::Token(TokenKind::CloseBrace));
        }

        Block {
            statements,
            tail,
            span: self.span_from(start),
        }
    }

    /// A block-like expression at the start of a statement ends at its `}`. A following `-x` or `*p = 1` is a new statement.
    fn at_block_like_statement(&self) -> bool {
        match self.current.kind {
            TokenKind::If | TokenKind::While | TokenKind::For | TokenKind::Match => true,
            TokenKind::OpenBrace => !self.at_duck_literal(),
            TokenKind::Go | TokenKind::Async | TokenKind::Defer => {
                self.peek(1).kind == TokenKind::OpenBrace
            }
            _ => false,
        }
    }

    /// Only `as` and `?`, which cannot start a statement, continue a block-like statement (`go { ... } as String`).
    /// A `.` starts a new expression, even on the same line, because `.none` is a tag.
    fn parse_block_like_statement(&mut self) -> Expr {
        let atom = self.parse_atom();
        if !matches!(self.current.kind, TokenKind::As | TokenKind::Question) {
            return atom;
        }

        let expr = self.parse_postfix(atom);
        self.parse_rest_of_expr(expr)
    }

    /// `name`, `(low, high)` or `{ name, age }`.
    fn parse_binding(&mut self) -> Binding {
        let start = self.current.span;

        let kind = match self.current.kind {
            TokenKind::OpenParen => {
                self.advance();
                self.enter(start);
                let mut elements = self.parse_list(TokenKind::CloseParen, Self::parse_binding);
                self.depth -= 1;

                // `(name)` is just `name`.
                if elements.len() == 1 {
                    return elements.remove(0);
                }

                BindingKind::Tuple(elements)
            }
            TokenKind::OpenBrace => {
                self.advance();
                BindingKind::Fields(self.parse_list(TokenKind::CloseBrace, Self::expect_identifier))
            }
            _ => BindingKind::Name(self.expect_identifier()),
        };

        Binding {
            kind,
            span: self.span_from(start),
        }
    }

    fn parse_let(&mut self) -> Stmt {
        let keyword = self.advance();
        let binding = self.parse_binding();
        let type_expr = self.eat(TokenKind::Colon).map(|_| self.parse_type());
        let value = self.eat(TokenKind::Equals).map(|_| self.parse_expr());
        self.expect(TokenKind::Semicolon);

        Stmt {
            kind: StmtKind::Let(LetStmt {
                is_const: keyword.kind == TokenKind::Const,
                keyword: keyword.span,
                binding,
                type_expr,
                value,
            }),
            span: self.span_from(keyword.span),
        }
    }
}

fn expression_statement(expr: Expr, has_semicolon: bool) -> Stmt {
    Stmt {
        span: expr.span,
        kind: StmtKind::Expr {
            expr,
            has_semicolon,
        },
    }
}
