use super::Parser;
use super::expected::Expected;
use crate::frontend::ast::*;
use crate::frontend::token::{Token, TokenKind};

impl Parser<'_> {
    /// `A | B`, the loosest type operator.
    pub(super) fn parse_type(&mut self) -> TypeExpr {
        let first = self.parse_intersection_type();
        self.parse_union_after(first)
    }

    /// The type of a schema field. The rules follow the type, before `| .none`.
    pub(super) fn parse_type_with_rules(&mut self) -> (TypeExpr, Vec<FieldRule>) {
        let first = self.parse_intersection_type();
        let rules = self.parse_field_rules();
        (self.parse_union_after(first), rules)
    }

    fn parse_union_after(&mut self, first: TypeExpr) -> TypeExpr {
        if !self.is_at(TokenKind::Pipe) {
            return first;
        }

        let start = first.span;
        let mut members = vec![first];
        while self.eat(TokenKind::Pipe).is_some() {
            members.push(self.parse_intersection_type());
        }

        TypeExpr {
            kind: TypeExprKind::Union(members),
            span: self.span_from(start),
        }
    }

    pub(super) fn parse_intersection_type(&mut self) -> TypeExpr {
        let first = self.parse_reference_type();
        if !self.is_at(TokenKind::Ampersand) {
            return first;
        }

        let start = first.span;
        let mut members = vec![first];
        while self.eat(TokenKind::Ampersand).is_some() {
            members.push(self.parse_reference_type());
        }

        TypeExpr {
            kind: TypeExprKind::Intersection(members),
            span: self.span_from(start),
        }
    }

    pub(super) fn parse_reference_type(&mut self) -> TypeExpr {
        let start = self.current.span;
        let outer_depth = self.depth;
        self.enter(start);

        let type_expr = if self.eat(TokenKind::Ampersand).is_some() {
            let inner = self.parse_reference_type();
            TypeExpr {
                kind: TypeExprKind::Reference(Box::new(inner)),
                span: self.span_from(start),
            }
        } else {
            self.parse_postfix_type()
        };

        self.depth = outer_depth;
        type_expr
    }

    fn parse_postfix_type(&mut self) -> TypeExpr {
        let start = self.current.span;
        let mut type_expr = self.parse_atom_type();
        while self.eat(TokenKind::OpenBracket).is_some() {
            self.enter(start);
            let kind = if self.eat(TokenKind::CloseBracket).is_some() {
                TypeExprKind::Array(Box::new(type_expr))
            } else {
                let index = self.parse_type();
                self.expect(TokenKind::CloseBracket);

                TypeExprKind::Indexed {
                    target: Box::new(type_expr),
                    index: Box::new(index),
                }
            };

            type_expr = TypeExpr {
                kind,
                span: self.span_from(start),
            };
        }

        type_expr
    }

    fn parse_atom_type(&mut self) -> TypeExpr {
        let start = self.current.span;
        let kind = match self.current.kind {
            TokenKind::Identifier | TokenKind::ColonColon => {
                let path = self.parse_path();

                let arguments = if !self.is_at(TokenKind::Less) {
                    Vec::new()
                } else if self.is_in_cast {
                    self.try_parse_cast_arguments()
                } else {
                    self.parse_type_arguments()
                };

                TypeExprKind::Path { path, arguments }
            }
            TokenKind::Dot => {
                self.advance();
                let name = self.expect_word(Expected::TagName);
                let payload =
                    self.parse_tag_payload(&name, Self::parse_type, |elements, span| TypeExpr {
                        kind: TypeExprKind::Tuple(elements),
                        span,
                    });

                TypeExprKind::Tag { name, payload }
            }
            TokenKind::OpenBrace => TypeExprKind::Duck {
                fields: self.parse_field_decls(),
            },
            TokenKind::Fn => self.parse_function_type(),
            TokenKind::OpenParen => self.parse_tuple_type(),
            TokenKind::Go => {
                self.advance();
                TypeExprKind::Go(self.parse_string_literal())
            }
            TokenKind::TypeOf => {
                self.advance();
                TypeExprKind::TypeOf(self.expect_identifier())
            }
            // `keyof` binds tighter than `[]`: `keyof User[]` is an array of keys.
            TokenKind::KeyOf => {
                self.advance();
                self.enter(start);
                TypeExprKind::KeyOf(Box::new(self.parse_atom_type()))
            }
            TokenKind::Bang => {
                self.advance();
                TypeExprKind::Never
            }
            _ => {
                self.error_expected(Expected::Type);

                if !self.at_closing_token() && !self.is_at(TokenKind::Equals) {
                    self.advance();
                }

                TypeExprKind::Error
            }
        };

        TypeExpr {
            kind,
            span: self.span_from(start),
        }
    }

    /// `a::b::c` or `::a::b`
    pub(super) fn parse_path(&mut self) -> Path {
        let start = self.current.span;
        let is_rooted = self.eat(TokenKind::ColonColon).is_some();
        let mut segments = vec![self.expect_identifier()];
        while self.is_at(TokenKind::ColonColon) && self.peek(1).kind == TokenKind::Identifier {
            self.advance();
            segments.push(self.expect_identifier());
        }

        Path {
            is_rooted,
            segments,
            span: self.span_from(start),
        }
    }

    /// `<T, U>`
    pub(super) fn parse_type_arguments(&mut self) -> Vec<TypeExpr> {
        self.advance();
        self.parse_list(TokenKind::Greater, Self::parse_type)
    }

    /// Splits `>=` and `>>=` where a `>` closes type arguments, as in `let ages: Map<String, Int>=...`.
    pub(super) fn split_greater(&mut self) {
        if matches!(
            self.current.kind,
            TokenKind::GreaterEquals | TokenKind::ShiftRightEquals
        ) {
            let start = self.current.span.start as usize;
            self.current = Token {
                kind: TokenKind::Greater,
                span: self.span(start, start + 1),
            };
            self.lexer.set_position(start + 1);
        }
    }

    /// Tries `<T, U>` in expression position, where `<` may also be a comparison. Resets the parser if it fails.
    pub(super) fn try_parse_type_arguments(&mut self) -> Option<Vec<TypeExpr>> {
        let snapshot = self.snapshot();
        let errors_before = self.error_count;
        let arguments = self.parse_type_arguments();
        if self.error_count == errors_before && !arguments.is_empty() {
            Some(arguments)
        } else {
            self.restore(snapshot);
            None
        }
    }

    /// The type arguments in `value as Opt<Int>`. In `size as Int < limit` there are none.
    fn try_parse_cast_arguments(&mut self) -> Vec<TypeExpr> {
        let snapshot = self.snapshot();
        let arguments = self.try_parse_type_arguments();

        // No value can follow a type, so in `f(a as Int < b, c > 0)` both are comparisons.
        let is_before_value = matches!(
            self.current.kind,
            TokenKind::Identifier
                | TokenKind::OpenParen
                | TokenKind::Int
                | TokenKind::String { .. }
                | TokenKind::FormatString { .. }
                | TokenKind::Char { .. }
                | TokenKind::True
                | TokenKind::False
        );

        match arguments {
            Some(arguments) if !is_before_value => arguments,
            _ => {
                self.restore(snapshot);
                Vec::new()
            }
        }
    }

    fn parse_function_type(&mut self) -> TypeExprKind {
        self.advance();

        let params = match self.expect(TokenKind::OpenParen) {
            Some(_) => self.parse_list(TokenKind::CloseParen, Self::parse_function_type_param),
            None => Vec::new(),
        };

        let return_type = self
            .eat(TokenKind::ThinArrow)
            .map(|_| Box::new(self.parse_type()));
        TypeExprKind::Function {
            params,
            return_type,
        }
    }

    /// `Type` or `name: Type`
    fn parse_function_type_param(&mut self) -> FunctionTypeParam {
        let start = self.current.span;
        let has_name = self.is_at(TokenKind::Identifier) && self.peek(1).kind == TokenKind::Colon;
        let name = has_name.then(|| {
            let name = self.expect_identifier();
            self.advance();
            name
        });

        FunctionTypeParam {
            name,
            type_expr: self.parse_type(),
            span: self.span_from(start),
        }
    }

    fn parse_tuple_type(&mut self) -> TypeExprKind {
        self.advance();

        if self.eat(TokenKind::CloseParen).is_some() {
            return TypeExprKind::Tuple(Vec::new());
        }

        let first = self.parse_type();
        if self.eat(TokenKind::CloseParen).is_some() {
            return TypeExprKind::Parenthesized(Box::new(first));
        }

        let mut elements = vec![first];
        if self.eat(TokenKind::Comma).is_some() {
            elements.extend(self.parse_list(TokenKind::CloseParen, Self::parse_type));
        } else {
            self.expect(TokenKind::CloseParen);
        }

        TypeExprKind::Tuple(elements)
    }
}
