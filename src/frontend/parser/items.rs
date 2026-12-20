use super::Parser;
use super::expected::Expected;
use crate::diagnostics::codes::{self, UNTERMINATED};
use crate::frontend::ast::*;
use crate::frontend::raw_block::{RawBlockKind, find_block_end};
use crate::frontend::token::{Token, TokenKind};

impl Parser<'_> {
    /// Parses items up to `terminator`: the end of the file, or `}` of an inline module.
    pub(super) fn parse_items(&mut self, terminator: TokenKind) -> Vec<Item> {
        let mut items = Vec::new();
        while !self.is_at(terminator) && !self.is_at(TokenKind::EndOfFile) {
            let before = self.current.span.start;
            self.is_recovering = false;
            items.push(self.parse_item());

            if self.is_recovering && !self.is_at(terminator) {
                self.recover_to_item_start();
            }

            if self.current.span.start == before && !self.is_at(TokenKind::EndOfFile) {
                // Skip the token, so that parsing always makes progress.
                self.advance();
            }
        }

        items
    }

    fn take_docs(&mut self) -> Vec<DocComment> {
        let tokens = std::mem::take(&mut self.pending_docs);
        tokens
            .into_iter()
            .map(|token| {
                let text = self.text(token).trim_start_matches('/');
                DocComment {
                    text: text.strip_prefix(' ').unwrap_or(text).trim_end().to_owned(),
                    span: token.span,
                }
            })
            .collect()
    }

    fn parse_item(&mut self) -> Item {
        let docs = self.take_docs();
        let start = docs.first().map_or(self.current.span, |doc| doc.span);
        let private = self.eat(TokenKind::Private).map(|token| token.span);
        if let Some(private) = private
            && matches!(
                self.current.kind,
                TokenKind::Use | TokenKind::Extend | TokenKind::Test | TokenKind::Go
            )
        {
            self.error_at(
                codes::UNEXPECTED_TOKEN,
                private,
                "only definitions with a name can be `private`; remove it here",
            );
        }

        let kind = match self.current.kind {
            TokenKind::Use => self.parse_use(),
            TokenKind::Type => ItemKind::TypeAlias(self.parse_type_alias()),
            TokenKind::Struct | TokenKind::Schema | TokenKind::OpenBracket => {
                ItemKind::Struct(self.parse_struct())
            }
            TokenKind::Fn => ItemKind::Function(self.parse_function()),
            TokenKind::Identifier if self.at_action() => ItemKind::Function(self.parse_function()),
            TokenKind::Extern => ItemKind::Function(self.parse_extern_function()),
            TokenKind::Extend => ItemKind::Extend(self.parse_extend()),
            TokenKind::Component => ItemKind::Component(self.parse_component()),
            TokenKind::Test => ItemKind::Test(self.parse_test()),
            TokenKind::Let | TokenKind::Const => ItemKind::Global(self.parse_global()),
            TokenKind::Module => ItemKind::Module(self.parse_module_item()),
            _ => {
                self.error_expected(Expected::Item);
                self.advance();
                ItemKind::Error
            }
        };

        Item {
            docs,
            private,
            kind,
            span: self.span_from(start),
        }
    }

    /// `action name`. On its own, `action` is an ordinary name.
    fn at_action(&self) -> bool {
        self.at_identifier("action") && self.peek(1).kind == TokenKind::Identifier
    }

    /// `[name, ...] struct` or `[name, ...] schema`. An array can stand in front of neither.
    fn at_attributes(&self) -> bool {
        let mut lexer = self.lexer.clone();
        let mut token = self.current;
        let mut depth = 0_usize;
        loop {
            match token.kind {
                TokenKind::OpenBracket => depth += 1,
                TokenKind::CloseBracket if depth > 1 => depth -= 1,
                TokenKind::CloseBracket => {
                    let next = lexer.next_token().kind;
                    return matches!(next, TokenKind::Struct | TokenKind::Schema);
                }
                TokenKind::Semicolon | TokenKind::OpenBrace | TokenKind::EndOfFile => {
                    return false;
                }
                _ => {}
            }

            token = lexer.next_token();
        }
    }

    fn at_item_start(&self) -> bool {
        self.at_action()
            || (self.is_at(TokenKind::OpenBracket) && self.at_attributes())
            || matches!(
                self.current.kind,
                TokenKind::Use
                    | TokenKind::Type
                    | TokenKind::Struct
                    | TokenKind::Fn
                    | TokenKind::Extern
                    | TokenKind::Extend
                    | TokenKind::Component
                    | TokenKind::Test
                    | TokenKind::Schema
                    | TokenKind::Let
                    | TokenKind::Const
                    | TokenKind::Module
                    | TokenKind::Private
                    | TokenKind::EndOfFile
            )
    }

    fn recover_to_item_start(&mut self) {
        while !self.at_item_start() && !self.is_at(TokenKind::CloseBrace) {
            match self.current.kind {
                TokenKind::OpenBrace | TokenKind::OpenParen | TokenKind::OpenBracket => {
                    self.skip_balanced();
                }
                _ => {
                    self.advance();
                }
            }
        }
    }

    fn parse_use(&mut self) -> ItemKind {
        let start = self.advance().span;
        if self.eat(TokenKind::Go).is_some() {
            let package = self.parse_string_literal();
            let alias = self.eat(TokenKind::As).map(|_| self.expect_identifier());
            self.expect(TokenKind::Semicolon);

            return ItemKind::GoImport(GoImport {
                package,
                alias,
                span: self.span_from(start),
            });
        }

        let path_start = self.current.span;
        let is_rooted = self.eat(TokenKind::ColonColon).is_some();
        let mut segments = vec![self.expect_identifier()];
        let mut group = None;
        while self.eat(TokenKind::ColonColon).is_some() {
            if self.is_at(TokenKind::OpenBrace) {
                self.advance();
                group = Some(self.parse_list(TokenKind::CloseBrace, Self::expect_identifier));
                break;
            }

            segments.push(self.expect_identifier());
        }

        let path = Path {
            is_rooted,
            segments,
            span: self.span_from(path_start),
        };

        self.expect(TokenKind::Semicolon);

        ItemKind::Use(UseItem {
            path,
            group,
            span: self.span_from(start),
        })
    }

    pub(super) fn parse_string_literal(&mut self) -> StringLiteral {
        if let TokenKind::String { .. } = self.current.kind {
            let token = self.advance();
            let value = self.string_value(token);
            return StringLiteral {
                value,
                span: token.span,
            };
        }

        self.error_expected(Expected::Text);

        StringLiteral {
            value: String::new(),
            span: self.span(self.previous_end, self.previous_end),
        }
    }

    fn parse_type_alias(&mut self) -> TypeAlias {
        let start = self.advance().span;
        let name = self.expect_identifier();
        let generics = self.parse_generic_params();
        self.expect(TokenKind::Equals);
        let type_expr = self.parse_type();
        self.expect(TokenKind::Semicolon);

        TypeAlias {
            name,
            generics,
            type_expr,
            span: self.span_from(start),
        }
    }

    fn parse_generic_params(&mut self) -> Vec<GenericParam> {
        if self.eat(TokenKind::Less).is_none() {
            return Vec::new();
        }

        self.parse_list(TokenKind::Greater, |parser| {
            let name = parser.expect_identifier();
            let constraint = parser.eat(TokenKind::Colon).map(|_| parser.parse_type());
            GenericParam {
                span: parser.span_from(name.span),
                name,
                constraint,
            }
        })
    }

    fn parse_struct(&mut self) -> StructItem {
        let start = self.current.span;

        let attributes = if self.is_at(TokenKind::OpenBracket) {
            self.parse_attributes()
        } else {
            Vec::new()
        };

        let is_schema = self.eat(TokenKind::Schema).is_some();
        if !is_schema {
            self.expect(TokenKind::Struct);
        }

        let name = self.expect_identifier();
        let generics = self.parse_generic_params();
        let fields = self.parse_fields(is_schema);
        let methods = self.eat(TokenKind::Impl).map(|_| self.parse_methods());
        StructItem {
            is_schema,
            attributes,
            name,
            generics,
            fields,
            methods,
            span: self.span_from(start),
        }
    }

    fn parse_attributes(&mut self) -> Vec<Attribute> {
        self.advance();

        self.parse_list(TokenKind::CloseBracket, |parser| {
            let name = parser.expect_identifier();

            let arguments = match parser.eat(TokenKind::OpenParen) {
                Some(_) => parser.parse_list(TokenKind::CloseParen, Self::expect_identifier),
                None => Vec::new(),
            };

            Attribute {
                span: parser.span_from(name.span),
                name,
                arguments,
            }
        })
    }

    /// `{ name: Type, ... }`, shared by structs and duck types.
    pub(super) fn parse_field_decls(&mut self) -> Vec<FieldDecl> {
        self.parse_fields(false)
    }

    fn parse_fields(&mut self, with_rules: bool) -> Vec<FieldDecl> {
        let mut fields = Vec::new();
        if self.expect(TokenKind::OpenBrace).is_none() {
            return fields;
        }

        while !self.is_at(TokenKind::CloseBrace) && !self.is_at(TokenKind::EndOfFile) {
            let docs = self.take_docs();
            let name = self.expect_word(Expected::FieldName);
            self.expect(TokenKind::Colon);

            let (type_expr, rules) = if with_rules {
                self.parse_type_with_rules()
            } else {
                (self.parse_type(), Vec::new())
            };

            fields.push(FieldDecl {
                docs,
                span: self.span_from(name.span),
                name,
                type_expr,
                rules,
            });

            if self.eat(TokenKind::Comma).is_none() {
                break;
            }
        }

        if self.expect(TokenKind::CloseBrace).is_none() {
            self.recover_to_close_brace();
        }

        fields
    }

    /// `min: 2, max: 40` in parentheses.
    pub(super) fn parse_field_rules(&mut self) -> Vec<FieldRule> {
        if self.eat(TokenKind::OpenParen).is_none() {
            return Vec::new();
        }

        self.parse_list(TokenKind::CloseParen, |parser| {
            let name = parser.expect_identifier();
            parser.expect(TokenKind::Colon);
            let value = parser.parse_prefix();
            FieldRule {
                span: parser.span_from(name.span),
                name,
                value,
            }
        })
    }

    /// Skips past the `}` that closes the current group.
    fn recover_to_close_brace(&mut self) {
        while !self.is_at(TokenKind::CloseBrace) && !self.is_at(TokenKind::EndOfFile) {
            if matches!(
                self.current.kind,
                TokenKind::OpenBrace | TokenKind::OpenParen | TokenKind::OpenBracket
            ) {
                self.skip_balanced();
            } else {
                self.advance();
            }
        }

        self.eat(TokenKind::CloseBrace);
    }

    fn parse_methods(&mut self) -> Vec<Method> {
        let mut methods = Vec::new();
        if self.expect(TokenKind::OpenBrace).is_none() {
            return methods;
        }

        while !self.is_at(TokenKind::CloseBrace) && !self.is_at(TokenKind::EndOfFile) {
            let docs = self.take_docs();
            let start = docs.first().map_or(self.current.span, |doc| doc.span);
            let private = self.eat(TokenKind::Private).map(|token| token.span);
            let static_keyword = self.eat(TokenKind::Static).map(|token| token.span);

            if !self.is_at(TokenKind::Fn) {
                self.error_expected(Expected::Method);
                self.recover_to_close_brace();
                return methods;
            }

            let function = self.parse_function();
            methods.push(Method {
                docs,
                private,
                static_keyword,
                function,
                span: self.span_from(start),
            });
        }

        self.expect(TokenKind::CloseBrace);
        methods
    }

    fn parse_function(&mut self) -> Function {
        let start = self.current.span;
        let mut function = self.parse_signature();
        function.body = Some(self.parse_block());
        function.span = self.span_from(start);
        function
    }

    /// `extern go fn name<T>(params) -> R;` (ADR 0004).
    fn parse_extern_function(&mut self) -> Function {
        let start = self
            .expect(TokenKind::Extern)
            .map_or(self.current.span, |token| token.span);
        self.expect(TokenKind::Go);
        let mut function = self.parse_signature();
        self.expect(TokenKind::Semicolon);
        function.span = self.span_from(start);
        function
    }

    /// `fn name<T>(params) -> R`, without a body.
    fn parse_signature(&mut self) -> Function {
        let start = self.current.span;
        let is_action = self.at_action();
        if is_action {
            self.advance();
        } else {
            self.expect(TokenKind::Fn);
        }

        let name = self.expect_identifier();
        let generics = self.parse_generic_params();
        let params = self.parse_params();
        let return_type = self.eat(TokenKind::ThinArrow).map(|_| self.parse_type());
        Function {
            is_action,
            name,
            generics,
            params,
            return_type,
            body: None,
            span: self.span_from(start),
        }
    }

    fn parse_params(&mut self) -> Vec<Param> {
        if self.expect(TokenKind::OpenParen).is_none() {
            return Vec::new();
        }

        let params = self.parse_list(TokenKind::CloseParen, Self::parse_param);
        let first_default = params.iter().position(|param| param.default.is_some());
        let after_defaults = params.iter().skip(first_default.unwrap_or(params.len()));
        for param in after_defaults.filter(|param| param.default.is_none()) {
            self.error_at(
                codes::UNEXPECTED_TOKEN,
                param.span,
                "a parameter without a default value cannot follow one with a default value",
            );
        }

        params
    }

    fn parse_param(&mut self) -> Param {
        let name = self.expect_identifier();
        self.expect(TokenKind::Colon);
        let type_expr = self.parse_type();
        let default = self.eat(TokenKind::Equals).map(|_| self.parse_default());
        Param {
            span: self.span_from(name.span),
            name,
            type_expr,
            default,
        }
    }

    /// A default value: a number, string, character, boolean, or a tag without payload.
    fn parse_default(&mut self) -> Expr {
        let value = self.parse_expr();
        let is_literal = match &value.kind {
            ExprKind::Int(_)
            | ExprKind::Float(_)
            | ExprKind::Bool(_)
            | ExprKind::Char(_)
            | ExprKind::String(_) => true,
            ExprKind::Unary { operator, operand } => {
                operator.kind == UnaryOperatorKind::Negate
                    && matches!(operand.kind, ExprKind::Int(_) | ExprKind::Float(_))
            }
            ExprKind::Tag { payload, .. } => payload.is_none(),
            _ => false,
        };

        if !is_literal {
            self.error_at(
                codes::INVALID_LITERAL,
                value.span,
                "a default value must be a literal: a number, text, character, `true`, `false` or a tag without payload",
            );
        }

        value
    }

    fn parse_extend(&mut self) -> ExtendItem {
        let start = self.advance().span;
        let generics = self.parse_generic_params();
        let target = self.parse_type();
        let methods = self.parse_methods();
        ExtendItem {
            generics,
            target,
            methods,
            span: self.span_from(start),
        }
    }

    /// `(props: Type)` or `()`.
    fn parse_props(&mut self) -> Option<Param> {
        self.expect(TokenKind::OpenParen);
        let props = (!self.is_at(TokenKind::CloseParen)).then(|| self.parse_param());
        self.expect(TokenKind::CloseParen);
        props
    }

    fn parse_component(&mut self) -> Component {
        let start = self.advance().span;
        let name = self.expect_identifier();
        let props = self.parse_props();

        if self.at_identifier("tsx") {
            self.advance();
        } else {
            self.error_expected(Expected::Word("tsx"));
        }

        let source = self.parse_raw_block(RawBlockKind::Tsx);
        Component {
            name,
            props,
            source,
            span: self.span_from(start),
        }
    }

    /// The text between the current `{` and the matching `}`.
    pub(super) fn parse_raw_block(&mut self, kind: RawBlockKind) -> RawText {
        if !self.is_at(TokenKind::OpenBrace) {
            self.error_expected(Expected::Token(TokenKind::OpenBrace));

            return RawText {
                text: String::new(),
                span: self.span(self.previous_end, self.previous_end),
            };
        }

        let open = self.current.span.start as usize;
        let limit = self.lexer.end;
        let block_end = find_block_end(self.lexer.source, open, limit, kind);
        let content_end = block_end.map_or(limit, |end| end - 1);
        let text = self.lexer.source[open + 1..content_end].to_owned();

        match block_end {
            Some(end) => {
                self.jump_to(end);
                // Lets later checks see that a block ended here.
                self.consumed[0] = Some(Token {
                    kind: TokenKind::CloseBrace,
                    span: self.span(content_end, end),
                });
            }
            None => {
                let span = self.span(open, open + 1);
                self.error_at(UNTERMINATED, span, "this block is never closed");
                self.jump_to(limit);
            }
        }

        RawText {
            text,
            span: self.span(open + 1, content_end),
        }
    }

    fn parse_test(&mut self) -> TestItem {
        let start = self.advance().span;
        let name = self.parse_string_literal();
        let body = self.parse_block();
        TestItem {
            name,
            body,
            span: self.span_from(start),
        }
    }

    fn parse_global(&mut self) -> Global {
        let keyword = self.advance();
        let name = self.expect_identifier();
        let type_expr = self
            .eat(TokenKind::Colon)
            .is_some()
            .then(|| self.parse_type());
        self.expect(TokenKind::Equals);
        let value = self.parse_expr();
        self.expect(TokenKind::Semicolon);

        Global {
            is_const: keyword.kind == TokenKind::Const,
            keyword: keyword.span,
            name,
            type_expr,
            value,
            span: self.span_from(keyword.span),
        }
    }

    fn parse_module_item(&mut self) -> ModuleItem {
        let start = self.advance().span;
        let name = self.expect_identifier();

        let items = if self.eat(TokenKind::OpenBrace).is_some() {
            self.enter(start);
            let items = self.parse_items(TokenKind::CloseBrace);
            self.depth -= 1;
            self.expect(TokenKind::CloseBrace);
            Some(items)
        } else {
            self.expect(TokenKind::Semicolon);
            None
        };

        ModuleItem {
            name,
            items,
            span: self.span_from(start),
        }
    }
}
