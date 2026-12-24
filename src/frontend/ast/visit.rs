//! Read-only traversal. Override the `visit_*` methods you need and call the matching `walk_*` function to visit the children.

use super::*;

pub trait Visitor {
    fn visit_item(&mut self, item: &Item) {
        walk_item(self, item);
    }

    fn visit_type(&mut self, type_expr: &TypeExpr) {
        walk_type(self, type_expr);
    }

    fn visit_field(&mut self, field: &FieldDecl) {
        walk_field(self, field);
    }

    fn visit_block(&mut self, block: &Block) {
        walk_block(self, block);
    }

    fn visit_stmt(&mut self, stmt: &Stmt) {
        walk_stmt(self, stmt);
    }

    fn visit_expr(&mut self, expr: &Expr) {
        walk_expr(self, expr);
    }

    fn visit_pattern(&mut self, pattern: &Pattern) {
        walk_pattern(self, pattern);
    }

    fn visit_markup(&mut self, node: &MarkupNode) {
        walk_markup(self, node);
    }

    fn visit_ident(&mut self, ident: &Ident) {
        self.visit_span(ident.span);
    }

    fn visit_path(&mut self, path: &Path) {
        self.visit_span(path.span);

        for segment in &path.segments {
            self.visit_ident(segment);
        }
    }

    /// Called for every node that has a span, including those without a `visit_*` method.
    fn visit_span(&mut self, _span: Span) {}
}

pub fn walk_module<V: Visitor + ?Sized>(visitor: &mut V, module: &Module) {
    visitor.visit_span(module.span);

    for item in &module.items {
        visitor.visit_item(item);
    }
}

pub fn walk_item<V: Visitor + ?Sized>(visitor: &mut V, item: &Item) {
    visitor.visit_span(item.span);

    for doc in &item.docs {
        visitor.visit_span(doc.span);
    }

    match &item.kind {
        ItemKind::Use(use_item) => {
            visitor.visit_span(use_item.span);
            visitor.visit_path(&use_item.path);

            for name in use_item.group.iter().flatten() {
                visitor.visit_ident(name);
            }
        }
        ItemKind::GoImport(import) => {
            visitor.visit_span(import.span);
            visitor.visit_span(import.package.span);

            if let Some(alias) = &import.alias {
                visitor.visit_ident(alias);
            }
        }
        ItemKind::TypeAlias(alias) => {
            visitor.visit_span(alias.span);
            visitor.visit_ident(&alias.name);
            walk_generics(visitor, &alias.generics);
            visitor.visit_type(&alias.type_expr);
        }
        ItemKind::Struct(struct_item) => {
            visitor.visit_span(struct_item.span);

            for attribute in &struct_item.attributes {
                visitor.visit_span(attribute.span);
                visitor.visit_ident(&attribute.name);

                for argument in &attribute.arguments {
                    visitor.visit_ident(argument);
                }
            }

            visitor.visit_ident(&struct_item.name);
            walk_generics(visitor, &struct_item.generics);
            for field in &struct_item.fields {
                visitor.visit_field(field);
            }

            for method in struct_item.methods.iter().flatten() {
                walk_method(visitor, method);
            }
        }
        ItemKind::Function(function) => walk_function(visitor, function),
        ItemKind::Extend(extend) => {
            visitor.visit_span(extend.span);
            walk_generics(visitor, &extend.generics);
            visitor.visit_type(&extend.target);

            for method in &extend.methods {
                walk_method(visitor, method);
            }
        }
        ItemKind::Component(component) => {
            visitor.visit_span(component.span);
            visitor.visit_ident(&component.name);

            if let Some(props) = &component.props {
                walk_param(visitor, props);
            }

            visitor.visit_span(component.source.span);
        }
        ItemKind::Test(test) => {
            visitor.visit_span(test.span);
            visitor.visit_span(test.name.span);
            visitor.visit_block(&test.body);
        }
        ItemKind::Global(global) => {
            visitor.visit_span(global.span);
            visitor.visit_ident(&global.name);

            if let Some(type_expr) = &global.type_expr {
                visitor.visit_type(type_expr);
            }

            visitor.visit_expr(&global.value);
        }
        ItemKind::Module(module) => {
            visitor.visit_span(module.span);
            visitor.visit_ident(&module.name);

            for item in module.items.iter().flatten() {
                visitor.visit_item(item);
            }
        }
        ItemKind::Error => {}
    }
}

fn walk_generics<V: Visitor + ?Sized>(visitor: &mut V, generics: &[GenericParam]) {
    for generic in generics {
        visitor.visit_span(generic.span);
        visitor.visit_ident(&generic.name);

        if let Some(constraint) = &generic.constraint {
            visitor.visit_type(constraint);
        }
    }
}

pub fn walk_field<V: Visitor + ?Sized>(visitor: &mut V, field: &FieldDecl) {
    visitor.visit_span(field.span);

    for doc in &field.docs {
        visitor.visit_span(doc.span);
    }

    visitor.visit_ident(&field.name);
    visitor.visit_type(&field.type_expr);

    for rule in &field.rules {
        visitor.visit_span(rule.span);
        visitor.visit_ident(&rule.name);
        visitor.visit_expr(&rule.value);
    }
}

fn walk_param<V: Visitor + ?Sized>(visitor: &mut V, param: &Param) {
    visitor.visit_span(param.span);
    visitor.visit_ident(&param.name);
    visitor.visit_type(&param.type_expr);

    if let Some(default) = &param.default {
        visitor.visit_expr(default);
    }
}

fn walk_method<V: Visitor + ?Sized>(visitor: &mut V, method: &Method) {
    visitor.visit_span(method.span);

    for doc in &method.docs {
        visitor.visit_span(doc.span);
    }

    if let Some(keyword) = method.static_keyword {
        visitor.visit_span(keyword);
    }

    walk_function(visitor, &method.function);
}

pub fn walk_function<V: Visitor + ?Sized>(visitor: &mut V, function: &Function) {
    visitor.visit_span(function.span);
    visitor.visit_ident(&function.name);
    walk_generics(visitor, &function.generics);

    for param in &function.params {
        walk_param(visitor, param);
    }

    if let Some(return_type) = &function.return_type {
        visitor.visit_type(return_type);
    }

    if let Some(body) = &function.body {
        visitor.visit_block(body);
    }
}

pub fn walk_type<V: Visitor + ?Sized>(visitor: &mut V, type_expr: &TypeExpr) {
    visitor.visit_span(type_expr.span);

    match &type_expr.kind {
        TypeExprKind::Path { path, arguments } => {
            visitor.visit_path(path);

            for argument in arguments {
                visitor.visit_type(argument);
            }
        }
        TypeExprKind::Tag { name, payload } => {
            visitor.visit_ident(name);

            if let Some(payload) = payload {
                visitor.visit_type(payload);
            }
        }
        TypeExprKind::Duck { fields } => {
            for field in fields {
                visitor.visit_field(field);
            }
        }
        TypeExprKind::Function {
            params,
            return_type,
        } => {
            for param in params {
                visitor.visit_span(param.span);

                if let Some(name) = &param.name {
                    visitor.visit_ident(name);
                }

                visitor.visit_type(&param.type_expr);
            }

            if let Some(return_type) = return_type {
                visitor.visit_type(return_type);
            }
        }
        TypeExprKind::Tuple(elements)
        | TypeExprKind::Union(elements)
        | TypeExprKind::Intersection(elements) => {
            for element in elements {
                visitor.visit_type(element);
            }
        }
        TypeExprKind::Parenthesized(inner)
        | TypeExprKind::Array(inner)
        | TypeExprKind::Reference(inner)
        | TypeExprKind::KeyOf(inner) => visitor.visit_type(inner),
        TypeExprKind::Indexed { target, index } => {
            visitor.visit_type(target);
            visitor.visit_type(index);
        }
        TypeExprKind::Go(name) => visitor.visit_span(name.span),
        TypeExprKind::TypeOf(name) => visitor.visit_ident(name),
        TypeExprKind::Never | TypeExprKind::Error => {}
    }
}

pub fn walk_block<V: Visitor + ?Sized>(visitor: &mut V, block: &Block) {
    visitor.visit_span(block.span);

    for stmt in &block.statements {
        visitor.visit_stmt(stmt);
    }

    if let Some(tail) = &block.tail {
        visitor.visit_expr(tail);
    }
}

pub fn walk_binding<V: Visitor + ?Sized>(visitor: &mut V, binding: &Binding) {
    visitor.visit_span(binding.span);

    for name in binding.names() {
        visitor.visit_ident(name);
    }
}

pub fn walk_stmt<V: Visitor + ?Sized>(visitor: &mut V, stmt: &Stmt) {
    visitor.visit_span(stmt.span);

    match &stmt.kind {
        StmtKind::Let(let_stmt) => {
            walk_binding(visitor, &let_stmt.binding);

            if let Some(type_expr) = &let_stmt.type_expr {
                visitor.visit_type(type_expr);
            }

            if let Some(value) = &let_stmt.value {
                visitor.visit_expr(value);
            }
        }
        StmtKind::Expr { expr, .. } => visitor.visit_expr(expr),
    }
}

pub fn walk_expr<V: Visitor + ?Sized>(visitor: &mut V, expr: &Expr) {
    visitor.visit_span(expr.span);

    match &expr.kind {
        ExprKind::Int(_)
        | ExprKind::Float(_)
        | ExprKind::Bool(_)
        | ExprKind::Char(_)
        | ExprKind::String(_)
        | ExprKind::Break
        | ExprKind::Continue
        | ExprKind::Error => {}
        ExprKind::FormatString(parts) => {
            for part in parts {
                match part {
                    FormatPart::Text { span, .. } => visitor.visit_span(*span),
                    FormatPart::Expr(inner) => visitor.visit_expr(inner),
                }
            }
        }
        ExprKind::Markup(node) => visitor.visit_markup(node),
        ExprKind::Path(path) => {
            visitor.visit_path(path);
        }
        ExprKind::Tag { name, payload } => {
            visitor.visit_ident(name);

            if let Some(payload) = payload {
                visitor.visit_expr(payload);
            }
        }
        ExprKind::Tuple(elements) | ExprKind::Array(elements) => {
            for element in elements {
                visitor.visit_expr(element);
            }
        }
        ExprKind::Duck(fields) => walk_field_inits(visitor, fields),
        ExprKind::Struct {
            path,
            type_arguments,
            fields,
        } => {
            visitor.visit_path(path);

            for argument in type_arguments {
                visitor.visit_type(argument);
            }

            walk_field_inits(visitor, fields);
        }
        ExprKind::Block(block) => visitor.visit_block(block),
        ExprKind::Lambda(lambda) => {
            for param in &lambda.params {
                visitor.visit_span(param.span);
                visitor.visit_ident(&param.name);

                if let Some(type_expr) = &param.type_expr {
                    visitor.visit_type(type_expr);
                }
            }

            if let Some(return_type) = &lambda.return_type {
                visitor.visit_type(return_type);
            }

            visitor.visit_block(&lambda.body);
        }
        ExprKind::If(if_expr) => {
            visitor.visit_expr(&if_expr.condition);
            visitor.visit_block(&if_expr.then_block);

            if let Some(else_branch) = &if_expr.else_branch {
                visitor.visit_expr(else_branch);
            }
        }
        ExprKind::While { condition, body } => {
            visitor.visit_expr(condition);
            visitor.visit_block(body);
        }
        ExprKind::For(for_expr) => {
            walk_binding(visitor, &for_expr.binding);
            visitor.visit_expr(&for_expr.iterable);
            visitor.visit_block(&for_expr.body);
        }
        ExprKind::Match(match_expr) => {
            visitor.visit_expr(&match_expr.scrutinee);

            for arm in &match_expr.arms {
                visitor.visit_span(arm.span);
                visitor.visit_pattern(&arm.pattern);

                if let Some(guard) = &arm.guard {
                    visitor.visit_expr(guard);
                }

                visitor.visit_expr(&arm.body);
            }
        }
        ExprKind::Unary { operator, operand } => {
            visitor.visit_span(operator.span);
            visitor.visit_expr(operand);
        }
        ExprKind::Binary {
            operator,
            left,
            right,
        } => {
            visitor.visit_expr(left);
            visitor.visit_span(operator.span);
            visitor.visit_expr(right);
        }
        ExprKind::Assign {
            operator,
            target,
            value,
        } => {
            visitor.visit_expr(target);
            visitor.visit_span(operator.span);
            visitor.visit_expr(value);
        }
        ExprKind::Pipe { value, call } => {
            visitor.visit_expr(value);
            visitor.visit_expr(call);
        }
        ExprKind::Call {
            callee,
            type_arguments,
            arguments,
        } => {
            visitor.visit_expr(callee);

            for argument in type_arguments {
                visitor.visit_type(argument);
            }

            for argument in arguments {
                visitor.visit_expr(argument);
            }
        }
        ExprKind::Index { target, index } => {
            visitor.visit_expr(target);
            visitor.visit_expr(index);
        }
        ExprKind::Field { target, field } => {
            visitor.visit_expr(target);
            visitor.visit_ident(field);
        }
        ExprKind::Cast { value, type_expr } => {
            visitor.visit_expr(value);
            visitor.visit_type(type_expr);
        }
        ExprKind::Return(value) => {
            if let Some(value) = value {
                visitor.visit_expr(value);
            }
        }
        ExprKind::Try(inner)
        | ExprKind::Defer(inner)
        | ExprKind::Async(inner)
        | ExprKind::Parenthesized(inner) => visitor.visit_expr(inner),
        ExprKind::GoBlock(source) => visitor.visit_span(source.span),
    }
}

fn walk_field_inits<V: Visitor + ?Sized>(visitor: &mut V, fields: &[FieldInit]) {
    for field in fields {
        visitor.visit_span(field.span);
        visitor.visit_ident(&field.name);
        visitor.visit_expr(&field.value);
    }
}

pub fn walk_pattern<V: Visitor + ?Sized>(visitor: &mut V, pattern: &Pattern) {
    visitor.visit_span(pattern.span);

    match &pattern.kind {
        PatternKind::Wildcard | PatternKind::Error => {}
        PatternKind::Name(name) => visitor.visit_ident(name),
        PatternKind::TypedBinding { name, type_expr } => {
            visitor.visit_ident(name);
            visitor.visit_type(type_expr);
        }
        PatternKind::Tag { name, payload } => {
            visitor.visit_ident(name);

            if let Some(payload) = payload {
                visitor.visit_pattern(payload);
            }
        }
        PatternKind::Literal(literal) => visitor.visit_expr(literal),
        PatternKind::Tuple(patterns) | PatternKind::Alternatives(patterns) => {
            for pattern in patterns {
                visitor.visit_pattern(pattern);
            }
        }
        PatternKind::Type(type_expr) => visitor.visit_type(type_expr),
    }
}

pub fn walk_markup<V: Visitor + ?Sized>(visitor: &mut V, node: &MarkupNode) {
    match node {
        MarkupNode::Text { span, .. } | MarkupNode::Declaration { span, .. } => {
            visitor.visit_span(*span);
        }
        MarkupNode::Expr(inner) => visitor.visit_expr(inner),
        MarkupNode::Fragment { children, span } => {
            visitor.visit_span(*span);

            for child in children {
                visitor.visit_markup(child);
            }
        }
        MarkupNode::Element(element) => {
            visitor.visit_span(element.span);
            visitor.visit_ident(&element.name);

            for attribute in &element.attributes {
                visitor.visit_span(attribute.span);
                visitor.visit_ident(&attribute.name);

                match &attribute.value {
                    None => {}
                    Some(MarkupAttributeValue::Text(text)) => visitor.visit_span(text.span),
                    Some(MarkupAttributeValue::Expr(value)) => visitor.visit_expr(value),
                }
            }

            for child in &element.children {
                visitor.visit_markup(child);
            }

            if let Some(closing) = &element.closing_name {
                visitor.visit_ident(closing);
            }
        }
    }
}
