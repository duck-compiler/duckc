//! The syntax tree of one Duck file.
//! Nothing is desugared and parentheses are kept, so the formatter and the language server can reproduce the source.
//! Syntax errors leave `Error` nodes in the tree.

pub mod visit;

use crate::source::{Span, Symbol, Symbols};

#[derive(Clone, PartialEq, Debug)]
pub struct Module {
    pub items: Vec<Item>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Ident {
    pub name: Symbol,
    pub span: Span,
}

/// `.none`, which is `null` in JSON (ADR 0018).
pub const NONE_TAG: &str = "none";

/// `.undefined`, a field that is absent from JSON (ADR 0017).
pub const UNDEFINED_TAG: &str = "undefined";

/// `a::b::c`, or `::a::b` when `is_rooted`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Path {
    pub is_rooted: bool,
    pub segments: Vec<Ident>,
    pub span: Span,
}

impl Path {
    pub fn of_name(name: &Ident) -> Self {
        Self {
            is_rooted: false,
            segments: vec![name.clone()],
            span: name.span,
        }
    }

    /// The path in a tag name such as `Card`, `ui::Card` or `::ui::Card`.
    /// Returns `None` for HTML elements, which start with a lowercase letter.
    /// The parser has already interned every segment.
    pub fn of_tag(tag: &Ident, symbols: &Symbols) -> Option<Self> {
        let text = symbols.text(tag.name);
        let is_rooted = text.starts_with("::");

        if !text.contains("::") && !text.starts_with(|first: char| first.is_ascii_uppercase()) {
            return None;
        }

        let mut start = tag.span.start + if is_rooted { 2 } else { 0 };
        let mut segments = Vec::new();
        for segment in text.trim_start_matches("::").split("::") {
            let end = start + segment.len() as u32;
            segments.push(Ident {
                name: symbols.find(segment).unwrap_or(Symbol::EMPTY),
                span: Span::new(tag.span.file, start, end),
            });

            start = end + 2;
        }

        Some(Self {
            is_rooted,
            segments,
            span: tag.span,
        })
    }
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct DocComment {
    /// The text after `///`, without the leading space.
    pub text: String,
    pub span: Span,
}

#[derive(Clone, PartialEq, Eq, Debug)]
pub struct StringLiteral {
    pub value: String,
    pub span: Span,
}

/// Text that Duck does not parse: the body of `go { ... }` or `tsx { ... }`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct RawText {
    pub text: String,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Item {
    pub docs: Vec<DocComment>,
    /// The span of `private`.
    pub private: Option<Span>,
    pub kind: ItemKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum ItemKind {
    Use(UseItem),
    GoImport(GoImport),
    TypeAlias(TypeAlias),
    Struct(StructItem),
    Function(Function),
    Extend(ExtendItem),
    Component(Component),
    Test(TestItem),
    Global(Global),
    Module(ModuleItem),
    Error,
}

/// `use std::io::println;`, `use ::root::thing;` or `use std::{a, b};`.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct UseItem {
    pub path: Path,
    /// The names of a group import (`use std::{a, b};`).
    pub group: Option<Vec<Ident>>,
    pub span: Span,
}

/// `use go "net/http" as http;`
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct GoImport {
    pub package: StringLiteral,
    pub alias: Option<Ident>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct TypeAlias {
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    pub type_expr: TypeExpr,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct GenericParam {
    pub name: Ident,
    pub constraint: Option<TypeExpr>,
    pub span: Span,
}

/// A struct or a schema, which is a struct whose fields have rules (ADR 0010).
#[derive(Clone, PartialEq, Debug)]
pub struct StructItem {
    pub is_schema: bool,
    pub attributes: Vec<Attribute>,
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    pub fields: Vec<FieldDecl>,
    /// `None` without an `impl { ... }` block, so the formatter can tell it from an empty one.
    pub methods: Option<Vec<Method>>,
    pub span: Span,
}

/// `auto(Eq, Hash)` inside `[ ... ]` before a struct.
#[derive(Clone, PartialEq, Eq, Debug)]
pub struct Attribute {
    pub name: Ident,
    pub arguments: Vec<Ident>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct FieldDecl {
    pub docs: Vec<DocComment>,
    pub name: Ident,
    pub type_expr: TypeExpr,
    pub rules: Vec<FieldRule>,
    /// Starts at the name, not at `docs`.
    pub span: Span,
}

/// `min: 2`; the value is a literal.
#[derive(Clone, PartialEq, Debug)]
pub struct FieldRule {
    pub name: Ident,
    pub value: Expr,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Method {
    pub docs: Vec<DocComment>,
    /// The span of `private`.
    pub private: Option<Span>,
    /// The span of `static`, if present.
    pub static_keyword: Option<Span>,
    pub function: Function,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Function {
    /// Declared with `action`, so pages can call it (ADR 0011).
    pub is_action: bool,
    pub name: Ident,
    pub generics: Vec<GenericParam>,
    pub params: Vec<Param>,
    pub return_type: Option<TypeExpr>,
    /// `None` for `extern go fn ...;`, which is implemented in a companion Go file (ADR 0004).
    pub body: Option<Block>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Param {
    pub name: Ident,
    pub type_expr: TypeExpr,
    /// The default value. Only trailing parameters can have one.
    pub default: Option<Expr>,
    pub span: Span,
}

/// `extend Type with impl { ... }`, or `extend<T> Type<T> with impl { ... }` for every `T`.
#[derive(Clone, PartialEq, Debug)]
pub struct ExtendItem {
    pub generics: Vec<GenericParam>,
    pub target: TypeExpr,
    pub methods: Vec<Method>,
    pub span: Span,
}

/// `component Name(props: T) tsx { ... }`
#[derive(Clone, PartialEq, Debug)]
pub struct Component {
    pub name: Ident,
    pub props: Option<Param>,
    pub source: RawText,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct TestItem {
    pub name: StringLiteral,
    pub body: Block,
    pub span: Span,
}

/// A top-level `let` or `const` with mandatory type.
#[derive(Clone, PartialEq, Debug)]
pub struct Global {
    pub is_const: bool,
    pub keyword: Span,
    pub name: Ident,
    /// Optional if the value is a literal: `const LIMIT = 3;`.
    pub type_expr: Option<TypeExpr>,
    pub value: Expr,
    pub span: Span,
}

/// `module name;` (the compiler session loads the file) or `module name { ... }`.
#[derive(Clone, PartialEq, Debug)]
pub struct ModuleItem {
    pub name: Ident,
    pub items: Option<Vec<Item>>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct TypeExpr {
    pub kind: TypeExprKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum TypeExprKind {
    /// `Int`, `std::Opt<T>`; built-in types are paths too.
    Path {
        path: Path,
        arguments: Vec<TypeExpr>,
    },
    /// `.none` or `.some(T)`
    Tag {
        name: Ident,
        payload: Option<Box<TypeExpr>>,
    },
    /// `{ x: Int }`
    Duck {
        fields: Vec<FieldDecl>,
    },
    Function {
        params: Vec<FunctionTypeParam>,
        return_type: Option<Box<TypeExpr>>,
    },
    Tuple(Vec<TypeExpr>),
    Parenthesized(Box<TypeExpr>),
    Array(Box<TypeExpr>),
    /// `T[0]` or `T[.tag]`
    Indexed {
        target: Box<TypeExpr>,
        index: Box<TypeExpr>,
    },
    Union(Vec<TypeExpr>),
    Intersection(Vec<TypeExpr>),
    Reference(Box<TypeExpr>),
    /// `go "http.Request"`
    Go(StringLiteral),
    TypeOf(Ident),
    KeyOf(Box<TypeExpr>),
    Never,
    Error,
}

#[derive(Clone, PartialEq, Debug)]
pub struct FunctionTypeParam {
    pub name: Option<Ident>,
    pub type_expr: TypeExpr,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Block {
    pub statements: Vec<Stmt>,
    /// The final expression without `;`, which is the value of the block.
    pub tail: Option<Box<Expr>>,
    pub span: Span,
}

impl Expr {
    /// `7` or `-7`, which can take any number type.
    pub fn is_int_literal(&self) -> bool {
        match &self.kind {
            ExprKind::Int(_) => true,
            ExprKind::Unary { operator, operand } => {
                operator.kind == UnaryOperatorKind::Negate && operand.is_int_literal()
            }
            _ => false,
        }
    }

    /// Whether the expression contains a `[]`, whose element type depends on the context.
    pub fn has_empty_array(&self) -> bool {
        match &self.kind {
            ExprKind::Array(elements) => {
                elements.is_empty() || elements.iter().any(Expr::has_empty_array)
            }
            ExprKind::Tuple(elements) => elements.iter().any(Expr::has_empty_array),
            ExprKind::Duck(fields) => fields.iter().any(|field| field.value.has_empty_array()),
            ExprKind::Tag { payload, .. } => payload
                .as_ref()
                .is_some_and(|payload| payload.has_empty_array()),
            ExprKind::Parenthesized(inner) => inner.has_empty_array(),
            ExprKind::Block(block) => block.has_empty_array(),
            _ => false,
        }
    }
}

impl Block {
    /// Whether the block is just a value with an empty array in it, like `{ [] }`.
    pub fn has_empty_array(&self) -> bool {
        self.statements.is_empty()
            && self
                .tail
                .as_ref()
                .is_some_and(|tail| tail.has_empty_array())
    }

    /// Reads `{ name }` as `{ name: name }`. The type checker does this where a duck with that field is expected.
    pub fn as_field_shorthand(&self) -> Option<FieldInit> {
        let tail = self.tail.as_deref()?;
        let ExprKind::Path(path) = &tail.kind else {
            return None;
        };

        let [name] = path.segments.as_slice() else {
            return None;
        };

        (self.statements.is_empty() && !path.is_rooted).then(|| FieldInit {
            name: name.clone(),
            value: tail.clone(),
            span: tail.span,
        })
    }
}

#[derive(Clone, PartialEq, Debug)]
pub struct Stmt {
    pub kind: StmtKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum StmtKind {
    Let(LetStmt),
    /// An expression statement. Block-like expressions (`if`, `while`, ...) may omit the `;`.
    Expr {
        expr: Expr,
        has_semicolon: bool,
    },
}

#[derive(Clone, PartialEq, Debug)]
pub struct LetStmt {
    pub is_const: bool,
    pub keyword: Span,
    pub binding: Binding,
    pub type_expr: Option<TypeExpr>,
    pub value: Option<Expr>,
}

/// What `let`, `const` and `for` bind: a name or a destructured value.
/// Unlike a `match` pattern, it always matches.
#[derive(Clone, PartialEq, Debug)]
pub struct Binding {
    pub kind: BindingKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum BindingKind {
    /// `name`, or `_` for an unused value.
    Name(Ident),
    /// `(low, high)`
    Tuple(Vec<Binding>),
    /// `{ name, age }`
    Fields(Vec<Ident>),
}

impl Binding {
    pub fn names(&self) -> Vec<&Ident> {
        match &self.kind {
            BindingKind::Name(name) => vec![name],
            BindingKind::Tuple(elements) => elements.iter().flat_map(Binding::names).collect(),
            BindingKind::Fields(fields) => fields.iter().collect(),
        }
    }

    pub fn as_name(&self) -> Option<&Ident> {
        match &self.kind {
            BindingKind::Name(name) => Some(name),
            BindingKind::Tuple(_) | BindingKind::Fields(_) => None,
        }
    }
}

#[derive(Clone, PartialEq, Debug)]
pub struct Expr {
    pub kind: ExprKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum ExprKind {
    Int(u64),
    Float(f64),
    Bool(bool),
    Char(char),
    String(String),
    FormatString(Vec<FormatPart>),
    Path(Path),
    Tag {
        name: Ident,
        payload: Option<Box<Expr>>,
    },
    Tuple(Vec<Expr>),
    Array(Vec<Expr>),
    Duck(Vec<FieldInit>),
    Struct {
        path: Path,
        type_arguments: Vec<TypeExpr>,
        fields: Vec<FieldInit>,
    },
    Block(Block),
    Lambda(Box<Lambda>),
    If(Box<IfExpr>),
    While {
        condition: Box<Expr>,
        body: Block,
    },
    For(Box<ForExpr>),
    Match(Box<MatchExpr>),
    Unary {
        operator: UnaryOperator,
        operand: Box<Expr>,
    },
    Binary {
        operator: BinaryOperator,
        left: Box<Expr>,
        right: Box<Expr>,
    },
    Assign {
        operator: AssignOperator,
        target: Box<Expr>,
        value: Box<Expr>,
    },
    /// `value -> function(args)` passes `value` as the first argument of the call.
    Pipe {
        value: Box<Expr>,
        call: Box<Expr>,
    },
    Call {
        callee: Box<Expr>,
        type_arguments: Vec<TypeExpr>,
        arguments: Vec<Expr>,
    },
    Index {
        target: Box<Expr>,
        index: Box<Expr>,
    },
    /// `value.name`, or `value.0` for tuples, where the name is the digits.
    Field {
        target: Box<Expr>,
        field: Ident,
    },
    /// `value?` (ADR 0001)
    Try(Box<Expr>),
    Cast {
        value: Box<Expr>,
        type_expr: TypeExpr,
    },
    Return(Option<Box<Expr>>),
    Break,
    Continue,
    /// `defer f()` or `defer { ... }`
    Defer(Box<Expr>),
    /// `async f()` or `async { ... }`
    Async(Box<Expr>),
    GoBlock(RawText),
    /// One element, fragment or declaration (ADR 0006).
    Markup(Box<MarkupNode>),
    Parenthesized(Box<Expr>),
    Error,
}

#[derive(Clone, PartialEq, Debug)]
pub enum FormatPart {
    Text { text: String, span: Span },
    Expr(Expr),
}

#[derive(Clone, PartialEq, Debug)]
pub enum MarkupNode {
    Element(MarkupElement),
    Fragment {
        children: Vec<MarkupNode>,
        span: Span,
    },
    /// Text between tags with `\{` resolved, or the raw content of `<script>` and `<style>`.
    Text {
        text: String,
        span: Span,
    },
    /// `{ expr }` between tags.
    Expr(Expr),
    /// `<!doctype html>` or `<!-- comment -->`, kept verbatim.
    Declaration {
        text: String,
        span: Span,
    },
}

/// `<name attributes>children</name>`.
/// A path or a name that starts with an uppercase letter refers to a function or component (`Path::of_tag`).
#[derive(Clone, PartialEq, Debug)]
pub struct MarkupElement {
    pub name: Ident,
    pub attributes: Vec<MarkupAttribute>,
    pub children: Vec<MarkupNode>,
    /// `<name />`. Void elements such as `<br>` have neither this nor a closing tag.
    pub self_closing: bool,
    pub closing_name: Option<Ident>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct MarkupAttribute {
    pub name: Ident,
    pub value: Option<MarkupAttributeValue>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum MarkupAttributeValue {
    /// `name="text"`, `name='text'` or `name=text`.
    Text(StringLiteral),
    Expr(Expr),
}

impl MarkupElement {
    /// The content of these HTML elements is raw text without interpolation or tags.
    pub fn has_raw_text(&self, symbols: &Symbols) -> bool {
        let name = symbols.text(self.name.name);
        !self.is_component(symbols)
            && (name.eq_ignore_ascii_case("script") || name.eq_ignore_ascii_case("style"))
    }

    /// Whether the tag refers to a function or component rather than an HTML element.
    pub fn is_component(&self, symbols: &Symbols) -> bool {
        Path::of_tag(&self.name, symbols).is_some()
    }

    /// `Card` in `<ui::Card />`.
    pub fn callee(&self, symbols: &Symbols) -> Ident {
        let path = Path::of_tag(&self.name, symbols);
        path.and_then(|mut path| path.segments.pop())
            .unwrap_or_else(|| self.name.clone())
    }
}

#[derive(Clone, PartialEq, Debug)]
pub struct FieldInit {
    pub name: Ident,
    pub value: Expr,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Lambda {
    pub params: Vec<LambdaParam>,
    pub return_type: Option<TypeExpr>,
    pub body: Block,
}

#[derive(Clone, PartialEq, Debug)]
pub struct LambdaParam {
    pub name: Ident,
    pub type_expr: Option<TypeExpr>,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct IfExpr {
    pub condition: Expr,
    pub then_block: Block,
    /// Either an `ExprKind::Block` or, for `else if`, an `ExprKind::If`.
    pub else_branch: Option<Expr>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct ForExpr {
    pub binding: Binding,
    pub iterable: Expr,
    pub body: Block,
}

#[derive(Clone, PartialEq, Debug)]
pub struct MatchExpr {
    pub scrutinee: Expr,
    pub arms: Vec<MatchArm>,
}

#[derive(Clone, PartialEq, Debug)]
pub struct MatchArm {
    pub pattern: Pattern,
    pub guard: Option<Expr>,
    pub body: Expr,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub struct Pattern {
    pub kind: PatternKind,
    pub span: Span,
}

#[derive(Clone, PartialEq, Debug)]
pub enum PatternKind {
    /// `_`
    Wildcard,
    /// Either binds the value or names a type. Name resolution decides.
    Name(Ident),
    /// `number: Int`
    TypedBinding {
        name: Ident,
        type_expr: TypeExpr,
    },
    /// `.none` or `.some(pattern)`
    Tag {
        name: Ident,
        payload: Option<Box<Pattern>>,
    },
    /// `Int[]`: the members of that type.
    Type(TypeExpr),
    /// A literal such as `1`, `-1`, `"text"`, `'c'` or `true` (ADR 0008).
    Literal(Box<Expr>),
    /// `(pattern, pattern)`
    Tuple(Vec<Pattern>),
    /// `pattern | pattern`. The alternatives cannot bind names.
    Alternatives(Vec<Pattern>),
    Error,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct UnaryOperator {
    pub kind: UnaryOperatorKind,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum UnaryOperatorKind {
    Not,
    Negate,
    BitNot,
    Deref,
    Reference,
}

impl UnaryOperatorKind {
    pub fn symbol(self) -> &'static str {
        match self {
            UnaryOperatorKind::Not => "!",
            UnaryOperatorKind::Negate => "-",
            UnaryOperatorKind::BitNot => "~",
            UnaryOperatorKind::Deref => "*",
            UnaryOperatorKind::Reference => "&",
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct BinaryOperator {
    pub kind: BinaryOperatorKind,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum BinaryOperatorKind {
    Or,
    And,
    Equal,
    NotEqual,
    Less,
    LessEqual,
    Greater,
    GreaterEqual,
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    BitAnd,
    BitOr,
    BitXor,
    ShiftLeft,
    ShiftRight,
    /// `start..end`, without `end`.
    Range,
}

impl BinaryOperatorKind {
    pub fn symbol(self) -> &'static str {
        match self {
            BinaryOperatorKind::Or => "or",
            BinaryOperatorKind::And => "and",
            BinaryOperatorKind::Equal => "==",
            BinaryOperatorKind::NotEqual => "!=",
            BinaryOperatorKind::Less => "<",
            BinaryOperatorKind::LessEqual => "<=",
            BinaryOperatorKind::Greater => ">",
            BinaryOperatorKind::GreaterEqual => ">=",
            BinaryOperatorKind::Add => "+",
            BinaryOperatorKind::Subtract => "-",
            BinaryOperatorKind::Multiply => "*",
            BinaryOperatorKind::Divide => "/",
            BinaryOperatorKind::Remainder => "%",
            BinaryOperatorKind::BitAnd => "&",
            BinaryOperatorKind::BitOr => "|",
            BinaryOperatorKind::BitXor => "^",
            BinaryOperatorKind::ShiftLeft => "<<",
            BinaryOperatorKind::ShiftRight => ">>",
            BinaryOperatorKind::Range => "..",
        }
    }
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct AssignOperator {
    pub kind: AssignOperatorKind,
    pub span: Span,
}

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum AssignOperatorKind {
    Assign,
    Add,
    Subtract,
    Multiply,
    Divide,
    Remainder,
    ShiftLeft,
    ShiftRight,
}

impl AssignOperatorKind {
    /// `+` for `+=`, `None` for `=`.
    pub fn binary(self) -> Option<BinaryOperatorKind> {
        match self {
            AssignOperatorKind::Assign => None,
            AssignOperatorKind::Add => Some(BinaryOperatorKind::Add),
            AssignOperatorKind::Subtract => Some(BinaryOperatorKind::Subtract),
            AssignOperatorKind::Multiply => Some(BinaryOperatorKind::Multiply),
            AssignOperatorKind::Divide => Some(BinaryOperatorKind::Divide),
            AssignOperatorKind::Remainder => Some(BinaryOperatorKind::Remainder),
            AssignOperatorKind::ShiftLeft => Some(BinaryOperatorKind::ShiftLeft),
            AssignOperatorKind::ShiftRight => Some(BinaryOperatorKind::ShiftRight),
        }
    }

    pub fn symbol(self) -> &'static str {
        match self {
            AssignOperatorKind::Assign => "=",
            AssignOperatorKind::Add => "+=",
            AssignOperatorKind::Subtract => "-=",
            AssignOperatorKind::Multiply => "*=",
            AssignOperatorKind::Divide => "/=",
            AssignOperatorKind::Remainder => "%=",
            AssignOperatorKind::ShiftLeft => "<<=",
            AssignOperatorKind::ShiftRight => ">>=",
        }
    }
}

impl ExprKind {
    /// These need no `;` as a statement.
    pub fn is_block_like(&self) -> bool {
        if let ExprKind::Async(inner) | ExprKind::Defer(inner) = self {
            return matches!(inner.kind, ExprKind::Block(_));
        }

        matches!(
            self,
            ExprKind::Block(_)
                | ExprKind::If(_)
                | ExprKind::While { .. }
                | ExprKind::For(_)
                | ExprKind::Match(_)
                | ExprKind::GoBlock(_)
        )
    }
}
