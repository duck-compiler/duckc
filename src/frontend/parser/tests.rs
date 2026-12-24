use super::*;
use crate::collections::TypedIndex;
use crate::diagnostics::{Diagnostic, codes};
use crate::frontend::ast::*;
use crate::source::{FileId, Symbols};

fn parse(source: &str) -> ParseResult {
    parse_with_symbols(source).0
}

fn parse_with_symbols(source: &str) -> (ParseResult, Symbols) {
    let mut symbols = Symbols::default();
    let result = parse_module(source, FileId::from_index(0), &mut symbols);
    (result, symbols)
}

fn parse_clean(source: &str) -> Module {
    parse_clean_with_symbols(source).0
}

fn parse_clean_with_symbols(source: &str) -> (Module, Symbols) {
    let (result, symbols) = parse_with_symbols(source);
    assert!(
        result.diagnostics.is_empty(),
        "unexpected diagnostics for {source:?}: {:#?}",
        result.diagnostics
    );

    (result.module, symbols)
}

fn codes(diagnostics: &[Diagnostic]) -> Vec<String> {
    diagnostics
        .iter()
        .map(|diagnostic| diagnostic.code.to_string())
        .collect()
}

fn in_main(statements: &str) -> String {
    format!("fn main() {{ {statements} }}")
}

/// The body of `fn main() { <statements> }`.
fn main_body(source: &str) -> Block {
    let module = parse_clean(&in_main(source));
    let Some(Item {
        kind: ItemKind::Function(function),
        ..
    }) = module.items.into_iter().next()
    else {
        panic!("expected a function");
    };

    function.body.expect("a function with a body")
}

/// Parses `source` as a tail expression and prints it fully parenthesized.
fn grouped(source: &str) -> String {
    let body = main_body(source);
    let tail = body
        .tail
        .unwrap_or_else(|| panic!("no tail expression in {source:?}"));
    group(&in_main(source), &tail)
}

fn group(source: &str, expr: &Expr) -> String {
    let group = |expr: &Expr| group(source, expr);
    let text = |span: Span| &source[span.byte_range()];
    match &expr.kind {
        ExprKind::Binary {
            operator,
            left,
            right,
        } => format!(
            "({} {} {})",
            group(left),
            operator.kind.symbol(),
            group(right)
        ),
        ExprKind::Unary { operator, operand } => {
            format!("({}{})", operator.kind.symbol(), group(operand))
        }
        ExprKind::Assign {
            operator,
            target,
            value,
        } => format!(
            "({} {} {})",
            group(target),
            operator.kind.symbol(),
            group(value)
        ),
        ExprKind::Pipe { value, call } => format!("({} -> {})", group(value), group(call)),
        ExprKind::Cast { value, type_expr } => {
            format!("({} as {})", group(value), text(type_expr.span))
        }
        ExprKind::Field { target, field } => format!("{}.{}", group(target), text(field.span)),
        ExprKind::Try(inner) => format!("{}?", group(inner)),
        ExprKind::Call {
            callee,
            type_arguments,
            arguments,
        } => {
            let types: Vec<_> = type_arguments
                .iter()
                .map(|argument| text(argument.span))
                .collect();
            let arguments: Vec<_> = arguments.iter().map(&group).collect();

            let types = if types.is_empty() {
                String::new()
            } else {
                format!("<{}>", types.join(", "))
            };

            format!("{}{types}({})", group(callee), arguments.join(", "))
        }
        _ => text(expr.span).to_owned(),
    }
}

#[test]
fn binary_precedence_follows_the_grammar_table() {
    assert_eq!(grouped("a + b * c"), "(a + (b * c))");
    assert_eq!(grouped("a - b - c"), "((a - b) - c)");
    assert_eq!(grouped("a or b and c == d"), "(a or (b and (c == d)))");
    assert_eq!(grouped("a < b + 1"), "(a < (b + 1))");

    // As in Go, `&` and the shifts have the precedence of `*`, and `|` and `^` that of `+`.
    assert_eq!(grouped("a + b & c"), "(a + (b & c))");
    assert_eq!(grouped("a << 2 + 1"), "((a << 2) + 1)");
    assert_eq!(grouped("a | b * c"), "(a | (b * c))");
    assert_eq!(grouped("a << 3 | b & c ^ d"), "(((a << 3) | (b & c)) ^ d)");
    assert_eq!(grouped("a | b == c"), "((a | b) == c)");
    assert_eq!(grouped("-a * !b"), "((-a) * (!b))");
    assert_eq!(grouped("&&x"), "(&(&x))");
}

#[test]
fn question_mark_applies_to_the_result_of_a_pipe() {
    assert_eq!(grouped("a -> f()? -> g()"), "((a -> f())? -> g())");
    assert_eq!(grouped("a -> f()??"), "(a -> f())??");
    assert_eq!(
        codes(&parse("fn main() { a -> f?; }").diagnostics),
        ["E0101"]
    );
}

#[test]
fn keywords_can_be_field_names() {
    parse_clean("struct Item { type: String, for: Int } schema Input { match: String }");
    parse_clean("fn show(item: { type: String }) { }");
    main_body("let a = Item { type: 1, for: 2 }; let b = { type: 1 }; let c = { if: 1, else: 2 };");
    main_body("a.type = b.for.match;");

    for shorthand in ["Item { type }", "Item { type, for: 1 }", "{ type, for: 1 }"] {
        let source = format!("fn main() {{ let a = {shorthand}; }}");
        assert_eq!(codes(&parse(&source).diagnostics), ["E0101"], "{shorthand}");
    }

    for source in ["let type = 1;", "const { type } = a;", "fn(type) { };"] {
        assert!(!parse(&in_main(source)).diagnostics.is_empty(), "{source}");
    }
}

#[test]
fn pipe_binds_tighter_than_multiplication() {
    assert_eq!(grouped("a * b -> f(c)"), "(a * (b -> f(c)))");
    assert_eq!(grouped("a -> f() -> g(1)"), "((a -> f()) -> g(1))");
}

#[test]
fn cast_binds_tighter_than_operators() {
    assert_eq!(grouped("a + b as Int"), "(a + (b as Int))");
    assert_eq!(grouped("a as Int / b as Int"), "((a as Int) / (b as Int))");
    assert_eq!(grouped("-a as Int"), "((-a) as Int)");
    assert_eq!(grouped("a as Int as Float"), "((a as Int) as Float)");
    assert_eq!(
        grouped("a -> f() as Int -> g()"),
        "(((a -> f()) as Int) -> g())"
    );
    assert_eq!(grouped("a as Int | b"), "((a as Int) | b)");
    assert_eq!(grouped("a as Int[] == b"), "((a as Int[]) == b)");
}

#[test]
fn less_than_after_a_cast_can_be_a_comparison() {
    assert_eq!(grouped("a as Int < b"), "((a as Int) < b)");
    assert_eq!(grouped("a as Int << 2"), "((a as Int) << 2)");
    assert_eq!(grouped("a as Opt<Int>"), "(a as Opt<Int>)");
    assert_eq!(grouped("a as Opt<Int> == b"), "((a as Opt<Int>) == b)");
    assert_eq!(grouped("a as Opt<Opt<Int>>"), "(a as Opt<Opt<Int>>)");
    main_body("f(a as Int < b, c > 0)");
    main_body("if a as Int < b { }");
    main_body("let a = b as fn(Opt<Int>) -> Int;");
}

#[test]
fn assignment_is_right_associative() {
    assert_eq!(grouped("a = b += c"), "(a = (b += c))");
}

#[test]
fn postfix_operators_chain() {
    assert_eq!(grouped("a.b(c)[0].d?"), "a.b(c)[0].d?");
    assert_eq!(grouped("t.0.1"), "t.0.1");
}

#[test]
fn generic_call_versus_comparison() {
    assert_eq!(grouped("f<Int>(x)"), "f<Int>(x)");
    assert_eq!(grouped("list.map<String>(g)"), "list.map<String>(g)");
    assert_eq!(grouped("a < b"), "(a < b)");
    assert_eq!(grouped("a < b and c > d"), "((a < b) and (c > d))");
    assert_eq!(grouped("::opt::Opt::none<&V>()"), "::opt::Opt::none<&V>()");
}

#[test]
fn shifts_are_adjacent_angle_brackets() {
    assert_eq!(grouped("a >> b"), "(a >> b)");
    let separated = parse("fn main() { a > > b }");
    assert_eq!(
        codes(&separated.diagnostics).first().map(String::as_str),
        Some("E0101")
    );
}

#[test]
fn float_needs_adjacent_tokens() {
    let body = main_body("1.5");
    assert!(
        matches!(body.tail.map(|tail| tail.kind), Some(ExprKind::Float(value)) if value == 1.5)
    );

    assert_eq!(grouped("1.max(2)"), "1.max(2)");
}

#[test]
fn struct_literals_are_not_allowed_directly_in_conditions() {
    let body = main_body("if ready { go_on() } while x < limit { step() }");
    assert_eq!(body.statements.len(), 1);

    let Some(ExprKind::If(if_expr)) = body.statements.first().map(|stmt| match &stmt.kind {
        StmtKind::Expr { expr, .. } => expr.kind.clone(),
        StmtKind::Let(_) => ExprKind::Error,
    }) else {
        panic!("expected an if statement");
    };

    assert!(matches!(if_expr.condition.kind, ExprKind::Path(_)));

    // Parentheses allow struct literals again.
    parse_clean("fn main() { if (p == Point { x: 1 }) {} }");
    parse_clean("fn main() { for item in (Bag {}).items() {} }");
}

#[test]
fn match_on_a_constant_is_followed_by_arms() {
    parse_clean("fn main() { match LIMIT { count: Int => {}, } }");
    parse_clean("fn main() { match Config { name: String => {}, } }");
}

#[test]
fn duck_literal_versus_block() {
    let body = main_body("{ x: 1, y: 2 }");
    assert!(
        matches!(body.tail.map(|tail| tail.kind), Some(ExprKind::Duck(fields)) if fields.len() == 2)
    );

    let body = main_body("{ x }");
    assert!(matches!(
        body.tail.map(|tail| tail.kind),
        Some(ExprKind::Block(_))
    ));
}

#[test]
fn block_like_statements_need_no_semicolon_and_end_at_their_brace() {
    let body = main_body("if a { b(); } -x; while c {} d()");
    assert_eq!(body.statements.len(), 3);
    assert!(body.tail.is_some());

    // `go { ... } as T` continues because `as` cannot start a statement.
    let body = main_body("go { $ = 1 } as Int");
    assert!(matches!(
        body.tail.map(|tail| tail.kind),
        Some(ExprKind::Cast { .. })
    ));
}

#[test]
fn a_dot_after_a_block_statement_starts_a_new_expression() {
    for source in ["for a in b { c(); }\n.none", "for a in b { c(); } .none"] {
        let body = main_body(source);
        assert_eq!(body.statements.len(), 1);

        assert!(matches!(
            body.tail.map(|tail| tail.kind),
            Some(ExprKind::Tag { .. })
        ));
    }

    // In expression position a block can be continued.
    let body = main_body("const x = match a { b => c }.d()\n.e();");
    assert_eq!(body.statements.len(), 1);
}

#[test]
fn missing_semicolon_is_reported_after_the_expression() {
    let result = parse("fn main() { a() b() }");
    assert_eq!(codes(&result.diagnostics), ["E0101"]);
    assert!(result.diagnostics[0].message.contains("expected `;`"));
    assert_eq!(result.diagnostics[0].primary.span.start, 15);
}

#[test]
fn tags_with_payload_in_types_values_and_patterns() {
    parse_clean(
        "type Opt<T> = .some(T) | .none;
         fn main() {
             const value = .some(.some(1));
             match value {
                 .some(.some(user)) => greet(user),
                 .some(number: Int) => number,
                 .some(_) => 0,
                 .none => 1,
             }
         }",
    );
}

#[test]
fn several_values_of_a_tag_are_a_tuple() {
    let body = main_body(".moved(1, true)");
    let Some(ExprKind::Tag {
        payload: Some(payload),
        ..
    }) = body.tail.map(|tail| tail.kind)
    else {
        panic!("no tag with payload");
    };

    assert!(matches!(payload.kind, ExprKind::Tuple(elements) if elements.len() == 2));

    parse_clean(
        "type Change = .moved(Int, Bool) | .renamed(Int, String,) | .removed(Int,);
         fn main() { match change { .moved(id, true) | .removed(id) => id, .renamed(_, _) => 0 } }",
    );
}

#[test]
fn match_arms_with_type_patterns_bindings_and_guards() {
    let source =
        "match x { i: Int if i > 0 => i, tag: .a | .b => 0, String[] => 1, .none => 2, rest => 3 }";
    let body = main_body(source);
    let whole = in_main(source);
    let text = |name: &Ident| &whole[name.span.byte_range()];

    let Some(ExprKind::Match(match_expr)) = body.tail.map(|tail| tail.kind) else {
        panic!("expected a match");
    };

    let kinds: Vec<_> = match_expr
        .arms
        .iter()
        .map(|arm| match &arm.pattern.kind {
            PatternKind::Type(_) => "type".to_string(),
            PatternKind::TypedBinding { .. } => "typed".to_string(),
            PatternKind::Name(name) => format!("name {}", text(name)),
            PatternKind::Tag { name, .. } => format!("tag {}", text(name)),
            other => format!("{other:?}"),
        })
        .collect();
    assert_eq!(kinds, ["typed", "typed", "type", "tag none", "name rest"]);
    assert!(match_expr.arms[0].guard.is_some());
}

#[test]
fn type_patterns_do_not_depend_on_their_place() {
    let kind_of = |pattern: &str| {
        let body = main_body(&format!("match a {{ {pattern} => 1 }}"));
        let tail = body.tail.map(|tail| tail.kind);
        let Some(ExprKind::Match(mut match_expr)) = tail else {
            panic!("expected a match: {tail:?}");
        };

        match match_expr.arms.remove(0).pattern.kind {
            PatternKind::Alternatives(patterns) => format!("{} alternatives", patterns.len()),
            PatternKind::Tuple(patterns) => format!("tuple of {}", patterns.len()),
            PatternKind::Type(_) => "type".to_string(),
            kind => format!("{kind:?}"),
        }
    };

    assert_eq!(kind_of("Int[] | 5"), "2 alternatives");
    assert_eq!(kind_of("5 | Int[]"), "2 alternatives");
    assert_eq!(kind_of("Opt<Int> | \"a\" | &User"), "3 alternatives");
    assert_eq!(kind_of("({ x: Int, y: Int }, 1)"), "tuple of 2");
    assert_eq!(kind_of("(point: { x: Int }, 1)"), "tuple of 2");
    assert_eq!(kind_of("(Map<String, Int>)"), "type");
    assert_eq!(kind_of("(Int, String)[]"), "type");
    assert_eq!(kind_of("(Int)"), "type");
}

#[test]
fn a_struct_literal_in_an_arm_is_allowed_in_a_head() {
    main_body("if match a { _ => S { b: 1 } } { 1 }");
    main_body("for a in match b { _ => S { b: 1 }, _ => 2 } { }");
}

#[test]
fn type_arguments_can_end_before_an_equals_sign() {
    main_body("let a: Opt<Int>=.none; let b: Opt<Opt<Int>>=.none; let c: Map<String, Int>= d;");
    assert_eq!(grouped("a >= b"), "(a >= b)");
}

#[test]
fn format_string_parts_and_escapes() {
    let source = r#"f"a {b + 1} \{c\} {f"{d}"}\u{1b}""#;
    let body = main_body(source);
    let Some(ExprKind::FormatString(parts)) = body.tail.map(|tail| tail.kind) else {
        panic!("expected a format string");
    };

    let rendered: Vec<_> = parts
        .iter()
        .map(|part| match part {
            FormatPart::Text { text, .. } => format!("text {text:?}"),
            FormatPart::Expr(expr) => format!("expr {}", group(&in_main(source), expr)),
        })
        .collect();
    assert_eq!(
        rendered,
        [
            r#"text "a ""#,
            "expr (b + 1)",
            r#"text " {c} ""#,
            r#"expr f"{d}""#,
            r#"text "\u{1b}""#,
        ]
    );
}

#[test]
fn spans_of_interpolations_point_into_the_file() {
    let source = r#"fn main() { f"x {value}" }"#;
    let module = parse_clean(source);
    let ItemKind::Function(function) = &module.items[0].kind else {
        panic!("expected a function");
    };

    let Some(ExprKind::FormatString(parts)) = function
        .body
        .as_ref()
        .and_then(|body| body.tail.as_ref())
        .map(|tail| &tail.kind)
    else {
        panic!("expected a format string");
    };

    let FormatPart::Expr(expr) = &parts[1] else {
        panic!("expected an interpolation");
    };

    assert_eq!(&source[expr.span.byte_range()], "value");
}

#[test]
fn invalid_literals_are_reported() {
    let result = parse(r#"fn main() { 'ab'; "\q"; 99999999999999999999; "open }"#);
    // The missing `}` is not reported again.
    assert_eq!(
        codes(&result.diagnostics),
        ["E0103", "E0103", "E0103", "E0102"]
    );
}

#[test]
fn markup_in_functions_becomes_a_tree() {
    let (module, symbols) = parse_clean_with_symbols(
        r#"fn Page(props: { title: String }) -> Html {
            return (
                <>
                    <!doctype html>
                    <h1 class="big" id={props.id} hidden>Hi {props.title}<br></h1>
                    <img src='a.png'/>
                    <style>body { color: red; }</style>
                    <p>a \{ b</p>
                    <Card title="x" />
                </>
            )
        }"#,
    );

    let ItemKind::Function(function) = &module.items[0].kind else {
        panic!("expected a function");
    };

    let mut elements = Vec::new();
    struct CollectElements<'names>(&'names mut Vec<String>, &'names Symbols);

    impl crate::frontend::ast::visit::Visitor for CollectElements<'_> {
        fn visit_expr(&mut self, expr: &Expr) {
            if let ExprKind::Markup(node) = &expr.kind {
                collect(node, self.0, self.1);
            }

            crate::frontend::ast::visit::walk_expr(self, expr);
        }
    }

    fn collect(node: &MarkupNode, names: &mut Vec<String>, symbols: &Symbols) {
        match node {
            MarkupNode::Element(element) => {
                names.push(format!(
                    "{}:{}:{}",
                    symbols.text(element.name.name),
                    element.attributes.len(),
                    element.is_component(symbols)
                ));

                element
                    .children
                    .iter()
                    .for_each(|child| collect(child, names, symbols));
            }
            MarkupNode::Fragment { children, .. } => {
                children
                    .iter()
                    .for_each(|child| collect(child, names, symbols));
            }
            MarkupNode::Text { text, .. } if text.contains('{') => names.push(text.clone()),
            _ => {}
        }
    }

    crate::frontend::ast::visit::walk_block(
        &mut CollectElements(&mut elements, &symbols),
        function.body.as_ref().unwrap(),
    );

    assert_eq!(
        elements,
        [
            "h1:3:false",
            "br:0:false",
            "img:1:false",
            "style:0:false",
            "body { color: red; }",
            "p:0:false",
            "a { b",
            "Card:1:true"
        ]
    );
}

#[test]
fn mismatched_closing_tags_are_reported() {
    let result = parse("fn T() -> Html { <div><h1>Hi</span></div> }");
    assert_eq!(codes(&result.diagnostics), ["E0105"]);

    // The unclosed element swallows the rest of the file.
    let result = parse("fn T() -> Html { <div>open }");
    assert_eq!(
        codes(&result.diagnostics).first().map(String::as_str),
        Some("E0102")
    );
}

#[test]
fn braces_in_markup_end_where_their_expression_ends() {
    for source in [
        "<p>{if a { <b>Don't</b> }}</p>",
        "<p>{if a { <b>5\" http://a.b \\{</b> }}</p>",
        "<p title={if a { <b>it's</b> }}>it's</p>",
        "<Link to=\"/a\">Home</Link>",
        "<Style>{a}</Style>",
        "<>{<>isn't</>}</>",
    ] {
        parse_clean(&in_main(source));
    }
}

#[test]
fn unclosed_markup_in_braces_is_one_error() {
    for (source, expected) in [
        ("<div>{a { <b>x</b> }</div>", "E0102"),
        ("<div>{<b>x}</div>", "E0105"),
        ("<div>{if a { <b>x }}</div>", "E0105"),
        ("<div>{<>x}</div>", "E0105"),
        ("<><p>x</>", "E0105"),
        ("<div>{a</div>", "E0102"),
        ("<div>{}</div>", "E0101"),
    ] {
        let result = parse(&in_main(source));
        assert_eq!(codes(&result.diagnostics), [expected], "{source}");
    }
}

#[test]
fn markup_starts_where_an_expression_starts() {
    let tree = format!("{:?}", parse_clean("fn main() { a < b; <div></div> }"));
    assert!(tree.contains("Binary"), "{tree}");
    assert!(tree.contains("Markup"), "{tree}");
}

#[test]
fn raw_go_and_tsx_blocks_are_kept_verbatim() {
    let module = parse_clean(
        "component Button(props: { label: String }) tsx { return <b>{props.label}</b>; }
         fn main() { go { fmt.Println(\"}\") } }",
    );

    let tree = format!("{module:?}");
    assert!(
        tree.contains("text: \" return <b>{props.label}</b>; \""),
        "{tree}"
    );

    assert!(tree.contains(r#"text: " fmt.Println(\"}\") ""#), "{tree}");
}

#[test]
fn every_item_kind_parses() {
    parse_clean(
        r#"
        use std::io::{println, print};
        use ::root::thing;
        use go "net/http" as http;
        module helpers;
        module inline { fn inner() {} }
        type Pair<T, U: { x: Int }> = (T, U);
        /// A point.
        [auto(Eq, Hash)]
        struct Point<T> { x: T, y: T } impl {
            /// Creates one.
            static fn new(x: T, y: T) -> Point<T> { Point { x: x, y: y } }
            fn sum() -> T { self.x + self.y }
        }
        extend Int { fn double() -> Int { self * 2 } }
        test "adds" { assert(1 + 1 == 2); }
        schema User { name: String(min: 2, max: 40) | .none, age: Int(min: -18), done: Bool } impl { fn first() {} }
        const LIMIT: Int = 10;
        let counter: Int = 0;
        fn generic<T>(items: T[], f: fn(item: T) -> Bool) -> keyof { a: Int } { items }
        "#,
    );
}

#[test]
fn doc_comments_attach_to_the_following_item() {
    let module = parse_clean("/// first\n/// second\nfn a() {}\nfn b() {}");
    let docs: Vec<_> = module.items[0]
        .docs
        .iter()
        .map(|doc| doc.text.as_str())
        .collect();
    assert_eq!(docs, ["first", "second"]);
    assert!(module.items[1].docs.is_empty());
}

#[test]
fn recovery_continues_with_the_next_item() {
    let (result, symbols) = parse_with_symbols("fn broken( { } fn fine() { 1 } @@@ struct S {}");
    assert!(!result.diagnostics.is_empty());
    let names: Vec<_> = result
        .module
        .items
        .iter()
        .filter_map(|item| match &item.kind {
            ItemKind::Function(function) => Some(symbols.text(function.name.name).to_string()),
            ItemKind::Struct(struct_item) => Some(symbols.text(struct_item.name.name).to_string()),
            _ => None,
        })
        .collect();
    assert!(names.contains(&"fine".to_owned()), "{names:?}");
    assert!(names.contains(&"S".to_owned()), "{names:?}");
}

#[test]
fn recovery_keeps_the_attributes_of_the_next_item() {
    let (result, _) = parse_with_symbols("fn a() {} @@@ [auto(ToJson)] struct S { x: Int }");
    assert!(!result.diagnostics.is_empty());
    let Some(Item {
        kind: ItemKind::Struct(struct_item),
        ..
    }) = result.module.items.last()
    else {
        panic!("expected a struct: {:?}", result.module.items);
    };

    assert_eq!(struct_item.attributes.len(), 1);
}

#[test]
fn unterminated_input_does_not_hang_or_panic() {
    for source in [
        "fn main() {",
        "fn main() { f\"{",
        "fn main() { (1, [2, {",
        "struct S { x: ",
        "fn T() -> Html { <div>",
        "fn main() { go {",
        "use",
        "fn f<",
        "fn main() { match x { .a => ",
    ] {
        let result = parse(source);
        assert!(
            !result.diagnostics.is_empty(),
            "{source:?} should report an error"
        );
    }
}

#[test]
fn every_byte_prefix_of_a_program_parses_without_panicking() {
    let program = r#"
        use std::io::println;
        struct S<T> { x: T } impl { fn get() -> T { self.x } }
        fn P(props: { a: Int }) -> Html { <p a={props.a}>{f"{props.a}"}</p> }
        fn main() {
            let s = S<Int> { x: 1 };
            match s.get() { i: Int if i > 0 => println(f"{i}"), _ => {} }
            for i in [1, 2] { go { fmt.Println(i) } }
        }
    "#;
    for end in 0..=program.len() {
        if program.is_char_boundary(end) {
            parse(&program[..end]);
        }
    }
}

#[test]
fn error_count_is_bounded_for_garbage() {
    let result = parse(&"}{)(][;,".repeat(200));
    assert!(
        result.diagnostics.len() < 400,
        "{} diagnostics",
        result.diagnostics.len()
    );

    let _ = codes::UNEXPECTED_TOKEN;
}

#[test]
fn many_statements_are_not_deep() {
    parse_clean(&in_main(&"let a = f(-(1 + 2), [3]);".repeat(3000)));
}

#[test]
fn keyof_binds_tighter_than_array_brackets() {
    let module = parse_clean("fn keys() -> keyof User[] { [] }");
    let Some(Item {
        kind: ItemKind::Function(function),
        ..
    }) = module.items.into_iter().next()
    else {
        panic!("expected a function");
    };

    let Some(return_type) = function.return_type else {
        panic!("expected a return type");
    };

    let TypeExprKind::Array(element) = return_type.kind else {
        panic!("expected an array type, got {:?}", return_type.kind);
    };

    assert!(matches!(element.kind, TypeExprKind::KeyOf(_)));
}

#[test]
fn extern_go_function_has_no_body() {
    let (module, symbols) = parse_clean_with_symbols(
        "extern go fn append_element<T>(elements: T[], element: T) -> T[];",
    );

    let ItemKind::Function(function) = &module.items[0].kind else {
        panic!("expected a function");
    };

    assert_eq!(symbols.text(function.name.name), "append_element");
    assert_eq!(function.generics.len(), 1);
    assert_eq!(function.params.len(), 2);
    assert!(function.return_type.is_some());
    assert!(function.body.is_none());
}

#[test]
fn nested_matches_after_a_minus_are_read_once() {
    let depth = 60;
    let source = format!(
        "{}1{}",
        "match a { 1 => { 1 } - ".repeat(depth),
        ", _ => 2 }".repeat(depth)
    );

    assert!(parse(&in_main(&source)).diagnostics.is_empty());
}

#[test]
fn an_arm_after_a_block_may_start_with_a_sign_or_a_bracket() {
    let body =
        main_body("match a { 1 => { 2 } -1 => { 3 } (1, _) => { 4 } .b if c => { 5 } _ => 6 }");
    let Some(ExprKind::Match(match_expr)) = body.tail.map(|tail| tail.kind) else {
        panic!("expected a match");
    };

    assert_eq!(match_expr.arms.len(), 5);
}

#[test]
fn a_statement_with_an_error_ends_at_its_semicolon_or_line() {
    for statement in [
        "let first = 1 2; let second = 3 4;",
        "let first = 1 2 // ;\n let second = 3 4;",
        "let first = 1 \";\"; let second = 3 4;",
    ] {
        let found = parse(&in_main(statement));
        assert_eq!(codes(&found.diagnostics), ["E0101", "E0101"], "{statement}");
    }
}

#[test]
fn only_a_block_before_a_tag_suggests_a_method_call() {
    for (statements, is_after_block) in [
        ("if a { b } else { c }\n.len();", true),
        ("if a { b } else { c } // note\n.len();", true),
        ("go { x() }\n.len();", true),
        ("a; // }\n.len();", false),
        ("let a = .len();", false),
    ] {
        let found = parse(&in_main(statements)).diagnostics;
        assert_eq!(codes(&found), ["E0101"], "{statements}");
        assert_eq!(found[0].help.is_some(), is_after_block, "{statements}");
        assert_eq!(found[0].fixes.is_empty(), is_after_block, "{statements}");
    }
}
