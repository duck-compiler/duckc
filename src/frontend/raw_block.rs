//! Finds the end of `go { ... }` and `tsx { ... }`, whose content is not Duck.

#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub enum RawBlockKind {
    Go,
    /// TypeScript with JSX.
    Tsx,
}

/// What surrounds the current position in a `tsx` block.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
enum TsxContext<'src> {
    /// In `{ ... }` or `${ ... }`.
    Code,
    /// In a text with backticks.
    Template,
    /// In `<name ... >`, after the name.
    Tag(&'src str),
    /// Between `<name>` and `</name>`. A fragment has an empty name.
    Children(&'src str),
}

/// Words that an expression can follow, unlike the name of a value.
const WORDS_BEFORE_EXPRESSION: [&str; 16] = [
    "return",
    "typeof",
    "instanceof",
    "in",
    "of",
    "new",
    "delete",
    "void",
    "throw",
    "case",
    "do",
    "else",
    "yield",
    "await",
    "default",
    "extends",
];

/// The offset after the `}` that matches the `{` at `open_brace`, if it comes before `limit`.
pub fn find_block_end(
    source: &str,
    open_brace: usize,
    limit: usize,
    kind: RawBlockKind,
) -> Option<usize> {
    let source = &source[..limit];
    match kind {
        RawBlockKind::Go => find_go_end(source, open_brace),
        // Code that the scanner misreads mostly has balanced braces.
        RawBlockKind::Tsx => {
            find_tsx_end(source, open_brace).or_else(|| find_balanced_end(source, open_brace))
        }
    }
}

/// Braces in strings, runes and comments do not count.
fn find_go_end(source: &str, open_brace: usize) -> Option<usize> {
    let mut depth = 0_usize;
    let mut position = open_brace;
    loop {
        if let Some(after) = skip_comment(source, position) {
            position = after;
            continue;
        }

        match *source.as_bytes().get(position)? {
            b'{' => depth += 1,
            b'}' => {
                depth -= 1;
                if depth == 0 {
                    return Some(position + 1);
                }
            }
            b'"' | b'\'' => {
                position = skip_quoted(source, position);
                continue;
            }
            b'`' => position += 1 + source[position + 1..].find('`')?,
            _ => {}
        }

        position += 1;
    }
}

/// Braces in strings, comments, regular expressions and the text between tags do not count.
/// Returns `None` if a tag is not closed.
fn find_tsx_end(source: &str, open_brace: usize) -> Option<usize> {
    let bytes = source.as_bytes();
    let mut contexts = vec![TsxContext::Code];
    // Whether a value ends before the current position, so that `/` divides and `<` compares.
    let mut is_after_value = false;
    let mut position = open_brace + 1;
    while let Some(&context) = contexts.last() {
        let byte = *bytes.get(position)?;
        if !source.is_char_boundary(position) {
            position += 1;
            continue;
        }

        let rest = &source[position..];
        match context {
            TsxContext::Template => match byte {
                b'\\' => position += 2,
                b'`' => {
                    contexts.pop();
                    is_after_value = true;
                    position += 1;
                }
                b'$' if rest.starts_with("${") => {
                    contexts.push(TsxContext::Code);
                    is_after_value = false;
                    position += 2;
                }
                _ => position += 1,
            },
            TsxContext::Children(name) => match byte {
                b'{' => {
                    contexts.push(TsxContext::Code);
                    is_after_value = false;
                    position += 1;
                }
                b'<' if rest.starts_with("</") => {
                    let closing_name = tag_name(&rest[2..]);
                    if closing_name != name {
                        return None;
                    }

                    contexts.pop();
                    is_after_value = true;
                    position += rest.find('>')? + 1;
                }
                b'<' => {
                    let (opened, len) = tsx_tag_start(rest)?;
                    contexts.push(opened);
                    position += len;
                }
                _ => position += 1,
            },
            TsxContext::Tag(name) => match byte {
                b'{' => {
                    contexts.push(TsxContext::Code);
                    is_after_value = false;
                    position += 1;
                }
                b'"' | b'\'' => {
                    position += 2 + source[position + 1..].find(char::from(byte))?;
                }
                b'/' if rest.starts_with("/>") => {
                    contexts.pop();
                    is_after_value = true;
                    position += 2;
                }
                b'/' => position = skip_comment(source, position)?,
                b'>' => {
                    contexts.pop();
                    contexts.push(TsxContext::Children(name));
                    position += 1;
                }
                _ => position += 1,
            },
            TsxContext::Code => match byte {
                b'{' => {
                    contexts.push(TsxContext::Code);
                    is_after_value = false;
                    position += 1;
                }
                b'}' => {
                    contexts.pop();
                    is_after_value = true;
                    position += 1;
                }
                b'"' | b'\'' => {
                    position = skip_quoted(source, position);
                    is_after_value = true;
                }
                b'`' => {
                    contexts.push(TsxContext::Template);
                    position += 1;
                }
                b'/' => {
                    if let Some(after) = skip_comment(source, position) {
                        position = after;
                    } else if let Some(len) = regex_len(rest).filter(|_| !is_after_value) {
                        position += len;
                        is_after_value = true;
                    } else {
                        position += 1;
                        is_after_value = false;
                    }
                }
                b'<' => match tsx_tag_start(rest).filter(|_| !is_after_value) {
                    Some((opened, len)) => {
                        contexts.push(opened);
                        position += len;
                    }
                    None => {
                        position += 1;
                        is_after_value = false;
                    }
                },
                _ if is_word_byte(byte) => {
                    let word_len = rest.bytes().take_while(|byte| is_word_byte(*byte)).count();
                    let is_property = position > 0 && bytes[position - 1] == b'.';
                    is_after_value =
                        is_property || !WORDS_BEFORE_EXPRESSION.contains(&&rest[..word_len]);
                    position += word_len;
                }
                _ => {
                    if !byte.is_ascii_whitespace() {
                        is_after_value = matches!(byte, b')' | b']');
                    }

                    position += 1;
                }
            },
        }
    }

    Some(position)
}

fn find_balanced_end(source: &str, open_brace: usize) -> Option<usize> {
    let mut depth = 0_usize;
    for (offset, byte) in source[open_brace..].bytes().enumerate() {
        match byte {
            b'{' => depth += 1,
            b'}' => depth -= 1,
            _ => {}
        }

        if depth == 0 {
            return Some(open_brace + offset + 1);
        }
    }

    None
}

/// The context after `<name` or `<>` at the start of `rest`, and its length.
/// `<T,>` and `<T extends ...>` are type parameters.
fn tsx_tag_start(rest: &str) -> Option<(TsxContext<'_>, usize)> {
    let after_bracket = &rest[1..];
    if after_bracket.starts_with('>') {
        return Some((TsxContext::Children(""), 2));
    }

    let name = tag_name(after_bracket);
    let after_name = after_bracket[name.len()..].trim_start();
    let is_tag = name.starts_with(|first: char| first.is_ascii_alphabetic() || first == '_')
        && !after_name.starts_with(',')
        && !after_name.starts_with("extends ");
    is_tag.then_some((TsxContext::Tag(name), 1 + name.len()))
}

/// `name`, `ui.Button`, `svg:path` or `my-element` at the start of `rest`.
fn tag_name(rest: &str) -> &str {
    let len = rest
        .bytes()
        .take_while(|byte| is_word_byte(*byte) || matches!(byte, b'.' | b':' | b'-'))
        .count();
    &rest[..len]
}

/// The length of the regular expression at the start of `rest`, which ends on the same line.
fn regex_len(rest: &str) -> Option<usize> {
    let mut is_in_class = false;
    let mut is_escaped = false;
    for (offset, byte) in rest.bytes().enumerate().skip(1) {
        match byte {
            b'\n' => return None,
            _ if is_escaped => is_escaped = false,
            b'\\' => is_escaped = true,
            b'[' => is_in_class = true,
            b']' => is_in_class = false,
            b'/' if !is_in_class => return Some(offset + 1),
            _ => {}
        }
    }

    None
}

/// The offset after the comment at `position`, or `None` if there is none.
fn skip_comment(source: &str, position: usize) -> Option<usize> {
    let rest = source.get(position..)?;
    let end = if rest.starts_with("//") {
        rest.find('\n')
    } else {
        let comment = rest.strip_prefix("/*")?;
        comment.find("*/").map(|found| found + 4)
    };

    Some(end.map_or(source.len(), |end| position + end))
}

/// The offset after the string at `open`, which ends at its line at the latest.
fn skip_quoted(source: &str, open: usize) -> usize {
    let bytes = source.as_bytes();
    let mut position = open + 1;
    while let Some(&byte) = bytes.get(position) {
        match byte {
            b'\\' => position += 2,
            b'\n' => return position,
            _ if byte == bytes[open] => return position + 1,
            _ => position += 1,
        }
    }

    source.len()
}

fn is_word_byte(byte: u8) -> bool {
    byte.is_ascii_alphanumeric() || matches!(byte, b'_' | b'$') || !byte.is_ascii()
}

#[cfg(test)]
mod tests {
    use super::*;

    /// Checks that the block ends right before `after`.
    #[track_caller]
    fn check(kind: RawBlockKind, content: &str) {
        let source = format!("{{{content}}} after }}");
        let end = find_block_end(&source, 0, source.len(), kind);
        assert_eq!(end.map(|end| &source[end..]), Some(" after }"), "{content}");
    }

    #[test]
    fn go_braces_in_strings_and_comments_do_not_count() {
        check(
            RawBlockKind::Go,
            "s := \"}\"; r := '}'; q := '\\''; t := `}`; // }\n /* } */ if x { y() } ",
        );
    }

    #[test]
    fn tsx_braces_in_strings_and_comments_do_not_count() {
        for content in [
            r#"const open = "{";"#,
            r"const close = '}';",
            r#"const quote = "\"}";"#,
            "// don't {\nreturn 1;",
            "/* } */ return 1;",
            "const text = `} ${{ a: `}` }.a} {`;",
            r"const brace = /[}/]\/}/.test(text);",
            "return total / count + rest / 2;",
        ] {
            check(RawBlockKind::Tsx, content);
        }
    }

    #[test]
    fn tsx_text_between_tags_can_have_quotes() {
        for content in [
            "return <p>Don't {name}</p>;",
            r#"return <p title="}">5" // not a comment {name}</p>;"#,
            "return <><br/>it's {list.map(item => <li key={item}>{'}'} isn't</li>)}</>;",
            "return <p title='ü'>Don’t {`ä${name}\\ö`} größer</p>; // ß",
            "return ready ? <a href={`/${id}`}>don't</a> : <ui.Card /* } */ />;",
        ] {
            check(RawBlockKind::Tsx, content);
        }
    }

    #[test]
    fn tsx_angle_brackets_are_not_always_tags() {
        for content in [
            r#"const [text] = useState<string>("}");"#,
            r#"const first = <T,>(list: T[]) => list[0] ?? "}";"#,
            r#"for (let index = 0; index < count; index++) { log("}"); }"#,
            "type Mapper = <T>(value: T) => { value: T };",
        ] {
            check(RawBlockKind::Tsx, content);
        }
    }

    #[test]
    fn unclosed_blocks_have_no_end() {
        for (kind, source) in [
            (RawBlockKind::Go, "{ s := \"}"),
            (RawBlockKind::Go, "{ `}"),
            (RawBlockKind::Go, "{ \"\\"),
            (RawBlockKind::Tsx, "{ return <p>{name}</p>; "),
            (RawBlockKind::Tsx, "{ \"\\"),
            (RawBlockKind::Tsx, "{ `\\"),
        ] {
            assert_eq!(
                find_block_end(source, 0, source.len(), kind),
                None,
                "{source}"
            );
        }
    }
}
