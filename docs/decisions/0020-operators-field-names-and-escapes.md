# 0020: Operators, field names and escapes

- Status: accepted (2026-12-23), implemented
- Date: 2026-12-23

## Context

A review of the frontend found five places where the syntax did something else than one expects: `a as Float / b as Float` was an error, `1 | 2 * 3` was 9, `text -> parse()?` was not allowed, no field could be called `type`, and the only escape for any character was octal and ended at `\o377`.

## Decision

1. **`as` binds more tightly than `*` and less than a prefix.** `total as Float / count as Float` divides two floats, and `-1 as Byte` converts -1. After `as`, `|` and `&` are operators, so a union needs parentheses: `value as (Int | String)`. A `<` after the type starts type arguments only if they parse as such; `size as Int < limit` is a comparison.
2. **`|` and `^` have the level of `+`, and `&`, `<<` and `>>` that of `*`**, as [in Go](https://go.dev/ref/spec#Operator_precedence). `1 | 2 * 3` is 7.
3. **A `?` after a step of a pipe applies to its result.** `text -> parse()? -> double()` is `(text -> parse())? -> double()`.
4. **A field can be named like a keyword**: `struct Item { type: String }`, `Item { type: "a" }`, `item.type`. Variables and parameters cannot, so the short forms `Item { type }` and `const { type } = item;` are errors.
5. **`\u{1f986}` is the character with this hexadecimal number**, in characters, texts and format strings. There is no other escape with a number.

## Consequences

- JSON and web code can use the names it has to: `type`, `for`, `match`. The field `type` of `std::form::Field` is the first in the std.
- Bit operators group as in Go, so calculations with bits can be copied from Go code.
- The formatter, the grammars in `editors/` and renaming in the language server follow the same rules.

## Alternatives considered

- **`as` as the loosest operator**, and an error that asks for parentheses: safe, but nearly every calculation with two types needs them.
- **`|`, `^` and `&` on levels of their own, below `+`**, as [in Rust](https://doc.rust-lang.org/reference/expressions.html#expression-precedence): closer to C, but different from the language Duck is translated to.
- **Another spelling for such fields**, such as `` `type` ``: one more rule, and every access has to repeat it.
- **`\x1b`** next to `\u{…}`: shorter for terminals, but a second way to write the same.
