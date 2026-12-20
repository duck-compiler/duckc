# Duck grammar

What `src/frontend/parser` accepts. `?` is optional, `*` repeated, `,*` comma-separated with an optional trailing comma, `'x'` a literal token.

Code can be nested 1000 levels deep (E0106).

## Tokens

- **Comments**: `// …` is skipped, `/// …` documents the next item, method or field (E0419).
- **Identifiers**: `[A-Za-z_][A-Za-z0-9_]*`. `_` alone is the wildcard.
- **Keywords**: `as and async break component const continue defer else extend extern fn for go if impl in keyof let match module or private return schema static struct test type typeof use while true false`. `action`, `tsx` and `props` are ordinary names with a meaning in one place.
- **Names of tags and fields**: an identifier or a keyword (`WORD` below).
- **Numbers**: `123`, `1_000`, `0xff`, `0b1010`, `0o17`, `1.5`.
- **Texts**: `'a'` is a `Char`, `"…"` a `String`, `f"text {expr} text"` a format string. Escapes: `\0 \\ \n \t \r \" \' \{ \}` and `\u{1f986}` (the number of a character, hexadecimal).
- **Punctuation**: `{ } ( ) [ ] < > , ; : :: . -> => & | ^ ~ ! ? = == != <= >= + - * / % += -= *= /= %= <<= >>=`. `<<`, `>>` and `..` are two adjacent tokens each.
- **Raw blocks**: `go { … }` and `tsx { … }` keep their text up to the matching `}`. Braces in strings, comments and the text between tags do not count.

## Items

```
module      = item*
item        = doc* 'private'? ( use | type_def | struct | fn | extern_fn | extend | component | test
                   | schema | action | global | module_decl )
use         = 'use' '::'? use_tree ';'
            | 'use' 'go' STRING ('as' IDENT)? ';'
use_tree    = IDENT ('::' IDENT)* ('::' '{' IDENT,* '}')?
type_def    = 'type' IDENT generics? '=' type ';'
struct      = attributes? 'struct' IDENT generics? '{' (doc* WORD ':' type),* '}' impl_block?
attributes  = '[' attribute,* ']'
attribute   = IDENT ('(' IDENT,* ')')?                  // [auto(Eq, Hash)]
impl_block  = 'impl' '{' method* '}'
method      = doc* 'private'? 'static'? fn
fn          = 'fn' IDENT generics? '(' param,* ')' ('->' type)? block
action      = 'action' IDENT '(' param,* ')' ('->' type)? block
extern_fn   = 'extern' 'go' 'fn' IDENT generics? '(' param,* ')' ('->' type)? ';'
param       = IDENT ':' type ('=' literal)?             // defaults only for the last parameters
generics    = '<' (IDENT (':' type)?),* '>'
extend      = 'extend' generics? type '{' method* '}'
component   = 'component' IDENT '(' ('props' ':' type)? ')' 'tsx' RAW_BLOCK
test        = 'test' STRING block
schema      = attributes? 'schema' IDENT '{' schema_field,* '}' impl_block?
schema_field= doc* WORD ':' type (rules ('|' type)?)?       // name: String(min: 2) | .none
rules       = '(' (IDENT ':' expr),* ')'
global      = ('let' | 'const') IDENT (':' type)? '=' expr ';'
module_decl = 'module' IDENT ( ';' | '{' item* '}' )
```

`private` hides an item or method from everything outside its module (E0412). `use`, `extend` and `test` cannot be `private`. A default value is a number, which can have a `-`, a text, character, boolean or a tag without a value. A global needs its type unless the value is a literal (E0230).

## Types

From loosest to tightest:

```
type        = intersection ('|' intersection)*
intersection= prefix ('&' prefix)*
prefix      = '&'* postfix                              // reference
postfix     = atom ('[' ']' | '[' type ']')*            // array, or the type at an index: T[0], T[.tag]
atom        = path type_args?
            | '.' WORD ('(' type,* ')')?                // tag; several types are a tuple
            | '{' (doc* WORD ':' type),* '}'
            | 'fn' '(' ((IDENT ':')? type),* ')' ('->' type)?
            | '(' ')' | '(' type ')' | '(' type ',' type,* ')'
            | 'go' STRING | 'typeof' IDENT | 'keyof' atom | '!'
type_args   = '<' type,* '>'
```

## Statements

```
block       = '{' stmt* expr? '}'                       // its value is the last expression without `;`
stmt        = ('let' | 'const') binding (':' type)? ('=' expr)? ';'
            | expr ';' | block_like_expr
binding     = IDENT | '(' binding,* ')' | '{' IDENT,* '}'
```

A binding takes a value apart and has to fit it (E0233): `const (low, high) = bounds;`, `const { name, age } = person;`.

A statement that ends in a block (`if`, `while`, `for`, `match`, `{ … }`) needs no `;` and ends at its `}`. Only `as` and `?` continue it. A `.` starts a new expression, so a function can end with a loop and then `.none`; put the block in parentheses to call a method on it.

## Expressions

From loosest to tightest; binary operators are left-associative.

| Level | Operators |
|---|---|
| assignment (right-associative) | `= += -= *= /= %= <<= >>=` |
| keyword | `return expr?`, `defer expr`, `async expr`, `break`, `continue` |
| or | `or` |
| and | `and` |
| equality | `== !=` |
| comparison | `< <= > >=` |
| range | `a..b`, without `b` |
| additive | `+ - \| ^` |
| multiplicative | `* / % & << >>` |
| pipe and cast | `a -> f(b)`, `a as T` |
| prefix | `! - ~ * &` |
| postfix | `f(args)`, `f<T>(args)`, `a[i]`, `a.name`, `a.0`, `a?` |

```
atom        = literal | path | tag | tuple | array | duck_lit | struct_lit | block | lambda
            | if | while | for | match | go_block | markup | '(' expr ')'
tag         = '.' WORD ('(' expr,* ')')?                // `(` directly behind the name
array       = '[' expr,* ']'
duck_lit    = '{' WORD ':' expr (',' field),* '}' | '{' IDENT ',' field,* '}'
struct_lit  = path type_args? '{' field,* '}'
field       = WORD ':' expr | IDENT                     // `count` is `count: count`
lambda      = 'fn' '(' (IDENT (':' type)?),* ')' ('->' type)? block
if          = 'if' cond block ('else' 'if' cond block)* ('else' block)?
while       = 'while' cond block
for         = 'for' binding 'in' cond block
match       = 'match' cond '{' arm,* '}'                // no comma needed after a block
arm         = pattern ('if' expr)? '=>' expr
go_block    = 'go' RAW_BLOCK
```

- `cond` is an expression without a struct literal at its top level, because `{` opens the block.
- `{ x }` is a block. Where a duck with the field `x` is expected, the type checker reads it as `{ x: x }`.
- `name<T>(…)` is a generic call only if `<…>` parses as types and `(` follows. Otherwise `<` is a comparison.
- `a -> f(b)` means `f(a, b)`. A `?` after the call applies to the result: `a -> f()?` is `(a -> f())?`.
- The type after `as` is a `prefix` type, so a union needs parentheses: `a as (Int | String)`. In `a as Int < b`, the `<` is a comparison, unless `<…>` parses as types and no value follows.

## Patterns

```
pattern     = single ('|' single)*                      // alternatives bind no names
single      = '_'
            | IDENT ':' type                            // number: Int
            | '.' WORD ('(' pattern,* ')')?
            | '(' pattern (',' pattern)+ ')'
            | '-'? INT | STRING | CHAR | 'true' | 'false'
            | IDENT                                     // a type of that name, else a new binding
            | intersection                              // Int[]; a `|` starts the next alternative
```

`(A, B)` is a tuple of patterns, `(A)` and `(A, B)[]` are types.

## Markup

Where an expression starts, `<` begins markup, a value of type `Html`.

```
markup      = element | fragment | declaration
element     = '<' NAME attribute* ( '/>' | '>' child* '</' NAME '>' )
fragment    = '<>' child* '</>'
declaration = '<!' text '>'                             // <!doctype html>, <!-- comment -->
attribute   = NAME ( '=' ( '"' text '"' | "'" text "'" | bare_text | '{' expr '}' ) )?
child       = text | '{' expr '}' | element | fragment | declaration
```

- The closing tag repeats the name (E0105). Void elements (`br`, `img`, `input`, …) have none.
- A name with an uppercase first letter or a path (`<ui::Card>`) is a component or a function that returns `Html`. What is between its tags is its prop `children`.
- In `{…}`, a `for` gives one piece of markup per element, and an `if` without `else` can give nothing.
- `\{` is a literal brace. `//` at the start of a line is a comment.
- In a format string, the text of markup is read as Duck: `f"{<p>it's</p>}"` is an error, because `'` starts a character.
- `<script>` and `<style>` contain raw text without `{…}`. `<Style>` is a component like any other.
