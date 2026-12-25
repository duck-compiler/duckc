# 0006: Markup in templates

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

The old compiler, duckc, treated markup as text: tags were found by searching the text for component names, closing tags were never checked (both web tests contain `<h1>HIII {…}</span>`), and interpolated strings were inserted without escaping, so any user input rendered into a page was an XSS hole. A reference to a template or component had no function type, so calls were not checked either.

## Decision

**1. Markup is a tree.** The parser builds elements, text, interpolations, fragments (`<>…</>`) and declarations (`<!doctype html>`). An element has a name, attributes (`name="text"`, `name={expr}`, a bare `name`) and children; every tag name and attribute has a span.

- A closing tag must match its opening tag (E0105). Void elements (`br`, `img`, `input`, …) have no closing tag; `<x />` closes itself.
- The content of `<script>` and `<style>` is raw text without interpolation, as in HTML. Elsewhere a literal brace is written `\{`, as in f-strings.
- A tag whose name starts with an uppercase letter is a component or a function that returns `Html`; any other tag is HTML.

**2. Markup is an expression, and a template is a function.** `fn Page(props: P) -> Html { … }` returns markup. `component Counter(props: P) tsx { … }` has the type `fn(props: P) -> std::web::RenderedJsx`.

A tag is a call: `<Page title={name} count={3} />` calls `Page({ title: name, count: 3 })`, and the duck is checked against the props type like any argument. A text attribute is a `String`, a bare attribute is `true`. The markup between the tags is the prop `children: Html`, empty when there is none; a client component takes no children. In `{…}`, `for` gives one piece of markup for each element, and `if` without `else` gives nothing when its condition is false.

**3. Interpolations are escaped.** In text, `{expr}` accepts:

| Type | Output |
|---|---|
| `String` | HTML-escaped (`&`, `<`, `>`, `"`, `'`) |
| `Int`, `UInt`, `Float`, `Bool`, `Char`, `Byte` | `to_string()` |
| `Html` | inserted as it is |
| `Html[]` | the elements one after another |

In an HTML attribute, `{expr}` accepts the same scalar types (not `Html`) and is always written inside `"…"`. Since ADR 0010 it also accepts `T | .none` (no attribute for `.none`), and a `Bool` writes or omits the attribute. Any other type is an error (E0217). Unescaped text has to be asked for: `std::web::raw(text: String) -> Html`.

```duck
// Before (duckc): <p>{comment}</p> rendered "<script>…" as a script.
fn Comment(props: { text: String }) -> Html {
    <p class="comment">{props.text}</p>   // now: &lt;script&gt;…
}
```

**4. Runtime form.** `Html` is `duckrt.Html` from the runtime package, a function that writes to a `*duckrt.HtmlWriter`. Interpolations are evaluated when the markup expression is evaluated; writing happens when the page is rendered, so nested templates are calls without intermediate strings. `duckrt.Html` is a fixed runtime type, not a generated name, and joins the ABI table of ADR 0004 (rule 3) as `Html` ↔ `duckrt.Html`, which lets `std::web::render` be an `extern go fn`.

## Consequences

- Wrong closing tags and wrong prop names become compile errors with a span; go-to-definition and hover work on tags.
- Pages that relied on unescaped interpolation need `std::web::raw`; the corpus has none.
- CSS and JavaScript inside `<style>`/`<script>` can no longer be interpolated. The Duckwind stylesheet comes from `std::web::stylesheet() -> Html` instead of inline Go (`TAILWIND_STR`).

## Alternatives considered

- **Keep markup as text** (duckc): no spans for tags, component detection by text search, no checking of props or closing tags.
- **No escaping, parity with duckc**: keeps an XSS hole as the default; no test depends on it.
- **`Html` as an eager string**: simpler, but every nesting level copies the output, and component islands need a side channel anyway.
