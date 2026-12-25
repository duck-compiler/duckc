# 0010: Schemas and forms

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

A web form needs the same facts in four places: the type in the program, the check on the server, the attributes of the `<input>` elements, and the messages next to them. `docs/vision.md` asks for one `schema` that is all of them. The parser had a `schema` from duckc (`schema User = { age: Int if age > 0 else 18 }`) that was never implemented.

## Decision

**1. A schema is a struct whose fields have rules.**

```duck
schema SignUp {
    name: String(min: 2, max: 40),
    email: String(format: "email"),
    age: Int(min: 18) | .none,
    plan: .free | .pro,
    newsletter: Bool,
} impl {
    fn greeting() -> String { f"Hello {self.name}" }
}
```

It is created, read and passed on like a struct. It derives every interface (`[auto(…)]` is not needed).

**2. Field types** are what a form can hold: `String`, `Int`, `UInt`, `Float`, `Bool`, unions of tags without payloads, and each of them with `| .none` for a field that may stay empty (not `Bool`: an unticked checkbox is `false`). Anything else is E0222.

**3. Rules** are written after the type, with literals as values:

| Rule | Types | Meaning |
|---|---|---|
| `min`, `max` | `String` | number of characters |
| `min`, `max` | numbers | smallest and largest value |
| `pattern: "[a-z]+"` | `String` | the whole text matches the regular expression |
| `format: "email"`, `"url"` | `String` | |

A `String` without `| .none` must not be empty.

**4. `Form<SignUp>`** is an object with the same field names, each a `std::form::Field`: the text the user typed, the `Problem` with it, and the facts for the HTML attributes. Three functions belong to every schema:

- `SignUp::empty_form() -> Form<SignUp>`
- `SignUp::filled_form(value: SignUp) -> Form<SignUp>`, to edit something that exists
- `SignUp::parse_form(data: FormData) -> .ok(SignUp) | .invalid(Form<SignUp>)`

The failed form contains everything the user typed, so it is shown again as it is:

```duck
server.handle("POST /sign-up", fn(request: Req) -> Html | Response {
    match SignUp::parse_form(request.form()) {
        .ok(data) => Welcome({ name: data.name }),
        .invalid(form) => Response::html(SignUpPage({ form: form })).with_status(422),
    }
});
```

A check that needs more than one field, or the database, sets a problem by hand: `form.email.problem = .other("is already taken")`.

**5. Markup.** `form.email.input("border p-2")` is an `<input>` with name, type, value and rules; there are `textarea`, `select` and `message` too. For full control a template uses the fields of `Field` as attributes.

**6. Attributes that are not there.** For this, attributes in markup accept two more kinds of values, which changes ADR 0006:

- `T | .none`: no attribute for `.none`;
- `Bool`: `true` writes the bare attribute, `false` writes nothing, as HTML reads it. `aria-…` and `data-…` attributes are written as `"true"` and `"false"`.

**7. `parse_json<SignUp>(text)`** checks the rules too. A value of a schema type made in the program (`SignUp { … }`) is not checked. `SignUp::filled_form(value)` shows it as it is.

## Consequences

- The syntax tree has one kind of item less: `StructItem` has `is_schema`, a field has `rules`.
- The compiler checks the regular expression in `pattern` (E0222). It has the syntax of Go's [`regexp`](https://pkg.go.dev/regexp/syntax).
- Messages are English text from `Problem::text()`. A program in another language matches on the problem itself.
- Actions (ADR 0011) check their arguments with the same rules.

## Alternatives considered

- **Generated Duck source for each schema**: little code in the compiler, but errors and the editor would point into files nobody wrote.
- **A mapped type (`{ [key in keyof T]: Field }`)** instead of the built-in `Form<T>`: more general, and more language than one use justifies.
- **Validation functions in the standard library only**: the rules would not be known to the markup, and field names would be strings again.
