# 0001: Tags with payload

- Status: accepted (2026-12-19)
- Date: 2026-12-19

*A tag may list several values since [ADR 0014](0014-tags-with-several-values.md).*

## Context

Tags (`.none`, `.legacy`) are Duck's lightweight sum types, but they carry no data. Data-carrying alternatives therefore use plain types inside a union (`T | .none`, `Int | String`). This breaks for generics, because unions are sets and collapse:

- `Opt<T>` defined as `T | .none` with `T := .none` becomes just `.none`, so "absent" and "present with value `.none`" can no longer be told apart. The std works around this with a helper struct `Some<T>` (`duckc/std/opt/opt.duck`).
- `Iter<T>` returns `T | .no_next_elem`, which silently breaks for any `T` containing that tag.
- Errors are encoded as `Int | String`, so nothing marks which variant is the error, and propagating them needs a `match` at every call (`duckc/tests/valid_programs/errors/error_propagation.duck`).

## Decision

A tag may carry one payload: `.name(Type)` in types, `.name(expr)` in values, `.name(pattern)` in patterns. Tags without payload work exactly as today.

```duck
type Opt<T> = .some(T) | .none;
type Result<T, E> = .ok(T) | .err(E);

fn address(host: String, port_text: String) -> Result<String, String> {
    let port = parse_port(port_text)?;   // `.err(_)` returns early, `.ok(port)` continues
    .ok(f"{host}:{port}")
}

match lookup(id) {
    .some(.some(user)) => greet(user),
    .some(.none) => println("deleted user"),
    .none => println("unknown id"),
}
```

Typing rules:

1. **Normalization:** in a union, tags with the same name merge their payloads: `.some(Int) | .some(String)` = `.some(Int | String)`. Each tag name therefore appears at most once per union, so `match` dispatches on the name alone.
2. **One shape per name and union:** `.none | .none(Int)` is an error (E0214).
3. **Covariance:** `.t(A) <: .t(B)` if `A <: B`. This is sound because a tag's payload cannot be changed in place (references are read-only, see ADR 0002).
4. **Exhaustiveness** recurses into payload patterns and reports concrete missing cases (`.some(.none)`).
5. **`expr?`** requires exactly one success variant, `.ok(_)` or `.some(_)`. The expression's type is that variant's payload. All other variants are returned unchanged and must be a subtype of the function's return type.

Runtime representation in Go: one struct per tag name, `type Tag_some struct{ Payload any }` (`struct{}` without payload); unions are `any` and type switches. Because the payload is stored as `any`, subtyping (rule 3) and `?` (rule 5) need no conversion at runtime.

## Evidence

- `prototypes/payload-tags/model`: an executable model of rules 1–5 with 17 tests. It includes the collapse of today's `T | .none`, nested options, iterators over their own end marker, merged payloads, covariance and `?`. Run with `cargo test` in that directory.
- `prototypes/payload-tags/go-runtime`: `example.duck` hand-compiled to `main.go` in the proposed representation. It passes `go vet`, and `go run .` matches `expected.stdout`.

## Consequences

- `?` errors are E0215 (no single success variant) and E0201 (early-returned variants do not fit the return type).
- `std::opt::Opt` and `std::result::Result` are type aliases whose methods come from generic `extend` blocks (`extend<T> Opt<T> { … }`). The methods belong to a type that is the same as the extended one: a value of type `.some(Int)` gets them once it is declared or returned as `Opt<Int>`.
- `std::col::Iter<T>` stays a struct, because an iterator hides how it gets its values. Its `next_fn` returns `Opt<T>`, so iterators are correct for every `T`.
- Functions now often end with `.none`. So a `.` after a statement that ends with a block (`for x in xs { … }`) always starts a new expression, on the same line too. To call a method on the block, put it into parentheses: `(if a { b } else { c }).len()`.
- Every payload is stored in an interface, which can cost an allocation. If benchmarks show a problem, the backend can specialize unions whose members are statically known; the language rules don't change.

## Alternatives considered

- **Nominal enums (`enum Opt<T> { Some(T), None }`)**: they solve the collapse too, but add a second sum-type concept next to tags and lose the structural subtyping that unions already have.
- **Keep untagged unions and document the pitfall**: leaves generic containers incorrect for some `T`, which is not acceptable for a standard library.
