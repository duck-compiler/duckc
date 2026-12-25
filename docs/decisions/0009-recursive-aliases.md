# 0009: Recursive type aliases

- Status: accepted
- Date: 2026-12-20

## Context

Syntax trees, JSON and lists are unions that contain themselves:

```duck
type Expr = .num(Int) | .add((Expr, Expr)) | .neg(Expr);
```

Aliases are transparent: `Expr` is the union, not a type with that name. Expanding it never ends. Until now the inner `Expr` silently became a type without checks. Structs can be recursive because they are nominal, but a struct cannot be a union.

## Decision

1. An alias may mention itself, also through other aliases and with type parameters (`Tree<T>`). It stays transparent: `match`, fields and assignability work as if it were written out.
2. Messages call it by its name (`Expr`, `Tree<Int>`).
3. Two recursive aliases with the same structure are the same for assignability.
4. A cycle has to pass a tag, a union or an object, and a value has to be able to end (E0220).

## Implementation

`Types` represents such a type as a cycle: its ID occurs in its own `TyKind`. `open_recursive` hands out the ID when `expand_alias` meets an alias inside itself; `close_recursive` gives it its kind, or says why that is impossible. The pair of alias and type arguments identifies the type, so `Tree<Int>` gets the same ID from source and from substitution.

Go sees no cycle: unions and payloads are `any`, and objects have generated names.

## Consequences

Code that walks through types has to stop at recursive types it has seen; `Types::any_part` does this for searches.

## Alternatives considered

- **A `TyKind` for a mention by name** that is expanded when it is looked at: every place that looks at a kind would have to expand it, and a forgotten one fails only for recursive types.
- **Nominal types (`enum`)**: a second way to declare unions, which do not fit the structural tags of ADR 0001.
