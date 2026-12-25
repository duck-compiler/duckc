# 0008: Literal, tuple and alternative patterns

- Status: accepted
- Date: 2026-12-20

## Context

`match` tests types and tags (`n: Int`, `.some(user)`). Two everyday cases need detours:

- comparing with values, which takes a chain of `if` or a guard for each arm (`n: Int if n == 0`);
- looking at two values at once, which takes nested matches, although tuples exist.

## Decision

Three more patterns:

```duck
match status {
    200 | 204 => "fine",
    404 => "missing",
    _ => "broken",
}

match (left, right) {
    (.some(a), .some(b)) => a + b,
    (.some(only), .none) => only,
    _ => 0,
}
```

1. **Literals**: integers (also negative), strings, characters, `true` and `false`. The literal has to fit a member of the matched type. There are no `Float` literals, because comparing floats for equality is rarely what is meant.
2. **Tuples**: `(pattern, pattern, …)`. As in a tag payload, a lone name is a type if there is a type with that name, and binds the element otherwise.
3. **Alternatives**: `pattern | pattern`. They cannot bind names, so no arm has a name that only sometimes has a value.
4. **References are followed**: a tag, tuple or literal pattern also looks through `&T`.
5. **Exhaustiveness** sees tags, tuples, `true`/`false` and types, in any nesting, and names the missing cases: `(.none, .some(_))`. Numbers, strings and characters always need an arm for the rest.
6. A pattern that cannot match any value of the matched type gets a warning (E0219), because it is usually a misspelled tag.
7. An arm whose values the arms before it already take gets a warning (E0415), also if the match as a whole is not finished there: a second `.a`, `404` or `.some(1)`. Arms with a guard do not take values away from later ones.

## Evidence

`src/backend/typechecker/exhaustiveness.rs` computes the missing cases with the algorithm for pattern matrices by Maranget ([*Warnings for pattern matching*](http://moscova.inria.fr/~maranget/papers/warn/index.html)), specialized to Duck's unions. Its work grows with the patterns that are written, not with the size of the types.

## Consequences

- `match` can replace most `if`/`else if` chains over one value.
- The grammars for editors follow (`docs/editors/README.md`).
- `let`, `const` and `for` take tuples apart in the same way: `let (left, right) = pair;`.

## Alternatives considered

- **Ranges (`1..9`)**: guards say the same thing, and ranges would need the checker to reason about numbers to be useful for exhaustiveness.
- **Bindings in alternatives if every alternative binds the same names**: needs rules for the types of these names, for a case that a second arm covers.
