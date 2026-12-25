# 0019: An empty variable gets its type from its uses

- Status: proposed (2026-12-21), implemented
- Date: 2026-12-21

## Context

`let names = [];` was an error (E0202) even if the next line was `names.push("Ada");`, and so was `Map::new()`. Lists and maps are often filled in a loop, and every such variable needed a type that the reader could see two lines further down. Literals had gaps of the same kind: `[{ tags: [] }, { tags: ["new"] }]` was an error, and `[("sky", .blue), ("rose", .red)]` held a union of tuples that nothing could take apart.

## Decision

**1. The uses of a variable complete its type.** If the value of a `let` or `const` leaves its type open, everything that happens to the variable in the same function counts: what is put in (`push`, `set`, `x[0] = …`, `x = …`), and where it is passed, returned or stored. A place with a declared type counts more than what is put in, so a wrong `push` is reported and not the `return`.

This also holds for the parts of a value (`pair.0.push(…)`, `let (names, ages) = ([], []);`) and for the parameters of a lambda: in `numbers.fold([], fn(list, number) { list.push(number); list })`, the lambda says what `[]` holds. If nothing is put in, a value next to the variable counts: `[names, ["Ada"]]`, `names == ["Ada"]`, the other branch of an `if`, or a copy that is filled.

**2. Without such a place, the type holds everything that is put in.** After `push(1)` and `push("a")` it is `(Int | String)[]`, exactly as for `[1, "a"]`.

**3. Rows stay rows.** Elements of an array that are tuples of one length, ducks with the same fields, or arrays are joined column by column: `[("sky", .blue), ("rose", .red)]` is `(String, .blue | .red)[]`. Whole numbers written next to a `Float` are `Float`.

**4. If nothing says it, it stays an error** (E0202, E0221). A declared variable is not guessed: `let states = [.open];` holds `.open` only.

```duck
let counts = Map::new();           // before: Map::new<String, Int>()
for word in words {
    counts.set(word, counts.get(word).or_else(0) + 1);
}
```

## Consequences

- A body with an open variable is checked again with what the round before showed, normally once (`typechecker/inference_variables.rs`); other bodies cost nothing.
- Joining rows forgets which values stood together. Code that needs `{ kind: .a, size: Int } | { kind: .b, name: String }` writes the type, as before.
- Existing annotations stay valid.

## Alternatives considered

- **The first use decides**, as in Rust: `xs.push(.a); xs.push(.b)` would be an error, although `[.a, .b]` is none.
- **Type variables in the checker**: every comparison of types would have to know them; checking again needs none of it.
- **Joining also for variables that start filled** (`let states = [.open]; states.push(.done)`): the type of a variable would depend on code far away even where it looks complete.
