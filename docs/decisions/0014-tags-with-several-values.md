# 0014: Several values in a tag

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

A tag carries one payload (ADR 0001), so several values had to be a tuple with its own parentheses: `.moved((id, status))`.

## Decision

`.tag(first, second)` is another way to write `.tag((first, second))`, in types, values and patterns.

```duck
type Change = .moved(Int, Status) | .removed(Int);

match change {
    .moved(id, status) => …,
    .removed(id) => …,
}
```

The parser builds the tuple, so no later phase knows the difference, and the rules of ADR 0001 stay as they are: `.moved(both)` binds the tuple, and `.moved(pair)` takes one that exists. The formatter, error messages and `to_string` use the short form. A comma after a single value changes nothing: `.removed(id,)` is `.removed(id)`. In JSON the payload is still an array: `{"moved": [1, "doing"]}`.

## Consequences

- Existing code keeps working; `dargo fmt` rewrites it.
- The grammars in `editors/` know the short form; the dev extension for Zed has to be installed again.

## Alternatives considered

- **Payloads with several values of their own**, next to tuples: a second kind of product type, and generic code such as `Opt<T>` could not pass them on.
- **Named fields**: `.moved({ id: 1, status: .doing })` works already; matching on the fields needs patterns for objects and can be added later.
