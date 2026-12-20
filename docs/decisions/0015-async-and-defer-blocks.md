# 0015: `async` and `defer` blocks

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

`async a().b()` evaluates `a()` at once and runs only `b()` in the background. So `async server.listen(":8080").expect("…")` waits for `listen` and never goes on. Running several calls in the background needed a function that is called on the spot: `async (fn() { … })();`.

## Decision

`async { … }` runs the whole block in the background, and `defer { … }` runs it at the end of the function. Both are the same as calling a function without a name that has this body:

```duck
async {
    server.listen(":8080").expect("cannot serve");
}

const total = async { slow_sum(numbers) };
println(total.wait().to_string());
```

- `return` and `?` leave the block, not the function around it.
- The last expression of the block is sent to the channel, as the result of a call is.
- Variables from outside are shared, not copied.
- As a statement, it needs no `;`, like `if` and `for`. A `.` after the block belongs to the channel: `async { 1 }.wait()`.

`async f(a)` and `defer f(a)` stay as they are.

## Consequences

- An ignored `.err` inside such a block is reported (E0226), also one that `?` returns.
- `break` and `continue` cannot leave the block, as in any function (E0227).

## Alternatives considered

- **Running all of `async a().b()` in the background**: differs from `defer` and from Go, where [the function value and the arguments are evaluated at once](https://go.dev/ref/spec#Go_statements), and changes when existing code evaluates its arguments.
