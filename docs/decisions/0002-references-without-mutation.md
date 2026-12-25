# 0002: No `mut`: read-only references, inferred mutating methods

- Status: accepted
- Date: 2026-12-19

## Context

duckc has `&T`, `&mut T`, `*`, `mut fn` methods, `mut fn` lambdas and `mut fn(...)` function types on top of a garbage-collected runtime. Without a borrow checker, `&mut` gives no aliasing guarantee, but it carries the full syntax burden (`&mut &mut [&mut &mut S {..}]`, `***part_ref = …`). The `mut fn` markers add a second axis to every function type.

The team decided: references as a concept stay; the keyword `mut` goes away completely.

## Decision

**`mut` is not a keyword.** It is an ordinary identifier. All mutability follows from three things that already exist: `const`, `let` and the method body.

1. **Bindings.** `const` bindings are immutable, `let` bindings are mutable. Assignment copies the value (value semantics). Parameters are local copies: a function may change them, and the caller never sees it.
2. **References.** `&expr` creates a read-only view without copying (a pointer in Go). It shows later changes of the original. `&T` is the type, `*reference` reads, and field access and method calls dereference automatically. Assigning through a reference is an error (E0303).
3. **Methods.** A method is *mutating* if its body assigns to a place rooted at `self` or calls a mutating method on such a place. The compiler infers this (a fixpoint over the methods of a type, so chains like `increment_twice → increment` are covered). A mutating method may only be called on a mutable place: a `let` binding, a field or element of one, or a temporary. Calling it on a `const` or through a reference is an error (E0302), and the error points at the line in the method that makes it mutating.
4. **Lambdas** may assign to captured `let` variables; captured `const` variables stay immutable (E0301). Function types no longer distinguish mutating from non-mutating functions.
5. **Changing the caller's data** happens through methods on the receiver, including methods added with `extend` (`numbers.fill(0)`), or by returning the new value. Free functions cannot modify their arguments.
6. **Shared mutable state** uses an explicit std type, `std::sync::Mutex<T>` (`get`, `update(fn(T) -> T)`).

```duck
struct Counter {
    count: Int,
} impl {
    fn increment() { self.count = self.count + 1; }   // inferred: mutating
    fn current() -> Int { self.count }                 // inferred: read-only
}

fn main() {
    let counter = Counter { count: 0 };
    counter.increment();                  // ok: let binding
    const frozen = Counter { count: 5 };
    frozen.current();                     // ok: read-only method
    frozen.increment();                   // E0302: `increment` changes `self.count` (line 4)
    const view = &counter;
    view.increment();                     // E0302: references are read-only
}
```

## Consequences

- **Less to learn and less compiler code:** one rule (`const` versus `let`) instead of `&`/`&mut`/`mut fn`/`mut fn`-types; no reference kinds in the type checker.
- **Mutability is part of a method's API, but implicit.** Changing a method body can make callers on `const` values fail. The diagnostic names the line that makes the method mutating. Hover does not show it yet.
- **No in-place `match`/`for` bindings.** Mutation inside a `match` is written as reassignment: `z = match z { count: Int => count + 1, other => other };`. In-place loops use indices or methods.
- **No builder chaining on mutating methods** (`list.push(1).push(2)`): a mutating method returns a value, not a place.
- **Payload covariance (ADR 0001) stays sound,** because nothing can write into a tag's payload through a reference.
- **Ducks and method values:** a struct's methods used as duck fields act on the value stored in the duck (its own copy), consistent with value semantics.
- **Go backend:** methods of structs, and all that change `self`, get a pointer to it. Read-only methods on `const` values need no copy.
- **Inline Go:** a method whose `go { … }` code assigns to a place starting with `(*self)` is mutating. Writing through a pointer held by `self` is not, which is how `Mutex` shares state (point 6).
- **Through a reference it is always E0303,** even when the root binding is `const`, because `let` would not help.

## Alternatives considered

- **`mut` parameters (in-out) plus `mut fn`:** explicit at every call site, but keeps the keyword the team wants to drop.
- **Remove `&` as well:** loses cheap shared views and linked structures, which the team wants to keep.
- **No `const` check for methods at all:** simplest, but `const` would then only forbid reassignment, which makes it much less useful.
