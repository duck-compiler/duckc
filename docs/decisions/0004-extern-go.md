# 0004: `extern go` functions and companion Go files

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

The standard library contains 211 `go { … }` blocks in 24 files (`std/time/time.duck` alone has 39). They depend on how the compiler translates Duck: Duck locals by name, `$ = …` for the result, `(*self).field` because methods take `self *S`, tag types such as `Tag__err{}` (ADR 0003 calls all of these "not an API"). Every change to the backend can break them. The Go code has no editor support either: gopls never sees it.

The Go part of the std is also pasted into each generated `main.go`.

## Decision

**1. Declaration.** A function without a body, implemented in Go:

```duck
// std/col/arrays.duck
extern go fn append_element<T>(elements: T[], element: T) -> T[];

extend<T> T[] {
    fn push(element: T) {
        *self = append_element(*self, element);
    }
}
```

```go
// std/col/col.go
package col

func AppendElement[T any](elements []T, element T) []T {
	return append(elements, element)
}
```

The Go name is the Duck name in PascalCase (`append_element` → `AppendElement`), so it is exported and still recognizable. Type parameters keep their order.

**2. Companion files.** The `.go` files in the directory of a Duck module form one Go package, named after the directory. The compiler copies them into the build and imports the package where an `extern go fn` of that directory is called. Companion files import whatever they need; they never see generated code.

**3. Types at the boundary (the ABI).** Only types whose Go form is fixed by ADR 0003 and does not depend on generated names:

| Duck | Go |
|---|---|
| `Int`, `UInt`, `Byte`, `Float`, `Bool`, `Char`, `String` | `int`, `uint`, `byte`, `float64`, `bool`, `rune`, `string` |
| return type `()` or `!` | no result; a `!` function must not return (`os.Exit`, `panic`) |
| `T[]` | `[]T` |
| `(A, B)` | `duckrt.Tuple2[A, B]` from `duckprogram/duckrt` |
| `fn(A) -> B` | `func(A) B` |
| `go "T"` | `T`; placeholders such as `go "chan {T}"` take the type arguments |
| `Html` | `duckrt.Html` from `duckprogram/duckrt` (added by ADR 0006) |
| a type parameter `T` | a Go type parameter (`any`, or `comparable` where Go needs it); calls pass the type arguments explicitly |

Structs, ducks, unions, tags and references are rejected in an `extern go` signature (E0216). Duck code builds them from ABI values, for example a failure as a tuple:

```duck
extern go fn stat_size(path: String) -> (Int, Bool);

fn size() -> Int | .err {
    const stat = stat_size(self.path_ref);
    if stat.1 { stat.0 } else { .err }
}
```

**4. Values.** Arguments are passed without the copy Duck makes when it stores an array (ADR 0003 rule 1), so `self.elems = append_element(self.elems, x)` stays amortized O(1). In exchange, Go code must not change an array it received; to change one it returns a new one. (`remove_position` in `std/col` is an exception: `Map` gives it buckets that nothing else uses.) State that is shared on purpose (a mutex, a channel, a file) lives in a `go "…"` value such as `go "*sync.Mutex"`.

**5. Build.** Every program is built in a Go module named `duckprogram`; the runtime is its package `duckprogram/duckrt`, which companion files import for tuples. The companion packages a program reaches are copied to `duckgo/std/<module>` (or `duckgo/app/<directory>` for application code) and imported under an alias such as `duckgo_std_col`. `dargo` builds with [`-trimpath`](https://pkg.go.dev/cmd/go#hdr-Compile_packages_and_dependencies), which removes directories from the result. Measured with Go 1.25, a second program in another directory then compiles no package again: the runtime and the companion packages are compiled once and served from Go's cache for every later program. The Duck part of std stays in the generated program: it is monomorphized per program (`Map<String, Game>`), and only reachable functions are emitted. "Not copied into every program" therefore means the Go code, which is all that a separate package can hold.

## Consequences

- The blocks move into one `.go` file per std module (12 files), which `go vet` and `go test` can check. Many blocks were only loops over fields and became ordinary Duck code that the checker understands (mutating methods, types of results), instead of `go { … } as T`.
- Go state that must be shared lives behind a Go pointer (`go "*sync.Mutex"`, `go "*{T}"`): copies of `Mutex` and `WaitGroup` share their state.
- Backend changes no longer break the std, as long as the table in rule 3 holds. The table is versioned with this ADR.
- Some std functions get a little longer: building tags and structs moves from Go into Duck.
- Inline Go in application code is decided separately (ADR 0005).

## Alternatives considered

- **Keep inline Go and document the generated names**: makes the mangling scheme a public API, which ADR 0003 just ruled out.
- **Explicit Go names** (`extern go "AppendElement" fn append_element…`): more flexible, but every declaration repeats its name; the PascalCase rule covers the std, and an explicit name can be added later without breaking anything.
- **Pointers in the ABI** (`&T[]`, an array that the companion code is allowed to change): matches duckc's style, but contradicts ADR 0002 (references are read-only) and hides changes from the mutability check.
