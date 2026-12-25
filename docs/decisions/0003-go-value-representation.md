# 0003: Go representation of Duck values

- Status: accepted (2026-12-19)
- Date: 2026-12-19

## Context

How a Duck value looks in Go decides how structs, ducks, tags, generics and the std are translated.

duckc's representation:

- Structs are `*Struct_S`; value semantics are emulated by copying at every assignment, argument and field read (`tests/run/references/copy_on_use.duck`).
- Ducks (`{ name: String }`) are Go interfaces with `Getname()` and `GetPtrname()` methods, generated for every struct that could become a duck. Every duck field access is a dynamic call, also where the concrete type is known.
- Names are mangled (`Struct_____int`, `Tag__none`, `field_0`), and those names leak: 12 run tests print Go values with `fmt.Println` or call `Getx()` inside `go { … }`, so their expected output (`&{hallo}`, `Struct_____int{x: 300}`) is a detail of duckc's code generator, not of the language.

Since ADR 0002, references are read-only and a value can only change through its own binding. That makes Go's own value semantics a direct fit.

## Decision

| Duck | Go |
|---|---|
| `Int`, `Float`, `Bool`, `String`, `Char`, `UInt`, `Byte` | `int`, `float64`, `bool`, `string`, `rune`, `uint`, `byte` |
| `()` | `struct{}` |
| `struct S` | value type `S`; its methods take a pointer `self *S` (rule 4) |
| `&T` | `*T` |
| `T[]` | `[]T`; copied on assignment, because copies of a Go slice [share their elements](https://go.dev/ref/spec#Slice_types) |
| tuple `(A, B)` | `duckrt.Tuple2[A, B]{ Item0 A; Item1 B }`, a generic struct of the runtime |
| duck `{ a: A }` as a value | generated struct per shape `Duck_a{ a A }`; a struct converts by copying the fields |
| duck `&{ a: A }` | generated interface with getters, implemented by `*S` and `*Duck_…` (**not built yet**: converting `&S` to it is E9999) |
| union, tag | `any` with one struct per tag name, `Tag_name{ Payload any }` (ADR 0001) |
| `fn(A) -> B` | `func(A) B` |
| generics | monomorphized; one Go declaration per instance |

Rules:

1. **Value semantics come from Go.** A struct assignment copies the struct; values that contain slices are deep-copied by a generated `clone` function where they are read from a variable, field or element to be stored. The copy is left out where nothing can notice it: for an argument that the function only reads, and for a variable that is not read after the call (`list = append(list, 1)`). Copies of a union share its payload, which nothing changes in place: what `?` or `as` takes out is copied before it is stored or changed. Methods take `*S`, because ADR 0002 lets a method change `self`; calling one on a temporary first stores it in a local.
2. **Ducks are copies unless behind a reference.** Because a duck value cannot observe later changes to its source (value semantics), converting a struct to `{ a: A }` copies the fields into the shape struct. Field access is then a plain field read. Only `&{ a: A }` needs to see the original, so only references to ducks use interfaces. duckc generates getters for every struct; this generates them only for shapes used behind `&`.
3. **Names are not part of the language.** Generated Go names follow the table, with module paths joined by `__` and instance arguments appended. Inline `go { … }` may use Duck locals and parameters by name, but not generated type or field names.
4. **Methods are plain functions** taking `self *S` (or, in an `extend` block, the value), not Go methods. Plain functions treat struct methods, extension methods and static methods alike. Generated `DuckString` methods are the exception, because `duckrt.ToString` finds them through an interface.
5. **Integers are Go's `int` and `uint`**, which have [32 or 64 bits](https://go.dev/ref/spec#Numeric_types), depending on the platform; on amd64 and arm64 they have 64. Go's APIs take `int` ([`strconv.Itoa`](https://pkg.go.dev/strconv#Itoa)), so no conversion is needed.

## Consequences

- Structs need no pointer and no copy per read, unlike in duckc; duck field access is a field read instead of an interface call.
- Converting a large struct to a duck copies it. If it matters, the backend may convert lazily, without changing the language.
- `duckrt` implements `to_string` and `to_json` itself, so output no longer depends on Go's `%v` formatting.

## Alternatives considered

- **Keep duckc's representation** (`*S`, getter interfaces everywhere): known to work, but copies on every read, makes every duck access dynamic, and keeps generated names as de-facto API.
- **Go generics instead of monomorphization**: smaller output, but Go's generics cannot express unions, ducks or methods with extra type parameters, so a second path would be needed anyway.
- **Ducks always as interfaces** (no shape structs): avoids the copy on conversion, but every access stays dynamic, and copying a duck value would need a generated `Clone` on the interface.
