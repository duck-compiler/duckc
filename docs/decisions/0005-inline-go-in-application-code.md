# 0005: Inline Go in application code

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

With ADR 0004 the standard library no longer needs `go { … }`. Application code still uses it: 19 run tests contain inline Go, mostly to call a Go package directly (`go { fmt.Println(x) }`, `cobra.Command{}`), some to read Duck values. Without it, Duck would force every small use of a Go package into a companion file.

## Decision

`go { … }` stays for application code, with a documented, small contract:

- Duck locals and parameters are visible under their Duck name, unless Go reserves the name or the generated code relies on it (`map`, `len`); such a local cannot be used from inline Go (E0407).
- A block with a value writes it to `$`: `const now = go { $ = time.Now() } as go "time.Time";`. A block without `$` is a statement.
- Values have their ADR 0003 form, restricted to the ABI types of ADR 0004 rule 3. Fields of structs and ducks, tags, unions and every generated name (`Fn_…`, `St_…`, `Tag__…`, `Duck_…`) are not part of the contract.
- `use go "pkg"` imports a package for the blocks of the module.
- A block that assigns to a local counts as changing it (ADR 0002).

## Consequences

- Programs like `go { fmt.Println(x) }` keep working; reading `(*self).field` or naming tag types from inline Go becomes unsupported. The compiler cannot check Go text completely, so the contract is enforced by documentation and a warning, E0405, for generated names (`Tag__`, `St_`, `Fn_`, `Duck_`, `Gl_`, `Json_`) found in a block. A Duck variable whose name Go reserves (`map`, `len`) is out of reach; a block that uses the word as a variable gets the warning E0407. The standard library itself has no inline Go since milestone M5.
- Tests that use non-contract parts are rewritten (they already carry "Adjusted for ADR 0003" notes where this happened).
- The std stops using inline Go entirely (ADR 0004), which the std CI checks.

## Alternatives considered

- **Duck without `go { … }`**: cleanest, but makes small Go calls costly and breaks typical usage in 19 run tests.
- **Keep it without a contract**: every backend change could break user programs silently.
