# 0007: Packages

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

A program has two roots today: its own modules and `std`. duckc had no packages: it linked the `src/` directory of every dependency into a copy of the project, so a dependency became a directory module. All of its files were included, even its `main.duck`. It had no dependencies of its own, and what it contained depended on how its files were laid out.

A dependency becomes a package: a root of its own, used like `std`. This ADR decides what a package means in the language.

Trying the current compiler with several modules showed three rules that work only by luck, and that packages by different authors would break:

- `module std { … }` silently hides the standard library; the error then says that `::std` has no `io`.
- Two `extend Int { fn double() … }` in different modules: the one loaded first wins, without a message.
- `one2::a::b` and `one2::a__b` get the same Go name `Fn_one2__a__b`, so the Go build fails.

## Decision

**1. A package is a project with `src/lib.duck`.** That file is the root module; `module name;` loads further files from there, as in a program. A `main.duck` next to it does not belong to the package. A dependency without `src/lib.duck` is an error that names the missing file.

```toml
# dargo.toml of the program
[dependencies]
json_tools = { path = "../json-tools" }
```

```duck
// ../json-tools/src/lib.duck
module pretty;
fn parse(text: String) -> Document | .err { … }

// src/main.duck of the program
use json_tools::parse;
use json_tools::pretty::print;
```

A program in the same project uses the library as an ordinary module: `module lib;` in `main.duck`. A project with only `lib.duck` is a library: `check` and `test` work, `build` and `run` say that it has no program. In a project with programs, `check` and `test` include `lib.duck` too.

**2. The key in `[dependencies]` is the name in Duck code.** It is written like a module name: lowercase letters, digits and `_`, starting with a letter; keywords and `std` are not allowed. It may differ from the `name` in the dependency's own `dargo.toml`, so a project can always avoid a conflict by choosing another key.

**3. The name of a dependency has one meaning in the whole package.** Like `std`, it is visible in every module without a declaration. Defining or importing a different module or type with the name of a dependency, or with the name `std`, is an error (E0402) wherever it happens. `::name` still starts at the root of the package that contains the code.

**4. A package sees only its own dependencies and `std`.** Names of a dependency's dependencies cannot be written. Their values can still be used: if `json_tools::load()` returns a struct of a package the program does not list, the program can read its fields and call its methods.

A package that several others depend on is loaded once, whatever they call it, so its types are the same everywhere. A package is identified by its directory, or by repository and commit for git. Cycles are errors that show the way around.

**5. Names found without a path have an order.** `extend` methods, and components used as tags in JSX, are found by name alone. Only these are considered:

1. those in the package that contains the use;
2. those in its direct dependencies and in `std`.

The first step that finds something decides. If one step finds several, that is an error at the use (E0406), which lists all of them. Components have one step before these, as today: the module that contains the use. A package can therefore add an extension without changing what the program's own extensions mean.

**6. Everything in a package is reachable, except what is `private`** (E0412). `use` does not re-export: `lib.duck` offers what it defines and the modules it declares. Re-exports need an ADR of their own.

**7. Go.** Dependencies follow the same rules as applications: `extern go fn` with companion files (ADR 0004) and inline Go (ADR 0005). Companion packages are copied to `duckgo/dep/<package>/<directory>`, next to `duckgo/std` and `duckgo/app`. dargo never runs scripts from a package.

Generated names stay unspecified (ADR 0003) and become unique by construction: if two definitions get the same name, the later one gets a number. This covers `a__b`, packages of the same name, and component names in the browser script, where the tags that refer to them are renamed as well.

**8. Diagnostics.** Errors in a dependency are reported with their source, and the build stops. Warnings in a dependency are not shown, as in `std`; they appear when its author checks it. `dargo test` runs only the tests of the project itself.

**9. A single file belongs to the project it lies in.** `dargo run src/tool.duck` can use the dependencies of the nearest `dargo.toml` above the file. Without one, it has none. The language server needs the same rule.

## Consequences

- `SourceTree` holds a list of packages, each with its root module and the names of its dependencies, and replaces the special case `std_root`. `std` becomes a package that every other one depends on.
- Generated Go for programs without dependencies does not change, except where names collided before.
- Rules 3 and 5 can reject programs that compile today: a module named `std`, and extensions or components with equal names. Neither the std nor the test corpus has such a program.
- Adding an extension to a package can make a call in a dependent program ambiguous, if another dependency has the same one. The program then gets an error instead of changing its behavior. There is no syntax to choose one; the program can define its own, which wins.
- Go modules that companion files import are locked in `dargo.lock`, like the commits of git dependencies.

## Alternatives considered

- **All files in `src/` as the package** (duckc): no declared root, `main.duck` becomes part of the library, and a new file changes the interface.
- **The dependency's own `name` as the name in Duck code**: one line shorter, but two packages with the same name could never be used together.
- **A module silently hides a dependency**, as it does today: adding `module json` deep in a program would change what `json::…` means there. Since the key is free to choose, an error costs little.
- **Extensions only after `use`** (like Rust's traits): the most precise rule, but `extend` blocks have no name to import, and the std's extensions must work everywhere. It can be added later for ambiguous cases.
- **Extensions of all packages everywhere**: a dependency of a dependency could break the program, although it is not listed anywhere.
- **`pub` instead of `private`**: every item that others use would need the word.
- **A single file never has dependencies**: simpler, but `dargo test src/parser.duck` would fail in every project that has some.
