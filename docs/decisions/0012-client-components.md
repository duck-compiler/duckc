# 0012: Client components in TypeScript

- Status: accepted (2026-12-21)
- Date: 2026-12-20

## Context

`docs/vision.md` wants client components in TypeScript with typed access to actions, without Node, a bundler or `node_modules`. Until now, components were JavaScript rewritten to `htm` templates by a scanner of our own, and every page loaded Preact and `htm` from `esm.sh`.

## Decision

**1. `component Name(props: P) tsx { … }`** holds the body of a function in TypeScript with JSX. dargo translates it itself (`src/backend/jsx_components`). Types become spaces, as [Node.js strips them](https://nodejs.org/api/typescript.html), so every line of the script stays where it is in the Duck file. Only TypeScript that can be erased is allowed, like TypeScript's [`erasableSyntaxOnly`](https://www.typescriptlang.org/tsconfig/erasableSyntaxOnly.html): `enum`, `namespace` and parameter properties are errors with a suggestion. Syntax errors are diagnostics at their place in the Duck file (E0224).

**2. Every component is a JavaScript module** that the program answers at `/_duck/components/<path>.js`. A page imports the components it shows. Names cannot clash, and browsers keep the files as long as they do not change (`ETag`).

**3. Preact comes from the program**, at a pinned version in `runtime/duckrt/libraries`. JSX becomes calls of Preact's JSX runtime; `htm` is gone.

**4. Names.** Other components and the hooks of Preact need no import. Imports stand in the body:

```duck
component TodoList(props: { todos: Todo[] }) tsx {
    import { toggle_todo } from "duck:actions";
    const [todos, setTodos] = useState(props.todos);
    return <ul>{todos.map(todo =>
        <li onClick={async () => setTodos(await toggle_todo(todo.id))}>{todo.title}</li>
    )}</ul>;
}
```

The compiler replaces every import by the address of the module, so pages need no import map, and an unknown library is a compile error.

**5. Actions may return data.** An action whose return type is data answers with JSON; a component gets it as the value of a `Promise`. Event attributes take only actions that return `Html`, `.redirect(String)` or `.none`. A component may call those too; the answer then changes the page as it does for an event. Only actions that some used component imports, or some markup names, can be called from outside.

**6. `dargo check --client`** lets TypeScript check the bodies with the types of the Duck code and reports its errors in the Duck file (E0225). The language server does the same when a file is opened or saved. Both need an installed `tsc`; nothing else does.

**7. `dargo vendor <package>@<version>`** downloads a library as one ES module from `esm.sh` to `vendor/<package>.js`. The file is checked in and served by the program. `vendor/preact/compat.js` is what libraries made for React need. There is no list of libraries and no hash: the first line of the file says where it is from, and git notices changes.

## Consequences

- dargo has its own parser for TypeScript with JSX. It checks the syntax and which names are declared, not the types.
- JSX treats white space and entities as everywhere else; `htm` did not. `html` and `htm` are no longer available by themselves.
- A component that only other components use has no address until one of them is used.
- Vendored libraries have the type `any`.
- A page with many components makes many small requests.
- A Duck package cannot bring JavaScript libraries along; the project that uses it has to vendor them.

## Alternatives considered

- **oxc**, the first translator: 108 crates when it was in use, of a library at [version 0.x](https://github.com/oxc-project/oxc/blob/main/crates/oxc/Cargo.toml) (0.164 in December 2026), for a task that needs a parser and no transformation of types. Compared on 18 000 generated components before it went, the two gave the same JavaScript.
- **esbuild**: [written in Go](https://esbuild.github.io/faq/#why-is-esbuild-fast), so it cannot run inside dargo. It would be a program to download for each platform.
- **An import map**: every page would need it before its first module, also pages that get their first component from an action.
- **A generated module `duck:actions`**: actions of the same name in different modules would clash. Each component gets only the functions it imports.
- **Packages straight from npm**: many consist of CommonJS or hundreds of files, so dargo would need a bundler.
- **Checking types on every build**: needs TypeScript on every computer and starts another program on each build.
