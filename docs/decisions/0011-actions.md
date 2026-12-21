# 0011: Actions and the parts of a page they change

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

`docs/vision.md`: forms, filters and lists need no client framework. The browser tells the server what the user did, the server answers with the changed part of the page, and nobody writes routes, DTOs or `fetch`. Open were: how a function becomes callable from the network, how markup names it, and how the answer finds its place.

## Decision

**1. `action` declares a function that pages may call.**

```duck
action toggle_todo(id: Int) -> Html {
    todos.toggle(id);
    TodoList({ todos: todos.all() })
}
```

It is a function in every other respect; Duck code calls it as usual. The word is its own because the difference matters: everyone can send any arguments to an action, so it must check who is asking. `action` is no reserved word; it counts only before a name at the start of an item.

**2. An event attribute of an element takes a call of an action.**

```duck
<button onclick={toggle_todo(todo.id)}>Done</button>
<form onsubmit={add_todo()}> … </form>
<input name="query" oninput={search()} />
```

The arguments are evaluated when the page is built, checked like those of every call, and sent back when the event happens. Any other value in braces is an error (E0223); JavaScript is written as text (`onclick="…"`). The events are `onclick`, `ondblclick`, `onsubmit`, `onchange`, `oninput`, `onfocus` and `onblur`.

**3. Parameters** are types that can be sent as JSON. Two more are filled in by the server and left out in the event attribute: `Req`, with the fields of the surrounding form in `request.form()`, and `&Res`, for cookies and headers. They come first:

```duck
action add_todo(request: Req) -> Html {
    match NewTodo::parse_form(request.form()) {
        .ok(todo) => { todos.add(todo); Page() },
        .invalid(form) => TodoForm({ form: form }),
    }
}
```

**4. The answer** is `Html`, or a union of `Html` with `.redirect(String)` and `.none` (nothing changes). Each element at the top of the markup replaces the element of the page that has the same `id`. An answer may have several of them.

**5. The browser changes only what differs.** The old element is turned into the new one node by node, so focus, scroll position, open `<details>` and running animations survive. What the user typed while the request was running is kept.

**6. One request at a time.** While a click or submit is being answered, the element has `aria-busy="true"` and ignores further ones. A new `input`, `change`, `focus` or `blur` cancels the previous request of the element; `input` waits until the user pauses.

**7. Protocol.** `POST /_duck/action/<name>` with the form's fields as `multipart/form-data` and the arguments as JSON in `duck:arguments`. `HttpServer` answers it; only actions that some reachable markup names are known. Requests from other sites are refused ([`Sec-Fetch-Site`](https://developer.mozilla.org/en-US/docs/Web/HTTP/Reference/Headers/Sec-Fetch-Site), otherwise `Origin`). Pages with event attributes load one script from `/_duck/page.js`; others stay free of JavaScript.

*Extended by [ADR 0012](0012-client-components.md): an action may also return data, for client components.*

## Consequences

- Arguments are visible and can be changed by the user. `delete_todo(id)` has to check whether this user may delete it.
- Arguments of a schema type are checked by its rules.
- An element that should be replaced needs an `id`. A missing one is a message in the browser's console, not a compile error.
- Client components in an answer start anew; their state is lost.
- Without JavaScript the event attributes do nothing. A form that has to work then also gets `method` and `action` with a route of its own.

## Alternatives considered

- **Every function can be an action**, recognized by its use in an event attribute: shorter, but the security boundary would be invisible where the function is written.
- **A target in the markup** (`target="#list"`, like [`hx-target`](https://htmx.org/attributes/hx-target/) of htmx): strings that break silently when an `id` changes, and only one target per answer.
- **The template that contains the element is replaced**: no `id` needed, but then a template has an identity at run time, and a counter in the page header could not be updated.
- **Server state per page (live view)**: planned as its own mode, see the vision.
