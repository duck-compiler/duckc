# 0017: Fields that are absent

- Status: accepted (2026-12-21), implemented
- Date: 2026-12-20

## Context

JSON tells three things apart: a field with a value, a field that is `null`, and a field that is not there at all. A request that changes part of a record (`PATCH`) needs all three: `{"note": null}` clears the note, `{}` leaves it as it is.

Duck has `.none` for the value that is not there (ADR 0018). A field of type `T | .none` that is missing in JSON reads as `.none` (`tests/run/tags/missing_json_fields.duck`), and `to_json` writes `.none` as `null`. So Duck reads `{}` and `{"note": null}` the same way, and it cannot write a field that is left out.

## Decision

A field may have the tag `.undefined` among its types. It means "not there", and only JSON treats it in a special way:

1. Reading: a missing field is `.undefined` if the field's type has it, `.none` if the type has `.none` but not `.undefined`, and otherwise an error, as today. `null` in the JSON is `.none`, never `.undefined`.
2. Writing: `to_json` leaves out a field whose value is `.undefined`.
3. Everywhere else `.undefined` is an ordinary tag without payload: it can be matched, compared and printed. A JSON value is never read as `.undefined`, not even the text `"undefined"`.
4. In the types that client components get, `.undefined` is `undefined`.

```duck
[auto(ToJson)]
struct NoteChange {
    title: String | .undefined,
    note: String | .none | .undefined,
}

fn apply(change: NoteChange, note: Note) -> Note {
    let changed = note;
    match change.note {
        .undefined => {},
        .none => changed.note = .none,
        text: String => changed.note = text,
    }
    changed
}
```

`parse_json<NoteChange>("{}")` gives `.undefined` for both fields; `{"note": null}` gives `.none` for `note`.

## Consequences

- `PATCH` handlers and forms that send only what changed can be typed exactly.
- The name is the one of JavaScript, and it reads well in a `match`.
- A struct with `.undefined` in a field can still be built in Duck; nothing forces the tag to come from JSON.
- Schemas (ADR 0010) can use the same rule for fields that a form leaves out.
- Only the JSON code in `runtime/duckrt/json.go` changes; the type system already knows tags. `tests/run/tags/undefined_json_fields.duck` shows all cases.

## Alternatives considered

- **A wrapper `Patch<T>`** in the std: works without a rule for a tag name, but every field needs `.value` and a match on two levels.
- **`.absent` or `.missing` as the name**: clearer to people who do not know JavaScript, but foreign to JSON and web code.
- **Nothing new**: a program that needs the difference reads the JSON as a `Map` first. That loses the types exactly where they help most.
