# 0016: Failures in the standard library

- Status: accepted (2026-12-20)
- Date: 2026-12-20

## Context

The std reported failures in five ways: `T | .err`, `Result<T, ()>`, `.err | .none` with `.none` for success, special tags such as `.http_error`, and a hidden `last_error` field in `FilePath`. Most of them dropped the reason, so a program could only say that something went wrong.

## Decision

1. A function of the std that can fail returns `Result<T, String>`. The text is the reason, written for people.
2. A function that looks for something returns `T | .none` or `Opt<T>`. Not finding it is no failure.
3. A mistake of the programmer, such as a month number of 13, is a panic with a message.
4. Builders (`Cmd`, `Fetch`) return a changed copy, so that calls can be chained. References are read-only (ADR 0002), so `&Self` would not allow it.

## Consequences

- `?` works with everything in the std, and E0226 warns about every ignored failure.
- A program cannot tell the kinds of failures apart, such as a missing file from a forbidden one. If that is needed, the error becomes a union of tags for that function.
- Some reasons are still the texts of Go.
