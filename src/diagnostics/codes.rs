//! All diagnostic codes. Each has a page in `docs/errors/E<number>.md`, which a test below checks.
//!
//! Ranges: E01xx syntax, E02xx types, E03xx mutability, E04xx names and modules, E99xx compiler limitations.

use std::fmt;

#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct DiagnosticCode {
    number: u16,
    title: &'static str,
    pub(super) is_lint: bool,
}

impl DiagnosticCode {
    /// Looks up a code by its rendered form, e.g. `"E0201"`.
    pub fn find(rendered: &str) -> Option<DiagnosticCode> {
        let number: u16 = rendered.strip_prefix('E')?.parse().ok()?;
        ALL.iter().copied().find(|code| code.number == number)
    }
}

impl fmt::Display for DiagnosticCode {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(formatter, "E{:04}", self.number)
    }
}

/// Defines a constant for each code and `ALL` with every one of them.
/// `lint` marks codes for style warnings, see [`super::Diagnostic::is_lint`].
macro_rules! diagnostic_codes {
    ($($name:ident = $number:literal, $title:literal $(, $lint:ident)?;)*) => {
        $(
            pub const $name: DiagnosticCode = DiagnosticCode {
                number: $number,
                title: $title,
                is_lint: diagnostic_codes!(@is_lint $($lint)?),
            };
        )*

        pub const ALL: &[DiagnosticCode] = &[$($name),*];
    };
    (@is_lint lint) => { true };
    (@is_lint) => { false };
}

diagnostic_codes! {
    UNEXPECTED_TOKEN = 101, "unexpected token";
    UNTERMINATED = 102, "unterminated literal or block";
    INVALID_LITERAL = 103, "invalid literal";
    MISMATCHED_CLOSING_TAG = 105, "closing tag does not match";
    NESTED_TOO_DEEPLY = 106, "code nested too deeply";

    MISMATCHED_TYPES = 201, "mismatched types";
    EMPTY_ARRAY_NEEDS_TYPE = 202, "cannot infer the element type of an empty array";
    OPERATOR_NOT_APPLICABLE = 203, "operator cannot be applied to these types";
    UNKNOWN_FIELD = 204, "unknown field";
    FIELD_ACCESS_ON_NON_OBJECT = 205, "field access on a type without fields";
    INVALID_TYPE_INDEX = 206, "invalid type index";
    NON_EXHAUSTIVE_MATCH = 207, "non-exhaustive match";
    INVALID_MAIN_SIGNATURE = 208, "invalid signature for `main`";
    ARGUMENT_COUNT = 209, "wrong number of arguments";
    MISSING_FIELD = 210, "missing struct field";
    NOT_SERIALIZABLE = 211, "type is not serializable";
    GENERIC_INSTANCE = 212, "generic function does not work with these types";
    UNKNOWN_METHOD = 213, "unknown method";
    TAG_SHAPE_CONFLICT = 214, "tag with and without payload in one union";
    INVALID_TRY = 215, "`?` needs one `.ok(_)` or `.some(_)` variant";
    INVALID_EXTERN_TYPE = 216, "type not allowed in an `extern go` function";
    INVALID_INTERPOLATION = 217, "value cannot be inserted into markup";
    INVALID_EXTEND_TARGET = 218, "`extend` block does not bind its type parameters";
    IMPOSSIBLE_PATTERN = 219, "pattern that never matches";
    ENDLESS_TYPE = 220, "type without an end";
    UNKNOWN_TYPE_ARGUMENT = 221, "type argument that cannot be inferred";
    INVALID_SCHEMA = 222, "invalid schema";
    INVALID_ACTION = 223, "invalid action";
    INVALID_SCRIPT = 224, "invalid component script";
    COMPONENT_TYPES = 225, "type error in a component script";
    IGNORED_ERROR = 226, "ignored error";
    OUTSIDE_OF_LOOP = 227, "`break` or `continue` outside of a loop";
    NOT_ITERABLE = 228, "a loop over a value without elements";
    NOT_INDEXABLE = 229, "a value without elements cannot be indexed";
    GLOBAL_NEEDS_TYPE = 230, "the type of a global is not clear";
    AMBIGUOUS_JSON = 231, "ambiguous union in JSON", lint;
    MISSPELLED_CLASS = 232, "a class that looks like a misspelled utility class", lint;
    CANNOT_TAKE_APART = 233, "a value that cannot be taken apart this way";
    INVALID_ROUTE = 234, "route that cannot work";
    TYPE_ARGUMENT_COUNT = 235, "wrong number of type arguments";
    IMPOSSIBLE_CALCULATION = 236, "calculation that always fails";
    OUTSIDE_OF_FUNCTION = 237, "`return` or `?` outside of a function";
    NOT_CALLABLE = 238, "something that is not a function is called";
    UNSET_VARIABLE = 239, "a variable that may not have a value yet";

    ASSIGNMENT_TO_IMMUTABLE = 301, "assignment to an immutable binding";
    MUTABLE_ACCESS_REQUIRED = 302, "mutable access required";
    ASSIGNMENT_THROUGH_REFERENCE = 303, "assignment through a reference";
    CHANGING_METHOD_AS_VALUE = 304, "method that changes `self` used as a value";

    UNKNOWN_NAME = 401, "cannot find name";
    DUPLICATE_DEFINITION = 402, "name defined multiple times";
    MODULE_NOT_FOUND = 403, "cannot load module";
    WRONG_KIND_OF_NAME = 404, "wrong kind of name";
    GENERATED_NAME_IN_GO = 405, "inline Go uses a generated name";
    AMBIGUOUS_NAME = 406, "ambiguous name";
    UNREACHABLE_LOCAL_IN_GO = 407, "inline Go cannot reach a variable";
    NAME_IN_ALTERNATIVES = 408, "name in a pattern with alternatives";
    UNUSED_VARIABLE = 409, "unused variable", lint;
    UNUSED_IMPORT = 410, "unused import", lint;
    GLOBAL_VARIABLE = 411, "global variable", lint;
    PRIVATE_ITEM = 412, "private item";
    UNUSED_FILE = 413, "file without a module";
    LOST_CHANGE = 414, "change that nothing reads", lint;
    UNREACHABLE_CODE = 415, "code that never runs", lint;
    UNUSED_ITEM = 416, "unused private item", lint;
    LITERAL_ATTRIBUTE = 417, "attribute that the browser reads differently", lint;
    LITERAL_BRACES = 418, "braces in a text that is no format string", lint;
    STRAY_DOC_COMMENT = 419, "doc comment that documents nothing", lint;

    NOT_YET_SUPPORTED = 9999, "not yet supported";
}

#[cfg(test)]
mod tests {
    use super::*;

    use crate::collections::FxHashSet;
    use std::path::Path;

    #[test]
    fn numbers_are_unique() {
        let mut seen = FxHashSet::default();
        for code in ALL {
            assert!(seen.insert(code.number), "{code} is registered twice");
        }
    }

    #[test]
    fn rendered_codes_can_be_found_again() {
        assert_eq!(MISMATCHED_TYPES.to_string(), "E0201");
        assert_eq!(DiagnosticCode::find("E0201"), Some(MISMATCHED_TYPES));
        assert_eq!(DiagnosticCode::find("E0000"), None);
        assert_eq!(DiagnosticCode::find("0201"), None);
    }

    #[test]
    fn every_code_is_documented() {
        let errors_dir = Path::new(env!("CARGO_MANIFEST_DIR")).join("docs/errors");
        let undocumented: Vec<String> = ALL
            .iter()
            .map(|code| code.to_string())
            .filter(|rendered| !errors_dir.join(format!("{rendered}.md")).is_file())
            .collect();
        assert!(
            undocumented.is_empty(),
            "missing docs/errors pages: {undocumented:?}"
        );
    }
}
