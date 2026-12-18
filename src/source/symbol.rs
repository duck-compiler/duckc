//! Interned names.

use crate::collections::FxHashMap;

/// An interned name. The text is in [`Symbols`].
#[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
pub struct Symbol(u32);

/// Names with fixed numbers, so code can compare with them without the table.
macro_rules! known_symbols {
    ($($(#[$doc:meta])* $constant:ident = $text:literal,)*) => {
        impl Symbol {
            known_symbols!(@constants 0; $($(#[$doc])* $constant)*);
        }
        const KNOWN_SYMBOLS: &[&str] = &[$($text),*];
    };
    (@constants $index:expr; $(#[$doc:meta])* $first:ident $($(#[$rest_doc:meta])* $rest:ident)*) => {
        $(#[$doc])*
        pub const $first: Symbol = Symbol($index);
        known_symbols!(@constants $index + 1; $($(#[$rest_doc])* $rest)*);
    };
    (@constants $index:expr;) => {};
}

known_symbols! {
    EMPTY = "",
    MAIN = "main",
    STD = "std",
    HTML = "Html",
    NONE_TAG = "none",
    SELF = "self",
    SELF_TYPE = "Self",
    UNDERSCORE = "_",
    WHOLE = "_whole",
    INT = "Int",
    UINT = "UInt",
    BYTE = "Byte",
    FLOAT = "Float",
    BOOL = "Bool",
    STRING = "String",
    CHAR = "Char",
    FORM = "Form",
    PARSE_JSON = "parse_json",
    OK_TAG = "ok",
    ERR_TAG = "err",
    SOME_TAG = "some",
    UNDEFINED_TAG = "undefined",
    /// The prop with the markup between the start and end tag.
    CHILDREN = "children",
    ITER = "iter",
    RANGE = "range",
    FROM = "from",
    TO_STRING = "to_string",
    EMPTY_FORM = "empty_form",
    FILLED_FORM = "filled_form",
    PARSE_FORM = "parse_form",
    /// Returned by an action to redirect the browser.
    REDIRECT_TAG = "redirect",
    /// The attribute `[auto(...)]`.
    AUTO = "auto",
    HANDLE = "handle",
    PARAM = "param",
}

/// The interned names of a session.
/// Each session starts with a copy of the standard library's table, so a long-running language server does not accumulate the names of
/// every edit.
#[derive(Clone, Debug)]
pub struct Symbols {
    texts: Vec<Box<str>>,
    numbers: FxHashMap<Box<str>, Symbol>,
}

impl Default for Symbols {
    fn default() -> Self {
        let mut symbols = Self {
            texts: Vec::new(),
            numbers: FxHashMap::default(),
        };

        for text in KNOWN_SYMBOLS {
            symbols.intern(text);
        }

        symbols
    }
}

impl Symbol {
    /// The text of one of the constants above, without the table.
    pub(crate) fn known_text(self) -> &'static str {
        match KNOWN_SYMBOLS.get(self.0 as usize) {
            Some(text) => text,
            None => bug!("{self:?} is not a known name"),
        }
    }
}

impl Symbols {
    pub fn new() -> Self {
        Self::default()
    }

    pub fn intern(&mut self, text: &str) -> Symbol {
        if let Some(symbol) = self.numbers.get(text) {
            return *symbol;
        }

        let Ok(number) = u32::try_from(self.texts.len()) else {
            bug!("more than u32::MAX names");
        };

        let symbol = Symbol(number);
        self.texts.push(text.into());
        self.numbers.insert(text.into(), symbol);
        symbol
    }

    /// Like [`Self::intern`], but does not add the name.
    pub fn find(&self, text: &str) -> Option<Symbol> {
        self.numbers.get(text).copied()
    }

    pub fn text(&self, symbol: Symbol) -> &str {
        match self.texts.get(symbol.0 as usize) {
            Some(text) => text,
            None => bug!("{symbol:?} belongs to another table"),
        }
    }
}
