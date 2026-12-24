use std::fmt;

use crate::source::Span;

/// Has no text. The parser reads it from the source through the span, which keeps tokens `Copy` and the lexer free of allocations.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub struct Token {
    pub kind: TokenKind,
    pub span: Span,
}

/// Defines [`TokenKind`]. Keywords and punctuation are described by their text in backticks.
macro_rules! token_kinds {
    (
        others { $($(#[$doc:meta])* $other:ident $({ $field:ident: $field_type:ty })? = $description:literal,)* }
        keywords { $($keyword:ident = $keyword_text:literal,)* }
        punctuation { $($punctuation:ident = $punctuation_text:literal,)* }
    ) => {
        #[derive(Clone, Copy, PartialEq, Eq, Hash, Debug)]
        pub enum TokenKind {
            $($(#[$doc])* $other $({ $field: $field_type })?,)*
            $($keyword,)*
            $($punctuation,)*
        }

        impl TokenKind {
            pub fn keyword(text: &str) -> Option<TokenKind> {
                match text {
                    $($keyword_text => Some(TokenKind::$keyword),)*
                    _ => None,
                }
            }

            /// The token as shown in diagnostics: "expected `;`, found `}`".
            pub fn describe(self) -> &'static str {
                match self {
                    $(TokenKind::$other { .. } => $description,)*
                    $(TokenKind::$keyword => concat!("`", $keyword_text, "`"),)*
                    $(TokenKind::$punctuation => concat!("`", $punctuation_text, "`"),)*
                }
            }
        }
    };
}

token_kinds! {
    others {
        Identifier = "an identifier",
        Int = "an integer",
        Char { terminated: bool } = "a character literal",
        String { terminated: bool } = "a string",
        /// `f"..."` including its interpolations, which the parser splits.
        FormatString { terminated: bool } = "a format string",
        DocComment = "a doc comment",
        Unknown = "an unknown character",
        EndOfFile = "the end of the file",
    }
    keywords {
        As = "as",
        And = "and",
        Async = "async",
        Break = "break",
        Component = "component",
        Const = "const",
        Continue = "continue",
        Defer = "defer",
        Else = "else",
        Extend = "extend",
        Extern = "extern",
        False = "false",
        Fn = "fn",
        For = "for",
        Go = "go",
        If = "if",
        Impl = "impl",
        In = "in",
        KeyOf = "keyof",
        Let = "let",
        Match = "match",
        Module = "module",
        Private = "private",
        Or = "or",
        Return = "return",
        Schema = "schema",
        Static = "static",
        Struct = "struct",
        Test = "test",
        True = "true",
        Type = "type",
        TypeOf = "typeof",
        Use = "use",
        While = "while",
    }
    punctuation {
        OpenBrace = "{",
        CloseBrace = "}",
        OpenParen = "(",
        CloseParen = ")",
        OpenBracket = "[",
        CloseBracket = "]",
        Less = "<",
        Greater = ">",
        Comma = ",",
        Semicolon = ";",
        Colon = ":",
        ColonColon = "::",
        Dot = ".",
        ThinArrow = "->",
        FatArrow = "=>",
        Ampersand = "&",
        Pipe = "|",
        Caret = "^",
        Tilde = "~",
        Bang = "!",
        Question = "?",
        Equals = "=",
        EqualsEquals = "==",
        BangEquals = "!=",
        LessEquals = "<=",
        GreaterEquals = ">=",
        Plus = "+",
        Minus = "-",
        Star = "*",
        Slash = "/",
        Percent = "%",
        PlusEquals = "+=",
        MinusEquals = "-=",
        StarEquals = "*=",
        SlashEquals = "/=",
        PercentEquals = "%=",
        ShiftLeftEquals = "<<=",
        ShiftRightEquals = ">>=",
    }
}

impl fmt::Display for TokenKind {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        formatter.write_str(self.describe())
    }
}
