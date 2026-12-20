use std::fmt;

use crate::frontend::token::TokenKind;

/// What the parser expected, for its messages.
#[derive(Clone, Copy, PartialEq, Eq, Debug)]
pub(super) enum Expected {
    Token(TokenKind),
    Expression,
    Type,
    TagName,
    FieldName,
    Item,
    Method,
    Text,
    /// A contextual keyword such as `tsx`.
    Word(&'static str),
    CommaOrCloseBrace,
}

impl fmt::Display for Expected {
    fn fmt(&self, formatter: &mut fmt::Formatter<'_>) -> fmt::Result {
        let text = match self {
            Expected::Token(kind) => kind.describe(),
            Expected::Expression => "an expression",
            Expected::Type => "a type",
            Expected::TagName => "a tag name",
            Expected::FieldName => "a field name",
            Expected::Item => "an item (`fn`, `struct`, `type`, `use`, ...)",
            Expected::Method => "a method (`fn`)",
            Expected::Text => "a string",
            Expected::Word(word) => return write!(formatter, "`{word}`"),
            Expected::CommaOrCloseBrace => "`,` or `}`",
        };

        formatter.write_str(text)
    }
}
