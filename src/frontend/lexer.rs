//! Turns source text into tokens on demand. Cloning a lexer is cheap, which is how the parser looks ahead and backtracks.
//!
//! The bodies of `go { ... }` and `tsx { ... }` (see `raw_block`) and markup are not tokenized here.
//! The parser scans markup itself, because only it knows where markup can start.

use super::token::{Token, TokenKind};
use crate::source::{FileId, Span};

#[derive(Clone, Debug)]
pub struct Lexer<'src> {
    pub source: &'src str,
    pub file: FileId,
    pub position: usize,
    pub end: usize,
}

impl<'src> Lexer<'src> {
    pub fn new(source: &'src str, file: FileId) -> Self {
        Self::with_range(source, file, 0, source.len())
    }

    /// A lexer for `source[start..end]`. Spans stay relative to the whole file.
    pub fn with_range(source: &'src str, file: FileId, start: usize, end: usize) -> Self {
        Self {
            source,
            file,
            position: start,
            end,
        }
    }

    pub fn set_position(&mut self, position: usize) {
        self.position = position.min(self.end);
    }

    pub fn span(&self, start: usize, end: usize) -> Span {
        Span::new(self.file, offset(start), offset(end))
    }

    pub fn next_token(&mut self) -> Token {
        self.skip_whitespace_and_comments();
        let start = self.position;
        let kind = self.lex_token_kind();
        Token {
            kind,
            span: self.span(start, self.position),
        }
    }

    /// The offset after the matching `}` before `limit`. Lexes the tokens in between, so strings can contain braces.
    pub fn find_closing_brace(&self, open_brace: usize, limit: usize) -> Option<usize> {
        let mut probe = Self::with_range(self.source, self.file, open_brace, limit);
        probe.skip_interpolation().then_some(probe.position)
    }

    fn find_line_end(&self, from: usize) -> usize {
        self.source[from..self.end]
            .find('\n')
            .map_or(self.end, |found| from + found)
    }

    fn peek_char(&self) -> Option<char> {
        self.source[self.position..self.end].chars().next()
    }

    fn peek_byte_at(&self, distance: usize) -> Option<u8> {
        let index = self.position + distance;
        (index < self.end).then(|| self.source.as_bytes()[index])
    }

    fn skip_whitespace_and_comments(&mut self) {
        loop {
            match self.peek_char() {
                Some(character) if character.is_whitespace() => {
                    self.position += character.len_utf8();
                }
                Some('/') if self.peek_byte_at(1) == Some(b'/') && !self.at_doc_comment() => {
                    self.position = self.find_line_end(self.position);
                }
                _ => return,
            }
        }
    }

    /// `////` is a separator line, not a doc comment.
    fn at_doc_comment(&self) -> bool {
        self.source[self.position..self.end].starts_with("///")
            && self.peek_byte_at(3) != Some(b'/')
    }

    fn lex_token_kind(&mut self) -> TokenKind {
        let Some(character) = self.peek_char() else {
            return TokenKind::EndOfFile;
        };

        if character == '/' && self.at_doc_comment() {
            self.position = self.find_line_end(self.position);
            return TokenKind::DocComment;
        }

        if character == 'f' && self.peek_byte_at(1) == Some(b'"') {
            self.position += 2;
            return self.lex_format_string_rest();
        }

        if character.is_ascii_alphabetic() || character == '_' {
            return self.lex_identifier_or_keyword();
        }

        // Includes letters (`0xff`, `1_000`), so that `12ab` is one invalid number.
        if character.is_ascii_digit() {
            self.skip_bytes_while(|byte| byte.is_ascii_alphanumeric() || byte == b'_');
            return TokenKind::Int;
        }

        match character {
            '"' => {
                self.position += 1;

                TokenKind::String {
                    terminated: self.skip_quoted_rest(b'"', true),
                }
            }
            '\'' => {
                self.position += 1;

                TokenKind::Char {
                    terminated: self.skip_quoted_rest(b'\'', false),
                }
            }
            _ => self.lex_punctuation(character),
        }
    }

    fn skip_bytes_while(&mut self, belongs: impl Fn(u8) -> bool) {
        while self.peek_byte_at(0).is_some_and(&belongs) {
            self.position += 1;
        }
    }

    fn lex_identifier_or_keyword(&mut self) -> TokenKind {
        let start = self.position;
        self.skip_bytes_while(|byte| byte.is_ascii_alphanumeric() || byte == b'_');
        TokenKind::keyword(&self.source[start..self.position]).unwrap_or(TokenKind::Identifier)
    }

    /// Skips the rest of a literal after its opening quote. Returns whether it was closed.
    /// Character literals end at a line break, so a stray `'` does not swallow the rest of the file.
    fn skip_quoted_rest(&mut self, quote: u8, allow_newlines: bool) -> bool {
        while let Some(byte) = self.peek_byte_at(0) {
            match byte {
                b'\\' => self.skip_escape(),
                b'\n' if !allow_newlines => return false,
                _ if byte == quote => {
                    self.position += 1;
                    return true;
                }
                _ => self.position += 1,
            }
        }

        false
    }

    fn skip_escape(&mut self) {
        self.position += escape_len(&self.source[self.position..self.end]);
    }

    fn lex_format_string_rest(&mut self) -> TokenKind {
        let line_end = self.find_line_end(self.position);
        let kind = self.lex_format_string_body();
        if kind == (TokenKind::FormatString { terminated: false }) {
            // Usually a `}` or `"` is missing on this line. Stopping here avoids an error on every following line.
            self.position = line_end;
        }

        kind
    }

    fn lex_format_string_body(&mut self) -> TokenKind {
        while let Some(byte) = self.peek_byte_at(0) {
            match byte {
                b'\\' => self.skip_escape(),
                b'"' => {
                    self.position += 1;
                    return TokenKind::FormatString { terminated: true };
                }
                b'{' => {
                    if !self.skip_interpolation() {
                        return TokenKind::FormatString { terminated: false };
                    }
                }
                _ => self.position += 1,
            }
        }

        TokenKind::FormatString { terminated: false }
    }

    /// Skips `{ ... }` token by token, so nested strings can contain braces and quotes.
    fn skip_interpolation(&mut self) -> bool {
        self.position += 1;
        let mut depth = 1usize;
        loop {
            let token = self.next_token();
            match token.kind {
                TokenKind::OpenBrace => depth += 1,
                TokenKind::CloseBrace => {
                    depth -= 1;
                    if depth == 0 {
                        return true;
                    }
                }
                TokenKind::EndOfFile => return false,
                _ => {}
            }
        }
    }

    fn lex_punctuation(&mut self, character: char) -> TokenKind {
        let next = self.peek_byte_at(1);
        let after_next = self.peek_byte_at(2);
        let (kind, length) = match (character, next, after_next) {
            ('<', Some(b'<'), Some(b'=')) => (TokenKind::ShiftLeftEquals, 3),
            ('>', Some(b'>'), Some(b'=')) => (TokenKind::ShiftRightEquals, 3),
            (':', Some(b':'), _) => (TokenKind::ColonColon, 2),
            ('-', Some(b'>'), _) => (TokenKind::ThinArrow, 2),
            ('=', Some(b'>'), _) => (TokenKind::FatArrow, 2),
            ('=', Some(b'='), _) => (TokenKind::EqualsEquals, 2),
            ('!', Some(b'='), _) => (TokenKind::BangEquals, 2),
            ('<', Some(b'='), _) => (TokenKind::LessEquals, 2),
            ('>', Some(b'='), _) => (TokenKind::GreaterEquals, 2),
            ('+', Some(b'='), _) => (TokenKind::PlusEquals, 2),
            ('-', Some(b'='), _) => (TokenKind::MinusEquals, 2),
            ('*', Some(b'='), _) => (TokenKind::StarEquals, 2),
            ('/', Some(b'='), _) => (TokenKind::SlashEquals, 2),
            ('%', Some(b'='), _) => (TokenKind::PercentEquals, 2),
            ('{', ..) => (TokenKind::OpenBrace, 1),
            ('}', ..) => (TokenKind::CloseBrace, 1),
            ('(', ..) => (TokenKind::OpenParen, 1),
            (')', ..) => (TokenKind::CloseParen, 1),
            ('[', ..) => (TokenKind::OpenBracket, 1),
            (']', ..) => (TokenKind::CloseBracket, 1),
            ('<', ..) => (TokenKind::Less, 1),
            ('>', ..) => (TokenKind::Greater, 1),
            (',', ..) => (TokenKind::Comma, 1),
            (';', ..) => (TokenKind::Semicolon, 1),
            (':', ..) => (TokenKind::Colon, 1),
            ('.', ..) => (TokenKind::Dot, 1),
            ('&', ..) => (TokenKind::Ampersand, 1),
            ('|', ..) => (TokenKind::Pipe, 1),
            ('^', ..) => (TokenKind::Caret, 1),
            ('~', ..) => (TokenKind::Tilde, 1),
            ('!', ..) => (TokenKind::Bang, 1),
            ('?', ..) => (TokenKind::Question, 1),
            ('=', ..) => (TokenKind::Equals, 1),
            ('+', ..) => (TokenKind::Plus, 1),
            ('-', ..) => (TokenKind::Minus, 1),
            ('*', ..) => (TokenKind::Star, 1),
            ('/', ..) => (TokenKind::Slash, 1),
            ('%', ..) => (TokenKind::Percent, 1),
            _ => (TokenKind::Unknown, character.len_utf8()),
        };

        self.position += length;
        kind
    }
}

/// The source map rejects files over `u32::MAX` bytes.
fn offset(position: usize) -> u32 {
    u32::try_from(position)
        .unwrap_or_else(|_| bug!("offset {position} exceeds the source size limit"))
}

/// The length of the escape sequence at the start of `rest`, such as `\n` or `\u{1f986}`.
/// The braces do not start an interpolation.
pub fn escape_len(rest: &str) -> usize {
    let Some(number) = rest.strip_prefix("\\u{") else {
        return rest.chars().take(2).map(char::len_utf8).sum();
    };

    let digits = number.bytes().take_while(u8::is_ascii_hexdigit).count();
    let has_end = number[digits..].starts_with('}');
    "\\u{".len() + digits + usize::from(has_end)
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::collections::TypedIndex;

    fn kinds(source: &str) -> Vec<TokenKind> {
        let mut lexer = Lexer::new(source, FileId::from_index(0));
        let mut kinds = Vec::new();
        loop {
            let token = lexer.next_token();
            if token.kind == TokenKind::EndOfFile {
                return kinds;
            }

            kinds.push(token.kind);
        }
    }

    fn texts(source: &str) -> Vec<&str> {
        let mut lexer = Lexer::new(source, FileId::from_index(0));
        let mut texts = Vec::new();
        loop {
            let token = lexer.next_token();
            if token.kind == TokenKind::EndOfFile {
                return texts;
            }

            texts.push(&source[token.span.byte_range()]);
        }
    }

    #[test]
    fn keywords_identifiers_and_mut_is_an_identifier() {
        assert_eq!(
            kinds("fn mut let_x struct"),
            [
                TokenKind::Fn,
                TokenKind::Identifier,
                TokenKind::Identifier,
                TokenKind::Struct
            ]
        );
    }

    #[test]
    fn compound_punctuation_uses_longest_match() {
        assert_eq!(
            texts("a<<=b>>=c::d->e=>f==g!=h<=i>=j"),
            [
                "a", "<<=", "b", ">>=", "c", "::", "d", "->", "e", "=>", "f", "==", "g", "!=", "h",
                "<=", "i", ">=", "j"
            ]
        );
    }

    #[test]
    fn double_ampersand_and_shifts_are_single_character_tokens() {
        assert_eq!(
            texts("&&S a<<b Opt<Opt<Int>>"),
            [
                "&", "&", "S", "a", "<", "<", "b", "Opt", "<", "Opt", "<", "Int", ">", ">"
            ]
        );
    }

    #[test]
    fn comments_are_skipped_and_doc_comments_kept() {
        assert_eq!(
            texts("// note\n/// docs\n//// line\nfn"),
            ["/// docs", "fn"]
        );
    }

    #[test]
    fn floats_are_lexed_as_int_dot_int() {
        assert_eq!(texts("1.5 t.0.1"), ["1", ".", "5", "t", ".", "0", ".", "1"]);
    }

    #[test]
    fn strings_and_chars_with_escapes() {
        assert_eq!(texts(r#""a\"b" '\'' 'x'"#), [r#""a\"b""#, r"'\''", "'x'"]);
        assert_eq!(kinds("\"open"), [TokenKind::String { terminated: false }]);
    }

    #[test]
    fn format_string_contains_its_interpolations() {
        assert_eq!(
            texts(r#"f"a {b("}")} {f"{c}"}" x"#),
            [r#"f"a {b("}")} {f"{c}"}""#, "x"]
        );

        assert_eq!(
            kinds("f\"{x"),
            [TokenKind::FormatString { terminated: false }]
        );

        assert_eq!(texts("f\"{x\");\n}"), ["f\"{x\");", "}"]);
    }

    #[test]
    fn unknown_characters_are_tokens() {
        assert_eq!(kinds("ä#"), [TokenKind::Unknown, TokenKind::Unknown]);
    }
}
