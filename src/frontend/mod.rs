//! Lexer, parser and formatter. The grammar is described in docs/grammar.md.
//! Nothing here reads files.

pub mod ast;
pub mod lexer;
pub mod parser;
pub mod raw_block;
pub(crate) mod source_tree;
pub mod token;
