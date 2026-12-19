//! The Duck compiler, the build tool `dargo` and the language server.
//!
//! Every directory is one feature. From the bottom up:
//! [`collections`], [`source`], [`diagnostics`], [`frontend`], [`backend`], [`project`], [`dependencies`], [`compiler`], [`lsp`], [`cli`].
//! A module only uses those before it in this list, which `tests/integration/architecture.rs` checks. See `docs/architecture.md`.

/// Panics on a violated compiler invariant.
/// Mistakes in user code are reported as [`Diagnostic`](diagnostics::Diagnostic)s instead.
macro_rules! bug {
    ($($message:tt)*) => {
        panic!("internal compiler error: {}", format_args!($($message)*))
    };
}

#[macro_use]
pub mod collections;
pub mod diagnostics;
pub mod frontend;
pub mod source;
