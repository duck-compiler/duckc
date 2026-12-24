//! The input of semantic analysis: parsed files, grouped into modules and packages.

use std::borrow::Cow;

use super::ast;
use crate::collections::IndexVec;
use crate::source::{Span, Symbol};

define_index! {
    pub struct SourceModuleId;
}

define_index! {
    pub struct SourcePackageId;
}

/// A module loaded from files: a package root or the target of `module name;`.
/// Inline modules are part of their file's syntax tree.
#[derive(Clone, Debug)]
pub struct SourceModule<'input> {
    pub name: Symbol,
    /// The name in the `module name;` that loads this module. `None` for package roots.
    pub declaration: Option<Span>,
    /// A directory module has one entry per `.duck` file.
    /// Files of the standard library are borrowed, because it is parsed once for all programs.
    pub files: Vec<Cow<'input, ast::Module>>,
    /// The module could not be loaded, which is already reported.
    /// Lookups inside it resolve silently to an error.
    pub is_missing: bool,
}

/// The program, the standard library, or a dependency (ADR 0007).
#[derive(Clone, Debug)]
pub struct SourcePackage {
    pub root: SourceModuleId,
    /// The dependencies with the names the package uses for them.
    pub dependencies: Vec<(Symbol, SourcePackageId)>,
}

#[derive(Debug)]
pub struct SourceTree<'input> {
    pub modules: IndexVec<SourceModuleId, SourceModule<'input>>,
    pub packages: IndexVec<SourcePackageId, SourcePackage>,
    pub program: SourcePackageId,
}

impl<'input> SourceTree<'input> {
    pub fn new(root: SourceModule<'input>) -> Self {
        let mut modules = IndexVec::new();
        let mut packages = IndexVec::new();
        let program = packages.push(SourcePackage {
            root: modules.push(root),
            dependencies: Vec::new(),
        });

        Self {
            modules,
            packages,
            program,
        }
    }

    pub fn add_module(&mut self, module: SourceModule<'input>) -> SourceModuleId {
        self.modules.push(module)
    }

    pub fn add_package(&mut self, root: SourceModule<'input>) -> SourcePackageId {
        let root = self.modules.push(root);
        self.packages.push(SourcePackage {
            root,
            dependencies: Vec::new(),
        })
    }

    /// Makes `dependency` available as `name` in `package`.
    pub fn add_dependency(
        &mut self,
        package: SourcePackageId,
        name: Symbol,
        dependency: SourcePackageId,
    ) {
        self.packages[package].dependencies.push((name, dependency));
    }
}

impl SourceModule<'_> {
    pub fn owned(&self) -> SourceModule<'static> {
        SourceModule {
            name: self.name,
            declaration: self.declaration,
            files: self
                .files
                .iter()
                .map(|file| Cow::Owned(file.as_ref().clone()))
                .collect(),
            is_missing: self.is_missing,
        }
    }

    pub fn borrowed(&self) -> SourceModule<'_> {
        SourceModule {
            name: self.name,
            declaration: self.declaration,
            files: self
                .files
                .iter()
                .map(|file| Cow::Borrowed(file.as_ref()))
                .collect(),
            is_missing: self.is_missing,
        }
    }
}
