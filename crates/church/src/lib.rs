//! CHURCH — Cabal Hates Us Running Custom Haskell.
//!
//! A standalone, zero-GHC drop-in `cabal-install` replacement driving `hsc` natively.

pub mod build;
pub mod cli;
pub mod commands;
pub mod config;
pub mod hackage;
pub mod help;
pub mod pkgdb;
pub mod solver;
pub mod store;
pub mod syntax;
