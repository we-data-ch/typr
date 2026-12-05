//! TypR CLI main entry point
//!
//! This is the main executable for the TypR command-line interface.

mod cache;
mod cases;
mod cli;
mod contracts;
mod decisions;
mod download;
mod engine;
mod format_r;
mod fuzz;
mod gen_types;
mod graph;
mod io;
mod ledger;
mod md_renderer;
mod metaprogramming;
mod progress;
mod project;
mod r_deps;
mod r_manifest;
mod r_name_cache;
mod r_name_lint;
mod rd_renderer;
mod registry_revalidate;
mod registry_submit;
mod registry_validate;
mod repl;
mod standard_library;
mod syntax;
mod toolchain;
mod tutor;
mod type_contracts;
mod type_definition;
mod type_registry;
mod upgrade;
mod vignette_renderer;

fn main() {
    cli::start()
}
