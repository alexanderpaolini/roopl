use clap::Parser;
use std::path::PathBuf;

mod ast;
mod lex;
mod llvm;
mod parse;
mod resolver;
mod semantics;
mod symbol_table;
mod token;
mod types;

#[derive(Parser, Debug)]
#[command(version, about, long_about = None)]
struct Args {
    /// The input file location. Generally Main.roopl.
    input: String,

    /// Print the AST
    #[arg(short, long)]
    ast: bool,

    /// Print the tokens list
    #[arg(short, long)]
    toks: bool,

    /// Write LLVM IR (currently scalar static methods only).
    #[arg(long, value_name = "FILE")]
    emit_llvm: Option<PathBuf>,

    /// Write x86-64 assembly using Clang's LLVM backend.
    #[arg(long, value_name = "FILE")]
    emit_x86: Option<PathBuf>,
}

fn main() {
    if let Err(error) = run(Args::parse()) {
        eprintln!("{error}");
        std::process::exit(1);
    }
}

fn run(args: Args) -> Result<(), String> {
    let input = std::fs::canonicalize(&args.input).map_err(|e| format!("{}: {e}", args.input))?;
    for output in [&args.emit_llvm, &args.emit_x86].into_iter().flatten() {
        if std::fs::canonicalize(output).ok().as_ref() == Some(&input) {
            return Err("output must not overwrite the input source".into());
        }
    }
    if args.emit_llvm.is_some() && args.emit_llvm == args.emit_x86 {
        return Err("LLVM IR and assembly need different output files".into());
    }

    let resolver = resolver::ModuleResolver::new(args.input).map_err(|e| format!("{e:?}"))?;
    let program = resolver.resolve().map_err(|errors| {
        errors
            .iter()
            .map(|e| format!("{e:?}"))
            .collect::<Vec<_>>()
            .join("\n")
    })?;

    if args.ast {
        println!("{program}");
    }

    semantics::check(program.clone()).map_err(|errors| {
        errors
            .iter()
            .map(|e| format!("{e:?}"))
            .collect::<Vec<_>>()
            .join("\n")
    })?;

    if args.emit_llvm.is_some() || args.emit_x86.is_some() {
        let ir = llvm::emit(&program)?;
        if let Some(output) = args.emit_llvm {
            std::fs::write(&output, &ir).map_err(|e| format!("{}: {e}", output.display()))?;
        }
        if let Some(output) = args.emit_x86 {
            llvm::write_x86(&ir, &output)?;
        }
    }
    Ok(())
}
