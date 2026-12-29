use std::{fs, path::PathBuf};

use clap::{Parser, Subcommand};
use interpreter::Context;

use crate::parser::{Evaluate, Run};

mod error;
mod interpreter;
mod parser;
mod token;

#[derive(Debug, Parser)]
struct Args {
    #[clap(subcommand)]
    cmd: Command,
}

#[derive(Debug, Subcommand)]
enum Command {
    Tokenize(Common),
    Parse(Common),
    Evaluate(Common),
    Run(Common),
}

#[derive(Debug, clap::Args)]
struct Common {
    file_name: PathBuf,
}

fn main() {
    env_logger::init();
    let args = Args::parse();

    let command = &args.cmd;

    match command {
        Command::Tokenize(command) => {
            let filename = &command.file_name;
            let file_contents = fs::read_to_string(filename).unwrap_or_else(|_| {
                eprintln!("Failed to read file {}", filename.display());
                String::new()
            });
            let mut has_errors = false;
            for result in token::tokenize(&file_contents) {
                match result {
                    Ok(token) => println!("{}", token.token),
                    Err(error) => {
                        eprintln!("{error}");
                        has_errors = true;
                    }
                }
            }
            if has_errors {
                std::process::exit(65);
            }
        }
        Command::Parse(command) => {
            let filename = &command.file_name;
            let file_contents = fs::read_to_string(filename).unwrap_or_else(|_| {
                eprintln!("Failed to read file {}", filename.display());
                String::new()
            });
            let res = parser::expr::parse(&file_contents);
            let Ok(expr) = res else {
                eprintln!("Failed to parse file {}", res.unwrap_err());
                std::process::exit(65);
            };
            println!("{}", expr);
        }
        Command::Evaluate(command) => {
            let filename = &command.file_name;
            let file_contents = fs::read_to_string(filename).unwrap_or_else(|_| {
                eprintln!("Failed to read file {}", filename.display());
                String::new()
            });
            let res = parser::expr::parse(&file_contents);
            let Ok(expr) = res else {
                eprintln!("Failed to parse file {}", res.unwrap_err());
                std::process::exit(65);
            };
            let env = Context::new();
            let res = expr.evaluate(&env);
            let Ok(result) = res else {
                eprintln!("Failed to evaluate file {}", res.unwrap_err());
                std::process::exit(70);
            };
            println!("{}", result);
        }
        Command::Run(command) => {
            let filename = &command.file_name;
            let file_contents = fs::read_to_string(filename).unwrap_or_else(|_| {
                eprintln!("Failed to read file {}", filename.display());
                String::new()
            });
            let res = parser::ast::parse(&file_contents);
            let ast = match res {
                Ok(ast) => ast,
                _ => {
                    eprintln!("Failed to parse file {}", res.unwrap_err());
                    std::process::exit(65);
                }
            };
            let res = ast.run();
            if let Err(err) = res {
                eprintln!("Failed to run file {err}");
                std::process::exit(70);
            };
        }
    }
}
