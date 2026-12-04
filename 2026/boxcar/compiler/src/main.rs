use std::path::Path;
use std::process::ExitCode;
use std::time::Instant;

use boxcar::{Error, Program};

const USAGE: &str = "\
usage:
  boxcar run <file.box> [--input <file>]   run every part (default input: input.txt next to the program)
  boxcar test <file.box>                   check every example in [tests ...]";

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let result = match args.as_slice() {
        ["run", file] => run(Path::new(file), None),
        ["run", file, "--input", input] => run(Path::new(file), Some(Path::new(input))),
        ["test", file] => test(Path::new(file)),
        _ => Err(USAGE.to_string()),
    };
    result.unwrap_or_else(|message| {
        eprintln!("{message}");
        ExitCode::FAILURE
    })
}

fn located(path: &Path, error: &Error) -> String {
    match error.span {
        Some(span) => format!(
            "{}:{}:{}: {}",
            path.display(),
            span.line,
            span.col,
            error.message
        ),
        None => format!("{}: {}", path.display(), error.message),
    }
}

fn load(path: &Path) -> Result<Program, String> {
    let src = std::fs::read_to_string(path).map_err(|e| format!("{}: {e}", path.display()))?;
    let base_dir = path.parent().unwrap_or(Path::new(".")).to_path_buf();
    Program::load(&src, base_dir).map_err(|e| located(path, &e))
}

fn run(path: &Path, input: Option<&Path>) -> Result<ExitCode, String> {
    let program = load(path)?;
    let default_input;
    let input = match input {
        Some(input) => input,
        None => {
            default_input = path.parent().unwrap_or(Path::new(".")).join("input.txt");
            &default_input
        }
    };
    let text = std::fs::read_to_string(input).map_err(|e| format!("{}: {e}", input.display()))?;
    let env = program
        .env_for(text.into())
        .map_err(|e| located(path, &e))?;
    for part in &program.parts {
        let start = Instant::now();
        let value = program
            .run_part(part, &env)
            .map_err(|e| located(path, &e))?;
        println!("part {}: {value}  ({:.2?})", part.name, start.elapsed());
    }
    Ok(ExitCode::SUCCESS)
}

fn test(path: &Path) -> Result<ExitCode, String> {
    let program = load(path)?;
    let (mut passed, mut failed) = (0, 0);
    for example in &program.examples {
        // Inputs are loaded lazily, so examples run before `input.txt` exists.
        let env = program
            .example_input(example)
            .and_then(|input| program.env_for(input));
        for expect in &example.expects {
            let label = format!("{} · part {}", example.name, expect.part);
            let outcome = env
                .as_ref()
                .map_err(Clone::clone)
                .and_then(|env| program.check(expect, env));
            match outcome {
                Ok((expected, actual)) if expected == actual => {
                    passed += 1;
                    println!("ok    {label}: {actual}");
                }
                Ok((expected, actual)) => {
                    failed += 1;
                    println!(
                        "FAIL  {label}: expected {}, got {}",
                        expected.repr(),
                        actual.repr()
                    );
                }
                Err(e) => {
                    failed += 1;
                    println!("ERROR {label}: {}", located(path, &e.or_at(expect.span)));
                }
            }
        }
    }
    if passed + failed == 0 {
        println!("no examples found in [tests ...]");
    } else {
        println!("\n{passed} passed, {failed} failed");
    }
    Ok(if failed == 0 {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    })
}
