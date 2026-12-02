use std::collections::HashMap;
use std::path::Path;
use std::process::ExitCode;
use std::time::Instant;

use boxcar::{Error, Program};

const USAGE: &str = "\
usage:
  boxcar run <file.box> [--manifest <name>]   run every part (default manifest: puzzle)
  boxcar test <file.box>                      check every [expect ...]";

fn main() -> ExitCode {
    let args: Vec<String> = std::env::args().skip(1).collect();
    let args: Vec<&str> = args.iter().map(String::as_str).collect();
    let result = match args.as_slice() {
        ["run", file] => run(Path::new(file), "puzzle"),
        ["run", file, "--manifest", manifest] => run(Path::new(file), manifest),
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

fn run(path: &Path, manifest: &str) -> Result<ExitCode, String> {
    let program = load(path)?;
    let env = program.env_for(manifest).map_err(|e| located(path, &e))?;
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
    let mut envs = HashMap::new();
    let (mut passed, mut failed) = (0, 0);
    for part in &program.parts {
        for expect in &part.expects {
            let label = format!("part {} · {}", part.name, expect.manifest);
            let outcome = envs
                .entry(expect.manifest.clone())
                .or_insert_with(|| program.env_for(&expect.manifest))
                .as_ref()
                .map_err(Clone::clone)
                .and_then(|env| program.check(part, expect, env));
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
        println!("no [expect ...] cars found");
    } else {
        println!("\n{passed} passed, {failed} failed");
    }
    Ok(if failed == 0 {
        ExitCode::SUCCESS
    } else {
        ExitCode::FAILURE
    })
}
