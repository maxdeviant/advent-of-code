//! Runs every `[expect ...]` in every `days/*/solution.box`.

use std::path::Path;

use boxcar::Program;

#[test]
fn every_day_meets_its_expectations() {
    let days = Path::new(env!("CARGO_MANIFEST_DIR")).join("../days");
    let mut checked = 0;
    for entry in std::fs::read_dir(&days).unwrap() {
        let dir = entry.unwrap().path();
        let path = dir.join("solution.box");
        if !path.exists() {
            continue;
        }
        let src = std::fs::read_to_string(&path).unwrap();
        let program =
            Program::load(&src, dir.clone()).unwrap_or_else(|e| panic!("{}: {e}", path.display()));
        for part in &program.parts {
            for expect in &part.expects {
                let env = program
                    .env_for(&expect.manifest)
                    .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
                let (expected, actual) = program
                    .check(part, expect, &env)
                    .unwrap_or_else(|e| panic!("{}: {e}", path.display()));
                assert_eq!(
                    actual,
                    expected,
                    "{} part {} against `{}`",
                    path.display(),
                    part.name,
                    expect.manifest
                );
                checked += 1;
            }
        }
    }
    assert!(
        checked > 0,
        "no expectations found under {}",
        days.display()
    );
}
