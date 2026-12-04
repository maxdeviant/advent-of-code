//! A loaded `.box` file: its defines, parts, and tests.

use std::path::PathBuf;
use std::rc::Rc;

use crate::builtins;
use crate::error::{Error, Result};
use crate::eval::{Interp, Scope};
use crate::reader::{self, Expr, ExprKind, Span};
use crate::value::Value;

/// `[example name input [part n expected]...]`, inside `[tests ...]`.
pub struct Example {
    pub name: Rc<str>,
    input: Expr,
    pub expects: Vec<Expect>,
}

/// `[part n expected]`, inside an `example`.
pub struct Expect {
    pub part: String,
    expected: Expr,
    pub span: Span,
}

pub struct Part {
    pub name: String,
    body: Vec<Expr>,
}

pub struct Program {
    interp: Interp,
    defines: Vec<(Rc<str>, Expr)>,
    pub parts: Vec<Part>,
    pub examples: Vec<Example>,
}

const TOP_LEVEL_HINT: &str = "top-level cars must be [define ...], [part ...], or [tests ...]";

fn name_of(expr: &Expr, what: &str) -> Result<Rc<str>> {
    match &expr.kind {
        ExprKind::Sym(name) => Ok(name.clone()),
        _ => Err(Error::at(expr.span, format!("expected a {what} name"))),
    }
}

/// A part's name: `1`, `2`, or a symbol.
fn part_name(expr: &Expr) -> Result<String> {
    match &expr.kind {
        ExprKind::Int(n) => Ok(n.to_string()),
        ExprKind::Sym(s) => Ok(s.to_string()),
        _ => Err(Error::at(
            expr.span,
            "part names must be a number or a name",
        )),
    }
}

fn form_items(expr: &Expr) -> &[Expr] {
    match &expr.kind {
        ExprKind::Form(items) => items,
        _ => &[],
    }
}

impl Program {
    pub fn load(src: &str, base_dir: PathBuf) -> Result<Self> {
        let mut program = Program {
            interp: Interp { base_dir },
            defines: Vec::new(),
            parts: Vec::new(),
            examples: Vec::new(),
        };
        let forms = reader::read(src)?;
        let mut tests_span: Option<Span> = None;
        for form in &forms {
            let ExprKind::Form(items) = &form.kind else {
                return Err(Error::at(form.span, TOP_LEVEL_HINT));
            };
            if let Some(span) = tests_span {
                return Err(Error::at(
                    form.span,
                    format!(
                        "`tests` (at {}:{}) must be the last car in the file",
                        span.line, span.col
                    ),
                ));
            }
            match form.head() {
                Some("define") => {
                    let [_, name, expr] = items.as_slice() else {
                        return Err(Error::at(form.span, "usage: [define name value]"));
                    };
                    program
                        .defines
                        .push((name_of(name, "define")?, expr.clone()));
                }
                Some("part") => {
                    let part = Self::load_part(form, items)?;
                    if program.parts.iter().any(|p| p.name == part.name) {
                        return Err(Error::at(
                            form.span,
                            format!("part {} is already defined", part.name),
                        ));
                    }
                    program.parts.push(part);
                }
                Some("tests") => {
                    for example in &items[1..] {
                        program.load_example(example)?;
                    }
                    tests_span = Some(form.span);
                }
                Some(name @ ("example" | "manifest" | "expect")) => {
                    return Err(Error::at(
                        form.span,
                        format!(
                            "`{name}` belongs in [tests [example name input [part n expected]...]]"
                        ),
                    ));
                }
                _ => return Err(Error::at(form.span, TOP_LEVEL_HINT)),
            }
        }
        // Checked once every part is known.
        for example in &program.examples {
            for expect in &example.expects {
                if !program.parts.iter().any(|p| p.name == expect.part) {
                    return Err(Error::at(
                        expect.span,
                        format!("there is no part {}", expect.part),
                    ));
                }
            }
        }
        Ok(program)
    }

    fn load_part(form: &Expr, items: &[Expr]) -> Result<Part> {
        let [_, name, body @ ..] = items else {
            return Err(Error::at(form.span, "usage: [part 1 body...]"));
        };
        let name = part_name(name)?;
        if body.is_empty() {
            return Err(Error::at(
                form.span,
                format!("part {name} has nothing to haul"),
            ));
        }
        if let Some(expect) = body.iter().find(|expr| expr.head() == Some("expect")) {
            return Err(Error::at(
                expect.span,
                "expectations belong in [tests [example name input [part n expected]...]]",
            ));
        }
        Ok(Part {
            name,
            body: body.to_vec(),
        })
    }

    fn load_example(&mut self, expr: &Expr) -> Result<()> {
        const USAGE: &str = "usage: [example name input [part n expected]...]";
        if expr.head() != Some("example") {
            return Err(Error::at(
                expr.span,
                format!("`tests` may only contain examples; {USAGE}"),
            ));
        }
        let [_, name, input, expects @ ..] = form_items(expr) else {
            return Err(Error::at(expr.span, USAGE));
        };
        let name = name_of(name, "example")?;
        if self.examples.iter().any(|e| e.name == name) {
            return Err(Error::at(
                expr.span,
                format!("example `{name}` is already defined"),
            ));
        }
        let expects = expects
            .iter()
            .map(|expect| {
                let [head, part, expected] = form_items(expect) else {
                    return Err(Error::at(expect.span, "usage: [part n expected]"));
                };
                if head.as_sym() != Some("part") {
                    return Err(Error::at(expect.span, "usage: [part n expected]"));
                }
                Ok(Expect {
                    part: part_name(part)?,
                    expected: expected.clone(),
                    span: expect.span,
                })
            })
            .collect::<Result<_>>()?;
        self.examples.push(Example {
            name,
            input: input.clone(),
            expects,
        });
        Ok(())
    }

    pub fn part(&self, name: &str) -> Option<&Part> {
        self.parts.iter().find(|p| p.name == name)
    }

    /// The input text of an example. Inline strs are dedented, so they can be
    /// indented to match the surrounding code.
    pub fn example_input(&self, example: &Example) -> Result<Rc<str>> {
        let env = Scope::root();
        builtins::install(&env);
        let Value::Str(text) = self.interp.eval(&example.input, &env)? else {
            return Err(Error::at(
                example.input.span,
                format!("the input of example `{}` must be a str", example.name),
            ));
        };
        match example.input.kind {
            ExprKind::Str(_) => Ok(dedent(&text).into()),
            _ => Ok(text),
        }
    }

    /// An environment where `input` is the given text and every `define` has
    /// been evaluated.
    pub fn env_for(&self, input: Rc<str>) -> Result<Rc<Scope>> {
        let env = Scope::root();
        builtins::install(&env);
        env.set("input", Value::Str(input));
        for (name, expr) in &self.defines {
            let value = self.interp.eval(expr, &env)?;
            env.set(name.clone(), value);
        }
        Ok(env)
    }

    pub fn run_part(&self, part: &Part, env: &Rc<Scope>) -> Result<Value> {
        let mut result = None;
        for expr in &part.body {
            result = Some(self.interp.eval(expr, env)?);
        }
        Ok(result.expect("parts have a non-empty body"))
    }

    /// Runs an expectation's part in `env`: `(expected, actual)`.
    pub fn check(&self, expect: &Expect, env: &Rc<Scope>) -> Result<(Value, Value)> {
        let part = self.part(&expect.part).expect("checked when loading");
        let expected = self.interp.eval(&expect.expected, env)?;
        let actual = self.run_part(part, env)?;
        Ok((expected, actual))
    }
}

fn dedent(text: &str) -> String {
    let text = text.strip_prefix('\n').unwrap_or(text);
    let mut lines: Vec<&str> = text.lines().collect();
    if lines.last().is_some_and(|line| line.trim().is_empty()) {
        lines.pop();
    }
    let indent = lines
        .iter()
        .filter(|line| !line.trim().is_empty())
        .map(|line| line.len() - line.trim_start().len())
        .min()
        .unwrap_or(0);
    let mut out = String::new();
    for line in lines {
        out.push_str(line.get(indent..).unwrap_or(""));
        out.push('\n');
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn dedents_inline_manifests() {
        assert_eq!(dedent("\n    a\n      b\n\n    c\n  "), "a\n  b\n\nc\n");
    }
}
