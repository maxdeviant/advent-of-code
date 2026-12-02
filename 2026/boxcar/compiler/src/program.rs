//! A loaded `.box` file: its manifests, defines, and parts.

use std::path::PathBuf;
use std::rc::Rc;

use crate::builtins;
use crate::error::{Error, Result};
use crate::eval::{Interp, Scope};
use crate::reader::{self, Expr, ExprKind, Span};
use crate::value::Value;

pub struct Manifest {
    pub name: Rc<str>,
    expr: Expr,
}

pub struct Expect {
    pub manifest: Rc<str>,
    expected: Expr,
    pub span: Span,
}

pub struct Part {
    pub name: String,
    body: Vec<Expr>,
    pub expects: Vec<Expect>,
}

pub struct Program {
    interp: Interp,
    pub manifests: Vec<Manifest>,
    defines: Vec<(Rc<str>, Expr)>,
    pub parts: Vec<Part>,
}

const TOP_LEVEL_HINT: &str = "top-level cars must be [manifest ...], [define ...], or [part ...]";

fn name_of(expr: &Expr, what: &str) -> Result<Rc<str>> {
    match &expr.kind {
        ExprKind::Sym(name) => Ok(name.clone()),
        _ => Err(Error::at(expr.span, format!("expected a {what} name"))),
    }
}

impl Program {
    pub fn load(src: &str, base_dir: PathBuf) -> Result<Self> {
        let mut program = Program {
            interp: Interp { base_dir },
            manifests: Vec::new(),
            defines: Vec::new(),
            parts: Vec::new(),
        };
        for form in reader::read(src)? {
            let ExprKind::Form(items) = &form.kind else {
                return Err(Error::at(form.span, TOP_LEVEL_HINT));
            };
            match form.head() {
                Some("manifest") => {
                    let [_, name, expr] = items.as_slice() else {
                        return Err(Error::at(form.span, "usage: [manifest name \"text\"]"));
                    };
                    let name = name_of(name, "manifest")?;
                    if program.manifests.iter().any(|m| m.name == name) {
                        return Err(Error::at(
                            form.span,
                            format!("manifest `{name}` is already defined"),
                        ));
                    }
                    program.manifests.push(Manifest {
                        name,
                        expr: expr.clone(),
                    });
                }
                Some("define") => {
                    let [_, name, expr] = items.as_slice() else {
                        return Err(Error::at(form.span, "usage: [define name value]"));
                    };
                    program
                        .defines
                        .push((name_of(name, "define")?, expr.clone()));
                }
                Some("part") => program.parts.push(Self::load_part(&form, items)?),
                _ => return Err(Error::at(form.span, TOP_LEVEL_HINT)),
            }
        }
        Ok(program)
    }

    fn load_part(form: &Expr, items: &[Expr]) -> Result<Part> {
        let [_, name, rest @ ..] = items else {
            return Err(Error::at(
                form.span,
                "usage: [part 1 body... [expect manifest value]...]",
            ));
        };
        let name = match &name.kind {
            ExprKind::Int(n) => n.to_string(),
            ExprKind::Sym(s) => s.to_string(),
            _ => {
                return Err(Error::at(
                    name.span,
                    "part names must be a number or a name",
                ));
            }
        };
        let mut body = Vec::new();
        let mut expects = Vec::new();
        for expr in rest {
            if expr.head() != Some("expect") {
                body.push(expr.clone());
                continue;
            }
            let ExprKind::Form(items) = &expr.kind else {
                unreachable!()
            };
            let [_, manifest, expected] = items.as_slice() else {
                return Err(Error::at(expr.span, "usage: [expect manifest value]"));
            };
            expects.push(Expect {
                manifest: name_of(manifest, "manifest")?,
                expected: expected.clone(),
                span: expr.span,
            });
        }
        if body.is_empty() {
            return Err(Error::at(
                form.span,
                format!("part {name} has nothing to haul"),
            ));
        }
        Ok(Part {
            name,
            body,
            expects,
        })
    }

    /// The text of a manifest. Inline string manifests are dedented, so they
    /// can be indented to match the surrounding code.
    pub fn manifest_text(&self, name: &str) -> Result<Rc<str>> {
        let manifest = self
            .manifests
            .iter()
            .find(|m| &*m.name == name)
            .ok_or_else(|| Error::new(format!("no manifest named `{name}`")))?;
        let env = Scope::root();
        builtins::install(&env);
        let Value::Str(text) = self.interp.eval(&manifest.expr, &env)? else {
            return Err(Error::at(
                manifest.expr.span,
                format!("manifest `{name}` must be a str"),
            ));
        };
        match manifest.expr.kind {
            ExprKind::Str(_) => Ok(dedent(&text).into()),
            _ => Ok(text),
        }
    }

    /// An environment where `input` is the given manifest and every `define`
    /// has been evaluated.
    pub fn env_for(&self, manifest: &str) -> Result<Rc<Scope>> {
        let env = Scope::root();
        builtins::install(&env);
        env.set("input", Value::Str(self.manifest_text(manifest)?));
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

    /// Runs a part against an expectation's manifest: `(expected, actual)`.
    pub fn check(&self, part: &Part, expect: &Expect, env: &Rc<Scope>) -> Result<(Value, Value)> {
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
