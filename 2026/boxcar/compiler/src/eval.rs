use std::cell::RefCell;
use std::collections::HashMap;
use std::path::PathBuf;
use std::rc::Rc;

use crate::error::{Error, Result};
use crate::reader::{Expr, ExprKind, Span};
use crate::value::{Lambda, Param, Value};

/// Names that are handled by the evaluator rather than looked up.
const SPECIAL_FORMS: &[&str] = &[
    "fn", "train", "include", "define", "manifest", "part", "expect",
];

pub struct Scope {
    vars: RefCell<HashMap<Rc<str>, Value>>,
    parent: Option<Rc<Scope>>,
}

impl Scope {
    pub fn root() -> Rc<Self> {
        Rc::new(Self {
            vars: RefCell::default(),
            parent: None,
        })
    }

    pub fn child(parent: &Rc<Scope>) -> Rc<Self> {
        Rc::new(Self {
            vars: RefCell::default(),
            parent: Some(parent.clone()),
        })
    }

    pub fn get(&self, name: &str) -> Option<Value> {
        if let Some(value) = self.vars.borrow().get(name) {
            return Some(value.clone());
        }
        self.parent.as_ref()?.get(name)
    }

    pub fn set(&self, name: impl Into<Rc<str>>, value: Value) {
        self.vars.borrow_mut().insert(name.into(), value);
    }
}

pub struct Interp {
    /// Directory that `[include ...]` paths are resolved against.
    pub base_dir: PathBuf,
}

impl Interp {
    pub fn eval(&self, expr: &Expr, env: &Rc<Scope>) -> Result<Value> {
        match &expr.kind {
            ExprKind::Int(n) => Ok(Value::Int(*n)),
            ExprKind::Str(s) => Ok(Value::Str(s.clone())),
            ExprKind::Sym(name) => env
                .get(name)
                .ok_or_else(|| Error::at(expr.span, format!("unknown name `{name}`"))),
            ExprKind::List(items) => Ok(Value::list(
                items
                    .iter()
                    .map(|item| self.eval(item, env))
                    .collect::<Result<_>>()?,
            )),
            ExprKind::Form(items) => self.eval_form(expr.span, items, env),
        }
    }

    fn eval_form(&self, span: Span, items: &[Expr], env: &Rc<Scope>) -> Result<Value> {
        let Some((head, args)) = items.split_first() else {
            return Err(Error::at(span, "empty car `[]`"));
        };
        match head.as_sym() {
            Some("fn") => return self.eval_fn(span, args, env),
            Some("train") => return self.eval_train(span, args, env),
            Some("include") => return self.eval_include(span, args, env),
            Some(name @ ("define" | "manifest" | "part")) => {
                return Err(Error::at(
                    span,
                    format!("`{name}` is only allowed at the top level"),
                ));
            }
            Some("expect") => {
                return Err(Error::at(
                    span,
                    "`expect` is only allowed directly inside a `part`",
                ));
            }
            _ => {}
        }
        let f = self.eval(head, env)?;
        let args = args
            .iter()
            .map(|arg| self.eval(arg, env))
            .collect::<Result<Vec<_>>>()?;
        self.call(&f, &args).map_err(|e| e.or_at(span))
    }

    /// `[fn [x y] body...]`
    fn eval_fn(&self, span: Span, args: &[Expr], env: &Rc<Scope>) -> Result<Value> {
        let Some((params, body)) = args.split_first() else {
            return Err(Error::at(span, "`fn` needs a parameter list: [fn [x] ...]"));
        };
        let ExprKind::Form(params) = &params.kind else {
            return Err(Error::at(
                params.span,
                "expected a parameter list like [x y]",
            ));
        };
        let params = params.iter().map(param).collect::<Result<_>>()?;
        if body.is_empty() {
            return Err(Error::at(span, "`fn` needs a body"));
        }
        Ok(Value::Fn(Rc::new(Lambda {
            params,
            body: body.to_vec(),
            env: env.clone(),
        })))
    }

    /// `[train cargo car...]`: threads the cargo through each car as its last
    /// argument. A bare name or `[fn ...]` car is called with the cargo alone.
    fn eval_train(&self, span: Span, args: &[Expr], env: &Rc<Scope>) -> Result<Value> {
        let Some((engine, cars)) = args.split_first() else {
            return Err(Error::at(
                span,
                "`train` needs cargo: [train cargo [car] ...]",
            ));
        };
        let mut cargo = self.eval(engine, env)?;
        for car in cars {
            cargo = self.couple(car, cargo, env)?;
        }
        Ok(cargo)
    }

    fn couple(&self, car: &Expr, cargo: Value, env: &Rc<Scope>) -> Result<Value> {
        let result = match &car.kind {
            ExprKind::Form(items) if car.head() != Some("fn") => {
                let Some((head, args)) = items.split_first() else {
                    return Err(Error::at(car.span, "empty car `[]`"));
                };
                if let Some(name) = head.as_sym().filter(|name| SPECIAL_FORMS.contains(name)) {
                    return Err(Error::at(
                        car.span,
                        format!("`{name}` can't be coupled as a car"),
                    ));
                }
                let f = self.eval(head, env)?;
                let mut args = args
                    .iter()
                    .map(|arg| self.eval(arg, env))
                    .collect::<Result<Vec<_>>>()?;
                args.push(cargo);
                self.call(&f, &args)
            }
            _ => {
                let f = self.eval(car, env)?;
                self.call(&f, &[cargo])
            }
        };
        result.map_err(|e| e.or_at(car.span))
    }

    /// `[include "path"]`: the contents of a file, relative to the program.
    fn eval_include(&self, span: Span, args: &[Expr], env: &Rc<Scope>) -> Result<Value> {
        let [path] = args else {
            return Err(Error::at(
                span,
                "`include` takes one path: [include \"input.txt\"]",
            ));
        };
        let Value::Str(path) = self.eval(path, env)? else {
            return Err(Error::at(path.span, "`include` path must be a str"));
        };
        let full = self.base_dir.join(&*path);
        std::fs::read_to_string(&full)
            .map(|text| Value::Str(text.into()))
            .map_err(|e| Error::at(span, format!("cannot include {}: {e}", full.display())))
    }

    pub fn call(&self, f: &Value, args: &[Value]) -> Result<Value> {
        match f {
            Value::Builtin(builtin) => (builtin.f)(self, args),
            Value::Fn(lambda) => {
                if args.len() != lambda.params.len() {
                    return Err(Error::new(format!(
                        "fn expected {} argument(s), got {}",
                        lambda.params.len(),
                        args.len()
                    )));
                }
                let scope = Scope::child(&lambda.env);
                for (param, arg) in lambda.params.iter().zip(args) {
                    bind(&scope, param, arg)?;
                }
                let mut result = None;
                for expr in &lambda.body {
                    result = Some(self.eval(expr, &scope)?);
                }
                Ok(result.expect("fn bodies are non-empty"))
            }
            other => Err(Error::new(format!("{} is not callable", other.type_name()))),
        }
    }
}

/// A parameter: a name, or `{a b}` to take apart a list.
fn param(expr: &Expr) -> Result<Param> {
    match &expr.kind {
        ExprKind::Sym(name) => Ok(Param::Name(name.clone())),
        ExprKind::List(items) => Ok(Param::List(items.iter().map(param).collect::<Result<_>>()?)),
        _ => Err(Error::at(
            expr.span,
            "parameters must be names or lists of them, like x or {x y}",
        )),
    }
}

fn bind(scope: &Scope, param: &Param, arg: &Value) -> Result<()> {
    match (param, arg) {
        (Param::Name(name), _) => scope.set(name.clone(), arg.clone()),
        (Param::List(params), Value::List(items)) if params.len() == items.len() => {
            for (param, item) in params.iter().zip(items.iter()) {
                bind(scope, param, item)?;
            }
        }
        (Param::List(params), _) => {
            return Err(Error::new(format!(
                "fn expected a list of {} item(s), got {}",
                params.len(),
                arg.repr()
            )));
        }
    }
    Ok(())
}
