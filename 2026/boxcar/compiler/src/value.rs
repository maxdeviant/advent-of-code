use std::cmp::Ordering;
use std::collections::HashMap;
use std::fmt;
use std::hash::{Hash, Hasher};
use std::rc::Rc;

use crate::error::{Error, Result};
use crate::eval::{Interp, Scope};
use crate::reader::Expr;

pub type BuiltinFn = fn(&Interp, &[Value]) -> Result<Value>;

#[derive(Clone)]
pub struct Builtin {
    pub name: &'static str,
    pub f: BuiltinFn,
}

/// A `fn` parameter: a name, or `{a b}` to take apart a list.
pub enum Param {
    Name(Rc<str>),
    List(Vec<Param>),
}

pub struct Lambda {
    pub params: Vec<Param>,
    pub body: Vec<Expr>,
    pub env: Rc<Scope>,
}

#[derive(Clone)]
pub enum Value {
    Int(i64),
    Bool(bool),
    Str(Rc<str>),
    List(Rc<Vec<Value>>),
    /// Value -> number of times it was seen.
    Tally(Rc<HashMap<Value, i64>>),
    Fn(Rc<Lambda>),
    Builtin(Builtin),
}

impl Value {
    pub fn list(items: Vec<Value>) -> Self {
        Value::List(Rc::new(items))
    }

    pub fn type_name(&self) -> &'static str {
        match self {
            Value::Int(_) => "int",
            Value::Bool(_) => "bool",
            Value::Str(_) => "str",
            Value::List(_) => "list",
            Value::Tally(_) => "tally",
            Value::Fn(_) | Value::Builtin(_) => "fn",
        }
    }

    pub fn compare(&self, other: &Value) -> Result<Ordering> {
        match (self, other) {
            (Value::Int(a), Value::Int(b)) => Ok(a.cmp(b)),
            (Value::Str(a), Value::Str(b)) => Ok(a.cmp(b)),
            (Value::List(a), Value::List(b)) => {
                for (x, y) in a.iter().zip(b.iter()) {
                    match x.compare(y)? {
                        Ordering::Equal => {}
                        ordering => return Ok(ordering),
                    }
                }
                Ok(a.len().cmp(&b.len()))
            }
            _ => Err(Error::new(format!(
                "cannot compare {} with {}",
                self.type_name(),
                other.type_name()
            ))),
        }
    }

    /// The value as it would be written in Boxcar source.
    pub fn repr(&self) -> String {
        match self {
            Value::Int(n) => n.to_string(),
            Value::Bool(b) => b.to_string(),
            Value::Str(s) => format!("{s:?}"),
            Value::List(items) => {
                let items: Vec<_> = items.iter().map(Value::repr).collect();
                format!("{{{}}}", items.join(" "))
            }
            Value::Tally(counts) => {
                let mut entries: Vec<_> = counts.iter().collect();
                entries.sort_by(|a, b| {
                    b.1.cmp(a.1)
                        .then_with(|| a.0.compare(b.0).unwrap_or(Ordering::Equal))
                });
                let entries: Vec<_> = entries
                    .iter()
                    .map(|(value, count)| format!("{}:{count}", value.repr()))
                    .collect();
                format!("#tally{{{}}}", entries.join(" "))
            }
            Value::Fn(_) => "<fn>".into(),
            Value::Builtin(b) => format!("<fn {}>", b.name),
        }
    }
}

/// Strings print raw (so answers can be pasted straight into AoC); everything
/// else prints as its `repr`.
impl fmt::Display for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Value::Str(s) => write!(f, "{s}"),
            other => write!(f, "{}", other.repr()),
        }
    }
}

impl fmt::Debug for Value {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        write!(f, "{}", self.repr())
    }
}

impl PartialEq for Value {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Value::Int(a), Value::Int(b)) => a == b,
            (Value::Bool(a), Value::Bool(b)) => a == b,
            (Value::Str(a), Value::Str(b)) => a == b,
            (Value::List(a), Value::List(b)) => a == b,
            (Value::Tally(a), Value::Tally(b)) => a == b,
            (Value::Fn(a), Value::Fn(b)) => Rc::ptr_eq(a, b),
            (Value::Builtin(a), Value::Builtin(b)) => a.name == b.name,
            _ => false,
        }
    }
}

impl Eq for Value {}

impl Hash for Value {
    fn hash<H: Hasher>(&self, state: &mut H) {
        std::mem::discriminant(self).hash(state);
        match self {
            Value::Int(n) => n.hash(state),
            Value::Bool(b) => b.hash(state),
            Value::Str(s) => s.hash(state),
            Value::List(items) => items.hash(state),
            Value::Tally(counts) => counts.len().hash(state),
            Value::Fn(_) => {}
            Value::Builtin(b) => b.name.hash(state),
        }
    }
}
