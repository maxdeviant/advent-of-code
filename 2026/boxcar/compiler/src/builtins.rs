//! The standard library. Each car here was added because a puzzle needed it;
//! see CHANGELOG.md.

use std::cmp::Ordering;
use std::collections::HashMap;
use std::rc::Rc;

use crate::error::{Error, Result};
use crate::eval::{Interp, Scope};
use crate::value::{Builtin, BuiltinFn, Value};

pub fn install(env: &Scope) {
    let builtins: &[(&'static str, BuiltinFn)] = &[
        ("ints", ints),
        ("tally", tally),
        ("top", top),
        ("bottom", bottom),
        ("product", product),
    ];
    for &(name, f) in builtins {
        env.set(name, Value::Builtin(Builtin { name, f }));
    }
}

fn arity(name: &str, args: &[Value], expected: usize) -> Result<()> {
    if args.len() == expected {
        Ok(())
    } else {
        Err(Error::new(format!(
            "`{name}` takes {expected} argument(s), got {}",
            args.len()
        )))
    }
}

fn type_error(name: &str, expected: &str, got: &Value) -> Error {
    Error::new(format!(
        "`{name}` expected {expected}, got {}",
        got.type_name()
    ))
}

/// `[ints s]`: every integer in a str, as a list. On a list, applies itself
/// to each element, giving a list of lists.
fn ints(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("ints", args, 1)?;
    ints_in(&args[0])
}

fn ints_in(value: &Value) -> Result<Value> {
    match value {
        Value::Str(s) => Ok(Value::list(extract_ints(s)?)),
        Value::List(items) => Ok(Value::list(
            items.iter().map(ints_in).collect::<Result<_>>()?,
        )),
        other => Err(type_error("ints", "a str or list", other)),
    }
}

fn extract_ints(s: &str) -> Result<Vec<Value>> {
    let bytes = s.as_bytes();
    let mut out = Vec::new();
    let mut i = 0;
    while i < bytes.len() {
        let negative = bytes[i] == b'-' && bytes.get(i + 1).is_some_and(u8::is_ascii_digit);
        if !(negative || bytes[i].is_ascii_digit()) {
            i += 1;
            continue;
        }
        let start = i;
        i += usize::from(negative);
        while bytes.get(i).is_some_and(u8::is_ascii_digit) {
            i += 1;
        }
        let text = &s[start..i];
        let n = text
            .parse()
            .map_err(|_| Error::new(format!("`ints`: {text} does not fit in an int")))?;
        out.push(Value::Int(n));
    }
    Ok(out)
}

/// `[tally list]`: how many times each value appears.
fn tally(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("tally", args, 1)?;
    let Value::List(items) = &args[0] else {
        return Err(type_error("tally", "a list", &args[0]));
    };
    let mut counts = HashMap::new();
    for item in items.iter() {
        *counts.entry(item.clone()).or_insert(0) += 1;
    }
    Ok(Value::Tally(Rc::new(counts)))
}

/// `[top n x]`: on a tally, the `n` most common values; on a list, the `n`
/// largest values. Errors rather than guessing when a tie straddles the cutoff.
fn top(_: &Interp, args: &[Value]) -> Result<Value> {
    rank("top", args, Ordering::Greater)
}

/// `[bottom n x]`: on a tally, the `n` least common values; on a list, the `n`
/// smallest values. Errors rather than guessing when a tie straddles the cutoff.
fn bottom(_: &Interp, args: &[Value]) -> Result<Value> {
    rank("bottom", args, Ordering::Less)
}

/// Shared by `top` and `bottom`: the first `n` values when ranked so that
/// values comparing as `first` come first.
fn rank(name: &str, args: &[Value], first: Ordering) -> Result<Value> {
    arity(name, args, 2)?;
    let n = match &args[0] {
        Value::Int(n) if *n >= 0 => *n as usize,
        Value::Int(n) => return Err(Error::new(format!("`{name}` count must be >= 0, got {n}"))),
        other => return Err(type_error(name, "an int count", other)),
    };
    // Flips an ascending ordering so that `first` sorts to the front.
    let directed = |ordering: Ordering| {
        if first == Ordering::Greater {
            ordering.reverse()
        } else {
            ordering
        }
    };
    match &args[1] {
        Value::Tally(counts) => {
            if n > counts.len() {
                return Err(Error::new(format!(
                    "`{name} {n}`: the tally only has {} distinct value(s)",
                    counts.len()
                )));
            }
            let mut entries: Vec<_> = counts.iter().collect();
            sort_by(&mut entries, |a, b| {
                Ok(directed(a.1.cmp(b.1)).then(a.0.compare(b.0)?))
            })?;
            if n > 0 && n < entries.len() && entries[n - 1].1 == entries[n].1 {
                return Err(Error::new(format!(
                    "`{name} {n}` is ambiguous: {} and {} both appear {} time(s)",
                    entries[n - 1].0.repr(),
                    entries[n].0.repr(),
                    entries[n].1
                )));
            }
            Ok(Value::list(
                entries
                    .into_iter()
                    .take(n)
                    .map(|(v, _)| v.clone())
                    .collect(),
            ))
        }
        Value::List(items) => {
            let mut items = items.to_vec();
            sort_by(&mut items, |a, b| Ok(directed(a.compare(b)?)))?;
            items.truncate(n);
            Ok(Value::list(items))
        }
        other => Err(type_error(name, "a tally or list", other)),
    }
}

/// `[product list]`: all the ints multiplied together.
fn product(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("product", args, 1)?;
    let Value::List(items) = &args[0] else {
        return Err(type_error("product", "a list", &args[0]));
    };
    let mut acc: i64 = 1;
    for item in items.iter() {
        let Value::Int(n) = item else {
            return Err(type_error("product", "a list of ints", item));
        };
        acc = acc
            .checked_mul(*n)
            .ok_or_else(|| Error::new("`product` overflowed"))?;
    }
    Ok(Value::Int(acc))
}

/// A sort whose comparator can fail (e.g. comparing an int with a str).
fn sort_by<T>(items: &mut [T], mut cmp: impl FnMut(&T, &T) -> Result<Ordering>) -> Result<()> {
    let mut error = None;
    items.sort_by(|a, b| {
        cmp(a, b).unwrap_or_else(|e| {
            error.get_or_insert(e);
            Ordering::Equal
        })
    });
    error.map_or(Ok(()), Err)
}
