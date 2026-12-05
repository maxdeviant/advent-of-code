//! The standard library. Each car here was added because a puzzle needed it;
//! see CHANGELOG.md.

use std::cmp::Ordering;
use std::collections::{HashMap, HashSet};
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
        ("trim", trim),
        ("chars", chars),
        ("index-of", index_of),
        ("fold", fold),
        ("+", add),
        ("-", sub),
        ("/", div),
        ("mod", modulo),
        ("sort-by", sort_by_key),
        ("lines", lines),
        ("enumerate", enumerate),
        ("indices-of", indices_of),
        ("pairs", pairs),
        ("map", map),
        ("concat", concat),
        ("intersect", intersect),
        ("count", count),
        ("=", equals),
        ("find", find),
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

/// `[trim s]`: the str without leading or trailing whitespace.
fn trim(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("trim", args, 1)?;
    let Value::Str(s) = &args[0] else {
        return Err(type_error("trim", "a str", &args[0]));
    };
    Ok(Value::Str(s.trim().into()))
}

/// `[chars s]`: each character of a str, as a list of one-character strs.
fn chars(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("chars", args, 1)?;
    let Value::Str(s) = &args[0] else {
        return Err(type_error("chars", "a str", &args[0]));
    };
    Ok(Value::list(
        s.chars().map(|c| Value::Str(c.to_string().into())).collect(),
    ))
}

/// `[index-of haystack needle]`: where `needle` first appears, counting from
/// 0: a substring's char position in a str, or an element's in a list.
/// Errors if it isn't there.
fn index_of(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("index-of", args, 2)?;
    let index = match (&args[0], &args[1]) {
        (Value::Str(haystack), Value::Str(needle)) => haystack
            .find(&**needle)
            .map(|byte| haystack[..byte].chars().count()),
        (Value::Str(_), other) => return Err(type_error("index-of", "a str needle", other)),
        (Value::List(items), needle) => items.iter().position(|item| item == needle),
        (other, _) => return Err(type_error("index-of", "a str or list", other)),
    };
    let index = index.ok_or_else(|| {
        Error::new(format!(
            "`index-of`: {} is not in {}",
            args[1].repr(),
            args[0].repr()
        ))
    })?;
    Ok(Value::Int(index as i64))
}

/// `[indices-of haystack needle]`: everywhere `needle` appears, counting from
/// 0, like `index-of`. Empty if it isn't there.
fn indices_of(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("indices-of", args, 2)?;
    let indices: Vec<usize> = match (&args[0], &args[1]) {
        (Value::Str(_), Value::Str(needle)) if needle.is_empty() => {
            return Err(Error::new("`indices-of`: the needle is empty"));
        }
        (Value::Str(haystack), Value::Str(needle)) => haystack
            .match_indices(&**needle)
            .map(|(byte, _)| haystack[..byte].chars().count())
            .collect(),
        (Value::Str(_), other) => return Err(type_error("indices-of", "a str needle", other)),
        (Value::List(items), needle) => items
            .iter()
            .enumerate()
            .filter(|(_, item)| *item == needle)
            .map(|(i, _)| i)
            .collect(),
        (other, _) => return Err(type_error("indices-of", "a str or list", other)),
    };
    Ok(Value::list(
        indices.into_iter().map(|i| Value::Int(i as i64)).collect(),
    ))
}

/// `[fold f init list]`: starting from `init`, calls `[f acc item]` for each
/// item in turn, feeding each result in as the next `acc`.
fn fold(interp: &Interp, args: &[Value]) -> Result<Value> {
    arity("fold", args, 3)?;
    let Value::List(items) = &args[2] else {
        return Err(type_error("fold", "a list", &args[2]));
    };
    items.iter().try_fold(args[1].clone(), |acc, item| {
        interp.call(&args[0], &[acc, item.clone()])
    })
}

fn int_arg(name: &str, value: &Value) -> Result<i64> {
    match value {
        Value::Int(n) => Ok(*n),
        other => Err(type_error(name, "an int", other)),
    }
}

/// `[+ a b ...]`: the sum of its ints.
fn add(_: &Interp, args: &[Value]) -> Result<Value> {
    let mut acc: i64 = 0;
    for arg in args {
        acc = acc
            .checked_add(int_arg("+", arg)?)
            .ok_or_else(|| Error::new("`+` overflowed"))?;
    }
    Ok(Value::Int(acc))
}

/// `[- a b ...]`: `a` minus the rest; `[- a]` is `a` negated.
fn sub(_: &Interp, args: &[Value]) -> Result<Value> {
    let overflow = || Error::new("`-` overflowed");
    let Some((first, rest)) = args.split_first() else {
        return Err(Error::new("`-` takes at least 1 argument, got 0"));
    };
    let first = int_arg("-", first)?;
    if rest.is_empty() {
        return first.checked_neg().map(Value::Int).ok_or_else(overflow);
    }
    let mut acc = first;
    for arg in rest {
        acc = acc.checked_sub(int_arg("-", arg)?).ok_or_else(overflow)?;
    }
    Ok(Value::Int(acc))
}

/// `[/ a n]`: `a` divided by `n`, rounded so that it agrees with `mod`:
/// `a` = `[/ a n]` × `n` + `[mod a n]`.
fn div(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("/", args, 2)?;
    let a = int_arg("/", &args[0])?;
    let n = int_arg("/", &args[1])?;
    if n == 0 {
        return Err(Error::new("`/` by zero"));
    }
    a.checked_div_euclid(n)
        .map(Value::Int)
        .ok_or_else(|| Error::new("`/` overflowed"))
}

/// `[mod a n]`: `a` modulo `n`, always between 0 and `n` - 1 (for positive
/// `n`), even when `a` is negative.
fn modulo(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("mod", args, 2)?;
    let a = int_arg("mod", &args[0])?;
    let n = int_arg("mod", &args[1])?;
    if n == 0 {
        return Err(Error::new("`mod` by zero"));
    }
    a.checked_rem_euclid(n)
        .map(Value::Int)
        .ok_or_else(|| Error::new("`mod` overflowed"))
}

/// `[sort-by f list]`: the list sorted by `[f item]`, smallest first. Items
/// with equal keys keep their order.
fn sort_by_key(interp: &Interp, args: &[Value]) -> Result<Value> {
    arity("sort-by", args, 2)?;
    let Value::List(items) = &args[1] else {
        return Err(type_error("sort-by", "a list", &args[1]));
    };
    let mut keyed = items
        .iter()
        .map(|item| Ok((interp.call(&args[0], std::slice::from_ref(item))?, item.clone())))
        .collect::<Result<Vec<_>>>()?;
    sort_by(&mut keyed, |a, b| a.0.compare(&b.0))?;
    Ok(Value::list(keyed.into_iter().map(|(_, item)| item).collect()))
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

fn list_arg<'a>(name: &str, value: &'a Value) -> Result<&'a Rc<Vec<Value>>> {
    match value {
        Value::List(items) => Ok(items),
        other => Err(type_error(name, "a list", other)),
    }
}

/// `[lines s]`: a str split into its lines, without their line endings.
fn lines(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("lines", args, 1)?;
    let Value::Str(s) = &args[0] else {
        return Err(type_error("lines", "a str", &args[0]));
    };
    Ok(Value::list(
        s.lines().map(|line| Value::Str(line.into())).collect(),
    ))
}

/// `[enumerate list]`: each item paired with its index, as `{i item}`,
/// counting from 0.
fn enumerate(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("enumerate", args, 1)?;
    let items = list_arg("enumerate", &args[0])?;
    Ok(Value::list(
        items
            .iter()
            .enumerate()
            .map(|(i, item)| Value::list(vec![Value::Int(i as i64), item.clone()]))
            .collect(),
    ))
}

/// `[pairs list]`: every `{a b}` where `a` comes before `b` in the list.
fn pairs(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("pairs", args, 1)?;
    let items = list_arg("pairs", &args[0])?;
    let mut out = Vec::new();
    for (i, a) in items.iter().enumerate() {
        for b in &items[i + 1..] {
            out.push(Value::list(vec![a.clone(), b.clone()]));
        }
    }
    Ok(Value::list(out))
}

/// `[map f list]`: `[f item]` for each item.
fn map(interp: &Interp, args: &[Value]) -> Result<Value> {
    arity("map", args, 2)?;
    let items = list_arg("map", &args[1])?;
    Ok(Value::list(
        items
            .iter()
            .map(|item| interp.call(&args[0], std::slice::from_ref(item)))
            .collect::<Result<_>>()?,
    ))
}

/// `[concat lists]`: a list of lists joined end to end into one list.
fn concat(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("concat", args, 1)?;
    let mut out = Vec::new();
    for list in list_arg("concat", &args[0])?.iter() {
        out.extend(list_arg("concat", list)?.iter().cloned());
    }
    Ok(Value::list(out))
}

/// `[intersect a b]`: the items of `b` that also appear in `a`, in `b`'s order.
fn intersect(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("intersect", args, 2)?;
    let a: HashSet<&Value> = list_arg("intersect", &args[0])?.iter().collect();
    let b = list_arg("intersect", &args[1])?;
    Ok(Value::list(
        b.iter().filter(|item| a.contains(item)).cloned().collect(),
    ))
}

/// `[count list]`: how many items are in a list.
fn count(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("count", args, 1)?;
    Ok(Value::Int(list_arg("count", &args[0])?.len() as i64))
}

/// `[= a b]`: whether `a` and `b` are the same value.
fn equals(_: &Interp, args: &[Value]) -> Result<Value> {
    arity("=", args, 2)?;
    Ok(Value::Bool(args[0] == args[1]))
}

/// `[find f list]`: the first item for which `[f item]` is true, without
/// calling `f` on the items after it. Errors if there isn't one.
fn find(interp: &Interp, args: &[Value]) -> Result<Value> {
    arity("find", args, 2)?;
    for item in list_arg("find", &args[1])?.iter() {
        match interp.call(&args[0], std::slice::from_ref(item))? {
            Value::Bool(true) => return Ok(item.clone()),
            Value::Bool(false) => {}
            other => return Err(type_error("find", "a fn that returns a bool", &other)),
        }
    }
    Err(Error::new("`find`: no item matches"))
}
