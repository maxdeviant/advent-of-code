# Changelog

One car per day.

## Car 1: Dusty Shed

The engine: the reader, `train`, `fn`, `manifest`, `include`, `define`, `part`,
and `expect`, plus `boxcar run` and `boxcar test`.

- `ints`: every integer in a str (`-` directly before a digit counts as a
  negative sign); on a list, applied to each element.
- `tally`: count occurrences in a list.
- `top`: the `n` most common values in a tally, or the `n` largest in a list.
  Errors if a tie straddles the cutoff.
- `bottom`: the mirror of `top`: the `n` least common values in a tally, or
  the `n` smallest in a list.
- `product`: multiply a list of ints (errors on overflow).

## Car 2: Fulminating Farmland

- `trim`: a str without leading or trailing whitespace.
- `chars`: each character of a str, as a list of one-character strs.
- `index-of`: where a needle first appears in a str (char position) or list,
  counting from 0. Errors if it isn't there.
- `fold`: `[fold f init list]` calls `[f acc item]` for each item, threading
  the result through as `acc`.
- `+`, `-`: sum, and difference (`[- a]` negates). Error on overflow.
- `mod`: `[mod a n]`, never negative for positive `n`.
- `sort-by`: `[sort-by f list]` sorts by `[f item]`, smallest first (stable).

## Car 3: Foggy Forest

- `fn` parameters can take apart a list: `[fn [{row line}] ...]` binds `row`
  and `line` to the two items of its argument (and nest: `{a {b c}}`). Errors
  if the lengths differ.
- `lines`: a str split into its lines.
- `enumerate`: each item of a list paired with its index, as `{i item}`.
- `indices-of`: like `index-of`, but every position, as a list (empty if
  there are none).
- `pairs`: every `{a b}` where `a` comes before `b` in a list.
- `map`: `[map f list]` calls `[f item]` on each item.
- `concat`: a list of lists joined into one list.
- `intersect`: `[intersect a b]` keeps the items of `b` that are also in `a`.
- `count`: how many items are in a list.
- `/`: `[/ a n]`, rounded so that it agrees with `mod`. Errors on division by
  zero.

## Shunting: Tests

Not a car: the checks moved out of the solution, into a `[tests ...]` section
at the end of the file (like Rust's `#[cfg(test)] mod tests`).

- `[tests [example name input [part n expected]...]]` replaces `manifest` and
  `expect`. Each example's input is written once, next to its answer for every
  part it checks.
- `boxcar run` reads `input.txt` next to the program; `--input <file>`
  replaces `--manifest <name>`.

## Car 4: Perilous Pier

- `bool`: a new type, `true` or `false`.
- `=`: `[= a b]`, whether `a` and `b` are the same value.
- `find`: `[find f list]`, the first item for which `[f item]` is true. It
  stops there, without calling `f` on the rest. Errors if there isn't one.
