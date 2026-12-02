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
