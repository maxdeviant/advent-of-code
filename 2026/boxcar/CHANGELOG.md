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
