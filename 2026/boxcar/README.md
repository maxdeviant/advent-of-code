# Boxcar

A programming language for Advent of Code 2026.

```
[train input [ints] [tally] [top 3] [product]]
```

## The rule

**Features are added only when a puzzle forces them.** Each day's new cars are
recorded in [CHANGELOG.md](CHANGELOG.md).

## Usage

The interpreter lives in [`compiler/`](compiler); solutions live in `days/`.

```sh
nix develop          # from this directory: puts `boxcar` (and cargo, clippy, …) on PATH
                     # (or let direnv do it: `direnv allow` once, then just `cd` in)

boxcar test days/day_01/solution.box   # check every [expect ...]
boxcar run  days/day_01/solution.box   # answer using the `puzzle` manifest
boxcar run  days/day_01/solution.box --manifest example
cargo test --manifest-path compiler/Cargo.toml   # check every day at once
```

In the dev shell, `boxcar` runs the working copy of `compiler/`, rebuilding it
when the source changes, so new cars are available immediately.

To use a snapshot of the current version outside the dev shell:

```sh
nix run . -- test days/day_01/solution.box
nix profile install .
```

## Syntax

| Syntax     | Meaning                              |
| ---------- | ------------------------------------ |
| `[f a b]`  | a car: call `f` with `a` and `b`     |
| `{1 2 3}`  | a list literal                       |
| `"text"`   | a str                                |
| `42`, `-7` | an int (i64)                         |
| `; ...`    | a comment                            |

## Top-level cars

```
[manifest example "
  ...indented text...
"]                                        ; inline input, dedented
[manifest puzzle [include "input.txt"]]   ; input from a file next to the program

[define ids [train input [ints]]]         ; shared by every part

[part 1
  [train ids [tally] [top 3] [product]]
  [expect example 186276]]
```

- `input` is the text of the manifest being run: `puzzle` for `boxcar run`,
  and whichever manifest each `expect` names for `boxcar test`.
- Manifests are loaded lazily, so `test` works before `input.txt` exists.

## Special forms

- **`[train cargo car...]`**: threads the cargo through each car as its _last_
  argument. `[top 3]` in a train means `[top 3 cargo]`; a bare name or a
  `[fn ...]` car is called with the cargo alone.
- **`[fn [x y] body...]`**: a lambda. A parameter written as a list, like
  `{x y}`, takes apart a list argument.
- **`[include "path"]`**: a file's contents, relative to the `.box` file.

## Types

`int`, `str`, `list`, `tally` (value → count), `fn`.
