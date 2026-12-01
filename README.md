# aoc2026

[Advent of Code 2026](https://adventofcode.com/2026) solutions in OCaml.

```sh
dune build
dune test
dune exec aoc2026 -- DAY [INPUT_FILE]   # defaults to inputs/dayNN.txt
```

Puzzle inputs go in `inputs/` (gitignored). New days live in `lib/dayNN.ml` and are registered in `bin/main.ml`.
