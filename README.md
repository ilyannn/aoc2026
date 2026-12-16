# Advent of Code 2026 in babashka

My solutions to [Advent of Code 2026](https://adventofcode.com/2026), written in
Clojure and run with [babashka](https://babashka.org).

## Who wrote what

- **The harness** (`src/aoc/main.clj`, `src/aoc/util.clj`, the day template, the
  justfile, tool pins and git hook) was written by Claude Code (Claude Opus 5.5).
- **The solutions** (`src/aoc/dayNN.clj`) are mine. I was learning Clojure as I went
  and used Claude as a reference: it answered questions about the language, explained
  error messages and reviewed finished solutions. Ideas that came from those reviews
  are marked in comments, and earlier versions are kept next to later ones
  (`part1-v1`, `part1-v2`, ...) so the progression stays visible.

Commits that Claude helped with carry an `Assisted-by: Claude Code/...` trailer.

## Running

Tools are pinned in `.tool-versions`; install them with [mise](https://mise.jdx.dev).

```sh
mise install
just hooks                     # pre-push hook runs `just check`
just new 3 ~/Downloads/input.txt   # src/aoc/day03.clj, examples/day03.edn, inputs/day03.txt
just run                       # latest day: examples, the real input, then its tests
just check                     # lint + every day's examples
```

Each day is one namespace with a `part1` and a `part2` function that take the input as
a string. Every function named `part1` or `part1-<anything>` runs (likewise `part2`),
and they must all give the same answer. The real input is skipped until all examples
pass.

`just run N` also runs day N's tests: any `deftest` in `src/aoc/dayNN.clj` (my own
checks) and in `test/aoc/dayNN_test.clj` (tests Claude wrote), when that file exists.

## Not included

Advent of Code
[asks](https://adventofcode.com/2026/about) that repositories not include puzzle text
or inputs, so `inputs/` and `examples/` are git-ignored. To run a day, save your own
input and copy that day's examples from the puzzle page into `examples/dayNN.edn`:

```clojure
[{:input "..." :part1 42}
 {:input "..." :part2 7}
 {:input "..." :args {:target 7} :part2 "12,22"}]
```

When a puzzle's example uses different settings from the real puzzle, put them in
`:args`: that example then calls the part with them as a second argument, and the real
input calls it with the input alone.
