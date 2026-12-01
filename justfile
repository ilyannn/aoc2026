# Advent of Code 2026 in babashka. `just` lists recipes.

set positional-arguments

default:
    @just --list

# Run a day's parts on its examples, then on the real input (latest day if none given)
run *args:
    @bb -m aoc.main run "$@"

# Create src/aoc/dayNN.clj from the template; copy the input file if given
new day *input:
    @bb -m aoc.main new "$@"

# Every static check, formatters in check mode included; fails on warnings
lint:
    @just --fmt --check --unstable
    @cljfmt check src
    @clj-kondo --fail-level warning --lint src

# Offline tests: every day's examples
test:
    @bb -m aoc.main test

# Lint + test
check: lint test

# Rewrite files with the formatters lint checks
fmt:
    @just --fmt --unstable
    @cljfmt fix src

# Use the versioned git hooks in .githooks/ (pre-push runs `just check`)
hooks:
    git config core.hooksPath .githooks
