# Advent Of Code

A collection of my solutions for Advent of Code, organized by programming language.
This repository serves as a long-term archive to track progress, experiment
with different problem-solving approaches, and revisit past challenges.

Each language (`rust/`, `scala/`, `zig/`) has its own build root, per-year directories (`year2025/`, `year2026/`, …), and a `resources/` directory organized by year (`resources/year2026/`) backed by a shared `git-crypt` encrypted `/inputs/` folder.
The goal is consistency, learning, and steady improvement—one December at a time.

## Usage

### Zig (`cd zig`)

```bash
zig build run -Dday=1                 # run (defaults: current year, day=1; pass -Dyear=YYYY to override)
zig build test -Dday=1                # test one day
zig build test-aoc                    # test shared helpers
zig build new -Dday=6                 # scaffold day + input files for current year
```

### Rust (`cd rust`)

```bash
cargo run -p year2025 -- 1            # run (accepts 1, 01, or day01)
cargo test -p year2025 day01          # test one day
cargo test                            # test entire workspace
```

### Scala (`cd scala`)

Compiled to native code via **Scala Native**, using [`elven`](https://github.com/omar-s-ta/elven) for shared puzzle utilities and the `Day` runner.

```bash
sbt "runDay 1"                        # run day (defaults: current year; optional: "runDay 1 2026")
sbt "testOnly year2026.Day01Suite"    # test one day
sbt test                              # test all years
sbt "newDay 10"                       # scaffold day + input files (optional year: "newDay 10 2026")
```
