# Advent Of Code

A collection of my solutions for Advent of Code, organized by programming language.
This repository serves as a long-term archive to track progress, experiment
with different problem-solving approaches, and revisit past challenges.

Each language (`rust/`, `scala/`, `zig/`) has its own build root, per-year directories (`year2025/`, `year2026/`, …), and a `resources/` directory organized by year (`resources/year2026/`) backed by a shared `git-crypt` encrypted `/inputs/` folder.
The goal is consistency, learning, and steady improvement—one December at a time.

## Usage

### Zig (`cd zig`)

```bash
zig build run -Dyear=2026 -Dday=1     # run (defaults: year=2026, day=1)
zig build test -Dyear=2026 -Dday=1    # test one day
zig build test-aoc                    # test shared helpers
zig build new -Dyear=2026 -Dday=6     # scaffold day + input files
```

### Rust (`cd rust`)

```bash
cargo run -p year2025 -- 1            # run (accepts 1, 01, or day01)
cargo test -p year2025 day01          # test one day
cargo test                            # test entire workspace
```

### Scala (`cd scala`)

```bash
sbt "runMain year2026.runDay01"       # run @main def runDay01
sbt "testOnly year2026.Day01Suite"    # test one day
sbt test                              # test all years
```
