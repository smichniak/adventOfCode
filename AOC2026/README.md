# Advent of Code 2026 — C++

C++23 setup for [Advent of Code 2026](https://adventofcode.com/2026): a single
`aoc` binary with a CLI dispatcher, per-part timing, example-based tests and
input scaffolding.

## Requirements

- CMake ≥ 3.28 (`brew install cmake`)
- Apple Clang with C++23 (Xcode Command Line Tools; any C++23 compiler works)

## Quickstart

```bash
cmake -B build -DCMAKE_BUILD_TYPE=Release   # add -DCMAKE_BUILD_TYPE=Debug while iterating
cmake --build build
./build/aoc new 1                           # scaffold src/day01.cpp + input/day01.in
./build/aoc 1                               # run both parts with timing
```

## Daily workflow

1. `./build/aoc new 3` — creates `src/day03.cpp` from `src/day_template.tmp`
   and an empty `input/day03.in`.
2. Get the input: `AOC_SESSION=<cookie> scripts/fetch_input.sh 3` (see below)
   or paste it into `input/day03.in`.
3. Solve in `src/day03.cpp`: `parse()` → `part1()` / `part2()`. If part 2
   parses differently, add a `parse2()` method.
4. Paste the puzzle's examples into the `AOC_TESTS` block and verify with
   `./build/aoc test 3`.
5. `cmake --build build && ./build/aoc 3` and submit the answers.

## Commands

| Command                  | Description                                        |
| ------------------------ | -------------------------------------------------- |
| `aoc <day>`              | run both parts of a day, with timing               |
| `aoc <day> [1\|2]`       | run a single part                                  |
| `aoc all [--time]`       | run every day that has an input (`--time` shows timings) |
| `aoc test [day]`         | run example tests (all days if omitted)            |
| `aoc new <day>`          | scaffold a new day (`--overwrite` to replace)      |

## Tests

Examples live **in the day's source file** (no per-day example files to
name), so any messy pattern works: several examples per day, different
examples for part 1 and 2, or tests of helper functions. Each test is a
one-line declaration at namespace scope:

```cpp
AOC_TEST(1, "part1-example", 1, "142", R"(
1abc2
pqr3stu8vwx
treb7uchet
)");

AOC_TEST(1, "part2-example", 2, "281", R"(
two1nine
eightwothree
)");

AOC_TEST_FILE(1, "part1-big", 1, "55123", "tests/data/day01-big.in"); // optional
AOC_TEST_FN(1, "parse-line", to_string_helper, "12", "1abc2");        // optional
```

Expected values are strings, compared against the same formatting used for
real answers. Each day is also registered with CTest, so a full-season check
is:

```bash
ctest --test-dir build --output-on-failure
```

## Fetching input

Real inputs are yours alone and must **never** be committed (they are
git-ignored). To download them:

```bash
export AOC_SESSION=<session cookie value from adventofcode.com>
scripts/fetch_input.sh 3          # -> input/day03.in (refuses to overwrite; --force to override)
```

The script is polite to the AoC servers: run it manually per day, never in a
loop, and keep the identifying `User-Agent`.

## Layout

```
AOC2026/
├── CMakeLists.txt          # C++23, Release by default, CTest registration
├── scripts/fetch_input.sh  # input downloader (AOC_SESSION cookie)
├── input/                  # real puzzle inputs - fully git-ignored
├── include/aoc/            # framework: day registry, runner, tests, args, utils
└── src/
    ├── main.cpp            # CLI dispatcher
    ├── day01.cpp …         # one translation unit per day (self-registering)
    └── day_template.tmp    # scaffold used by `aoc new`
```

## Utility belt (`aoc/utils.h`)

`read_file`, `split`, `lines` (keeps empty lines), `trim`, `normalize_eol`,
`replace_all`, `to_int` (strict, via `from_chars`), `to_ints`,
`extract_ints` (all `[-0-9]+` runs in free text).

## Code style

One style for the whole year, defined in `.clang-format`: LLVM base,
4-space indent, 120 columns, left-aligned pointers. Editor format-on-save
(clangd in Cursor) picks it up automatically; to format from the terminal:

```bash
clang-format -i include/aoc/*.h src/*.cpp
```
