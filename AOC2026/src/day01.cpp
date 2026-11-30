// Advent of Code 2026 - Day 01
// https://adventofcode.com/2026/day/01
//
// - parse() turns the raw input text into whatever structure you need.
// - part1() / part2() return the answer (any number type or a string).
// - If part 2 parses the input differently, add a parse2() method.

#include "aoc/day.h"
#include "aoc/tests.h"
#include "aoc/utils.h"

#include <string>
#include <vector>

using namespace aoc;

namespace {

struct Day01 : Day<Day01> {
    static constexpr int DAY = 01;

    using Input = std::vector<std::string>;

    Input parse(const std::string& text) const { return lines(text); }

    std::string part1(const Input& input) const {
        return "TODO"; // e.g. to_display(...)
    }

    std::string part2(const Input& input) const { return "TODO"; }

    // Uncomment if part 2 parses the input differently than part 1:
    // Input parse2(const std::string& text) const { return parse(text); }
};

// Example-based tests, declared at namespace scope (one line each, no
// separators). Paste the examples straight from the puzzle page into the raw
// string literals (R"(...)"), one per part, or as many as you need. For very
// long examples use AOC_TEST_FILE, and to test a helper function instead of
// a full part use AOC_TEST_FN:
//
// AOC_TEST(01, "part1-example", 1, "142", R"(
// 1abc2
// pqr3stu8vwx
// treb7uchet
// )");
//
// AOC_TEST(01, "part2-example", 2, "281", R"(
// two1nine
// eightwothree
// )");
//
// AOC_TEST_FILE(01, "part1-big", 1, "55123", "tests/data/day01-big.in");
// AOC_TEST_FN(01, "to-int", [](const std::string& s) { return to_display(to_int(s)); }, "12", "12");

} // namespace

REGISTER_DAY(01, Day01)
