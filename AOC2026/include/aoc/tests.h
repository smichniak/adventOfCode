#pragma once

#include <functional>
#include <map>
#include <string>
#include <utility>
#include <vector>

namespace aoc {

// ---------------------------------------------------------------------------
// Example-based test cases
// ---------------------------------------------------------------------------
// Test cases are declared in the day's .cpp next to the solution, so there is
// no per-day example file naming contract. Each case carries its own input
// (inline raw string, or a committed file for long examples) and its expected
// value:
//
//   AOC_TEST(12, "part1-example", 1, "142", R"(
// 1abc2
// pqr3stu8vwx
// )");
//
//   AOC_TEST(12, "part2-example", 2, "281", R"(two1nine
// eightwothree)");
//
//   AOC_TEST_FILE(12, "part1-big", 1, "55123", "tests/data/day12-big.in");
//   AOC_TEST_FN(12, "parse-word", word_to_string, "ok", "some word");
//
// - part 1 and 2 may use different examples: each case carries its own input
// - several cases per day are fine (just add more lines)
// - expected values are strings and are compared against the same formatting
//   the runner uses for real answers (see aoc::to_display)
// - AOC_TEST_FN runs `fn` (a std::string -> std::string callable) instead of
//   a full part, handy for unit-testing helpers
//
// The first argument must match the day's REGISTER_DAY number.
struct TestCase {
    int day = 0;
    std::string name;
    int part = 0; // 1 or 2 to run a full part; 0 runs `fn` instead
    std::string expected;
    std::string input;     // inline input (raw string literal)
    std::string file_path; // relative to the project root; takes precedence over `input`
    std::function<std::string(const std::string&)> fn;
};

inline std::map<int, std::vector<TestCase>>& test_registry() {
    static std::map<int, std::vector<TestCase>> registry;
    return registry;
}

inline bool add_test(int day, std::string name, int part, std::string expected, std::string input) {
    test_registry()[day].push_back(TestCase{
        .day = day, .name = std::move(name), .part = part, .expected = std::move(expected), .input = std::move(input)});
    return true;
}

inline bool add_test_file(int day, std::string name, int part, std::string expected, std::string file_path) {
    test_registry()[day].push_back(TestCase{.day = day,
                                            .name = std::move(name),
                                            .part = part,
                                            .expected = std::move(expected),
                                            .file_path = std::move(file_path)});
    return true;
}

inline bool add_test_fn(int day, std::string name, std::function<std::string(const std::string&)> fn,
                        std::string expected, std::string input) {
    test_registry()[day].push_back(TestCase{.day = day,
                                            .name = std::move(name),
                                            .expected = std::move(expected),
                                            .input = std::move(input),
                                            .fn = std::move(fn)});
    return true;
}

} // namespace aoc

#define AOC_TEST_CONCAT_IMPL(a, b) a##b
#define AOC_TEST_CONCAT(a, b) AOC_TEST_CONCAT_IMPL(a, b)

// Place at namespace scope, one per test case, each ending with a semicolon.
#define AOC_TEST(DAY, NAME, PART, EXPECTED, INPUT)                                                                     \
    [[maybe_unused]] static const bool AOC_TEST_CONCAT(aoc_test_reg_, __LINE__) =                                      \
        aoc::add_test((DAY), (NAME), (PART), (EXPECTED), (INPUT));

#define AOC_TEST_FILE(DAY, NAME, PART, EXPECTED, PATH)                                                                 \
    [[maybe_unused]] static const bool AOC_TEST_CONCAT(aoc_test_reg_, __LINE__) =                                      \
        aoc::add_test_file((DAY), (NAME), (PART), (EXPECTED), (PATH));

#define AOC_TEST_FN(DAY, NAME, FN, EXPECTED, INPUT)                                                                    \
    [[maybe_unused]] static const bool AOC_TEST_CONCAT(aoc_test_reg_, __LINE__) =                                      \
        aoc::add_test_fn((DAY), (NAME), (FN), (EXPECTED), (INPUT));
