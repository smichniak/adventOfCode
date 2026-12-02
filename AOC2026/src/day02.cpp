// Advent of Code 2026 - Day 02
// https://adventofcode.com/2026/day/2
//
// - parse() turns the raw input text into whatever structure you need.
// - part1() / part2() return the answer (any number type or a string).
// - If part 2 parses the input differently, add a parse2() method.

#include "aoc/day.h"
#include "aoc/tests.h"
#include "aoc/utils.h"

#include <cstdint>
#include <string>
#include <unordered_map>
using namespace aoc;

namespace {

struct Day02 : Day<Day02> {
    static constexpr int DAY = 02;

    static constexpr int MODULO = 6;

    using Input = std::string_view;

    Input parse(const std::string& text) const { return trim(text); }

    std::string part1(const Input& input) const {
        std::unordered_map<char, int> color_indices = {{'r', 0}, {'o', 1}, {'y', 2}, {'g', 3}, {'b', 4}, {'v', 5}};

        int distance = 0;
        int current_index = 0;
        for (char const& c : input) {
            int travel = (color_indices[c] - current_index % MODULO) % MODULO;
            if (travel <= 0) {
                travel += MODULO;
            }
            distance += travel;
            current_index += travel;
        }

        return to_display(distance);
    }

    std::string part2(const Input& input) const {
        std::unordered_map<char, std::int64_t> counts;
        for (char const& c : input) {
            counts[c] += 1;
        }

        auto color_order = std::string("rvbgyo");
        auto new_input = std::string("");
        for (char const& color : color_order) {
            new_input += std::string(counts[color], color);
        }

        return part1(new_input);
    }
};

AOC_TEST(02, "part1-example1", 1, "16", R"(obbvb)");
AOC_TEST(02, "part1-example2", 1, "11", R"(roygbv)");
AOC_TEST(02, "part1-example3", 1, "30", R"(vbgyor)");
AOC_TEST(02, "part1-example4", 1, "35", R"(vvvvvv)");

AOC_TEST(02, "part2-example", 2, "32", R"(rybryb)");
AOC_TEST(02, "part2-example", 2, "33", R"(vrvbvg)");
AOC_TEST(02, "part2-example", 2, "55", R"(groovyyoyo)");
AOC_TEST(02, "part2-example", 2, "103", R"(roygbvroygbvroygbv)");

} // namespace

REGISTER_DAY(02, Day02)
