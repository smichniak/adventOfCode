// Advent of Code 2026 - Day 03
// https://adventofcode.com/2026/day/3
//
// - parse() turns the raw input text into whatever structure you need.
// - part1() / part2() return the answer (any number type or a string).
// - If part 2 parses the input differently, add a parse2() method.

#include "aoc/day.h"
#include "aoc/tests.h"
#include "aoc/utils.h"

#include <algorithm>
#include <cstddef>
#include <string>
#include <utility>
#include <vector>

using namespace aoc;

namespace {

struct Day03 : Day<Day03> {
    static constexpr int DAY = 03;

    static constexpr char TREE = '#';

    using Input = std::vector<std::string>;

    Input parse(const std::string& text) const { return lines(text); }

    std::string part1(const Input& input) const {
        size_t m = input.size();
        size_t n = input[0].length();

        size_t max_square_size = std::max(m, n) - 1;

        size_t squares = 0;
        for (size_t size = 1; size <= max_square_size; ++size) {
            for (size_t y = 0; y + size < m; ++y) {
                for (size_t x = 0; x + size < n; ++x) {
                    squares += input[y][x] == TREE && input[y + size][x] == TREE && input[y][x + size] == TREE &&
                               input[y + size][x + size] == TREE;
                }
            }
        }

        return to_display(squares);
    }

    std::string part2(const Input& input) const {
        std::vector<std::pair<int, int>> trees;
        int m = input.size();
        int n = input[0].length();

        for (int y = 0; y < m; ++y) {
            for (int x = 0; x < n; ++x) {
                if (input[y][x] == TREE) {
                    trees.emplace_back(std::pair(y, x));
                }
            }
        }

        size_t squares = 0;
        for (auto first = trees.begin(); first != trees.end(); ++first) {
            for (auto second = first + 1; second != trees.end(); ++second) {
                auto [y1, x1] = *first;
                auto [y2, x2] = *second;

                int dy = y2 - y1;
                int dx = x2 - x1;

                if ((dx + dy) % 2 != 0) {
                    continue;
                }

                int y3 = y1 + (dy + dx) / 2;
                int x3 = x1 + (dx - dy) / 2;

                int y4 = y1 + (dy - dx) / 2;
                int x4 = x1 + (dx + dy) / 2;

                bool in_bounds = 0 <= y3 && y3 < m && 0 <= x3 && x3 < n && 0 <= y4 && y4 < m && 0 <= x4 && x4 < n;

                squares += in_bounds && input[y3][x3] == TREE && input[y4][x4] == TREE;
            }
        }

        return to_display(squares / 2);
    }
};

AOC_TEST(03, "part1-example1", 1, "5",
         R"(#.#.#
.....
#.#.#
.....
#.#.#
)");

AOC_TEST(03, "part1-example2", 1, "1",
         R"(.#..#
.....
.....
.#..#
.....
)");

AOC_TEST(03, "part1-example3", 1, "30",
         R"(#####
#####
#####
#####
#####
)");

AOC_TEST(03, "part1-example4", 1, "1",
         R"(##
##
)");

AOC_TEST(03, "part2-example1", 2, "196",
         R"(#######
#######
#######
#######
#######
#######
#######
)");

AOC_TEST(03, "part2-example2", 2, "5",
         R"(#.###
.##.#
##.##
.#.#.
.##.#
)");

AOC_TEST(03, "part2-example3", 2, "1",
         R"(..#..
.....
#...#
.....
..#..
)");

AOC_TEST(03, "part2-example4", 2, "6",
         R"(..#....
....#..
.#....#
...#...
#....#.
..#....
....#..
)");

} // namespace

REGISTER_DAY(03, Day03)
