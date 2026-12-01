// Advent of Code 2026 - Day 01
// https://adventofcode.com/2026/day/1
//
// - parse() turns the raw input text into whatever structure you need.
// - part1() / part2() return the answer (any number type or a string).
// - If part 2 parses the input differently, add a parse2() method.

#include "aoc/day.h"
#include "aoc/tests.h"
#include "aoc/utils.h"

#include <algorithm>
#include <iterator>
#include <string>
#include <unordered_map>
#include <vector>

using namespace aoc;

namespace {

struct Day01 : Day<Day01> {
    static constexpr int DAY = 01;

    using Input = std::vector<std::int64_t>;
    using FreqIdVec = std::vector<std::pair<std::int64_t, std::int64_t>>;

    Input parse(const std::string& text) const { return to_ints(lines(text)); }

    FreqIdVec sorted_freq_id(const Input& input) const {
        std::unordered_map<std::int64_t, std::int64_t> freq_by_id;
        for (const auto& x : input) {
            freq_by_id[x]++;
        }
        FreqIdVec id_by_freq;
        for (const auto& [id, freq] : freq_by_id) {
            id_by_freq.push_back({freq, id});
        }
        std::ranges::sort(id_by_freq);
        return id_by_freq;
    }

    std::string part1(const Input& input) const {
        FreqIdVec freq_id = sorted_freq_id(input);
        auto last = freq_id.rbegin();
        std::int64_t id1 = last->second;
        std::int64_t id2 = std::next(last)->second;
        std::int64_t id3 = std::next(std::next(last))->second;

        return to_display(id1 * id2 * id3);
    }

    std::string part2(const Input& input) const {
        FreqIdVec freq_id = sorted_freq_id(input);
        auto first = freq_id.begin();
        std::int64_t id1 = first->second;
        std::int64_t id2 = std::next(first)->second;
        std::int64_t id3 = std::next(std::next(first))->second;

        return to_display(id1 * id2 * id3);
    }
};

AOC_TEST(01, "part1-example", 1, "186276", R"(57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76)");

AOC_TEST(01, "part2-example", 2, "193050",
         R"(57
57
55
57
76
78
57
45
43
78
43
76
43
78
57
45
57
76
43
43
76)");

} // namespace

REGISTER_DAY(01, Day01)
