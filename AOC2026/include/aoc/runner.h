#pragma once

#include "aoc/day.h"
#include "aoc/tests.h"
#include "aoc/utils.h"

#include <algorithm>
#include <cctype>
#include <chrono>
#include <filesystem>
#include <format>
#include <fstream>
#include <print>
#include <stdexcept>
#include <string>
#include <utility>
#include <vector>

// Project root is injected by CMake so the binary can be run from anywhere.
#ifndef AOC_ROOT
#define AOC_ROOT "."
#endif

namespace aoc {

inline std::string project_root() { return AOC_ROOT; }

inline std::string day_str(int day) { return std::format("{:02}", day); }

inline std::string input_path(int day) { return project_root() + "/input/day" + day_str(day) + ".in"; }

// Loads the real input for a day. Trailing newlines that the puzzle export
// adds are stripped; everything else is kept verbatim.
inline std::string load_input(int day) {
    const std::string path = input_path(day);
    if (!std::filesystem::exists(path)) {
        throw std::runtime_error("input file not found: " + path + "\nFetch it with: scripts/fetch_input.sh " +
                                 std::to_string(day) + " (needs AOC_SESSION env var), or paste it manually");
    }
    std::string text = read_file(path);
    while (!text.empty() && (text.back() == '\n' || text.back() == '\r'))
        text.pop_back();
    return text;
}

// ---------------------------------------------------------------------------
// Timing
// ---------------------------------------------------------------------------

struct TimedResult {
    std::string answer;
    int64_t nanos = 0;
};

inline std::string humanize_time(int64_t ns) {
    if (ns < 1'000)
        return std::format("{} ns", ns);
    if (ns < 1'000'000)
        return std::format("{:.1f} µs", static_cast<double>(ns) / 1e3);
    if (ns < 1'000'000'000)
        return std::format("{:.1f} ms", static_cast<double>(ns) / 1e6);
    return std::format("{:.2f} s", static_cast<double>(ns) / 1e9);
}

inline TimedResult time_part(const DayBase& day, int part, const std::string& text) {
    const auto start = std::chrono::steady_clock::now();
    std::string answer = day.run_part(part, text);
    const auto nanos =
        std::chrono::duration_cast<std::chrono::nanoseconds>(std::chrono::steady_clock::now() - start).count();
    return {std::move(answer), nanos};
}

inline void print_part(int day, int part, const TimedResult& result, bool show_time) {
    if (show_time) {
        std::print("Day: {:02}\tPart: {}\tSolution: {}\tTime: {}\n", day, part, result.answer,
                   humanize_time(result.nanos));
    } else {
        std::print("Day: {:02}\tPart: {}\tSolution: {}\n", day, part, result.answer);
    }
}

// ---------------------------------------------------------------------------
// Running
// ---------------------------------------------------------------------------

inline int run_day(int day, int part, bool show_time) {
    const auto it = day_registry().find(day);
    if (it == day_registry().end()) {
        std::println(stderr, "Day {:02} is not registered (no src/day{}.cpp?)", day, day_str(day));
        return 1;
    }
    const std::string text = load_input(day);
    const std::unique_ptr<DayBase> runner = it->second();
    for (const int p : {1, 2}) {
        if (part != 0 && p != part)
            continue;
        print_part(day, p, time_part(*runner, p, text), show_time);
    }
    return 0;
}

inline int run_all(bool show_time) {
    for (const auto& [day, factory] : day_registry()) {
        if (!std::filesystem::exists(input_path(day))) {
            std::println("Day: {:02}\tskipped (no input file yet)", day);
            continue;
        }
        run_day(day, 0, show_time);
        std::println();
    }
    return 0;
}

// ---------------------------------------------------------------------------
// Tests
// ---------------------------------------------------------------------------

inline std::string escape(std::string_view s) {
    std::string out;
    out.reserve(s.size());
    for (const char c : s) {
        switch (c) {
            case '\n':
                out += "\\n";
                break;
            case '\r':
                out += "\\r";
                break;
            case '\t':
                out += "\\t";
                break;
            default:
                out += c;
        }
    }
    return out;
}

// Runs the example tests for one day (day > 0) or all days (day == 0).
// Returns 1 if any test failed, 0 otherwise.
inline int run_tests(int day_filter) {
    int total = 0;
    int passed = 0;

    for (const auto& [day, cases] : test_registry()) {
        if (day_filter != 0 && day != day_filter)
            continue;

        std::unique_ptr<DayBase> runner_holder;
        const DayBase* runner = nullptr;
        const auto it = day_registry().find(day);
        if (it != day_registry().end()) {
            runner_holder = it->second();
            runner = runner_holder.get();
        }

        for (const TestCase& tc : cases) {
            ++total;
            try {
                std::string text;
                if (!tc.file_path.empty()) {
                    text = read_file(project_root() + "/" + tc.file_path);
                } else {
                    text = tc.input;
                }
                // Pasted examples are messy: normalize line endings and strip
                // trailing whitespace. Parsing of real inputs is untouched.
                text = normalize_eol(std::move(text));
                while (!text.empty() && std::isspace(static_cast<unsigned char>(text.back()))) {
                    text.pop_back();
                }

                std::string got;
                if (tc.part > 0) {
                    if (runner == nullptr) {
                        throw std::runtime_error("day has no solution registered, cannot run parts");
                    }
                    got = runner->run_part(tc.part, text);
                } else {
                    got = tc.fn(text);
                }

                if (got == tc.expected) {
                    ++passed;
                    std::println("[PASS] day {:02}  {}", day, tc.name);
                } else {
                    std::println("[FAIL] day {:02}  {}", day, tc.name);
                    std::println("       expected: \"{}\"", escape(tc.expected));
                    std::println("       got:      \"{}\"", escape(got));
                }
            } catch (const std::exception& e) {
                std::println("[FAIL] day {:02}  {} (threw: {})", day, tc.name, e.what());
            }
        }
    }

    if (total == 0) {
        if (day_filter != 0) {
            std::println("No tests registered for day {:02}.", day_filter);
        } else {
            std::println("No tests registered yet.");
        }
        return 0;
    }

    std::println("Tests: {}/{} passed", passed, total);
    return passed == total ? 0 : 1;
}

// ---------------------------------------------------------------------------
// Scaffolding (`aoc new N`)
// ---------------------------------------------------------------------------

inline int new_day(int day, bool overwrite) {
    const std::string pad = day_str(day);
    const std::string src_path = project_root() + "/src/day" + pad + ".cpp";

    if (std::filesystem::exists(src_path) && !overwrite) {
        std::println(stderr, "{} already exists (use --overwrite to replace it)", src_path);
        return 1;
    }

    const std::string template_path = project_root() + "/src/day_template.tmp";
    std::string content = read_file(template_path);
    content = replace_all(std::move(content), "X", pad);

    std::ofstream out(src_path);
    if (!out)
        throw std::runtime_error("cannot write " + src_path);
    out << content;
    out.close();
    std::println("Created {}", src_path);

    const std::string in_path = input_path(day);
    if (!std::filesystem::exists(in_path)) {
        std::ofstream(in_path).close();
        std::println("Created {}", in_path);
    } else {
        std::println("Kept existing {}", in_path);
    }

    std::println("\nNext steps:");
    std::println("  1. scripts/fetch_input.sh {}   (needs AOC_SESSION) or paste the input manually", day);
    std::println("  2. paste the puzzle examples into AOC_TESTS in src/day{}.cpp", pad);
    std::println("  3. cmake --build build && ./build/aoc {}", day);
    return 0;
}

} // namespace aoc
