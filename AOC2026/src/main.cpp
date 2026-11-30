#include "aoc/args.h"
#include "aoc/runner.h"

#include <charconv>
#include <print>
#include <string>
#include <string_view>

using namespace std::string_view_literals;

namespace {

void print_usage() {
    std::print("Usage:\n"
               "  aoc <day> [part]   run a day (part 1 or 2; default: both)\n"
               "  aoc all [--time]   run every day that has an input file\n"
               "  aoc test [day]     run example-based tests (all days if omitted)\n"
               "  aoc new <day> [--overwrite]\n"
               "                     scaffold src/dayNN.cpp and input/dayNN.in\n"
               "\n"
               "Options:\n"
               "  -h, --help         show this help\n"
               "  --time             show per-part timings with `aoc all`\n"
               "  --overwrite        let `aoc new` replace an existing day file\n");
}

std::optional<aoc::Options> parse_args(int argc, char** argv) {
    const auto fail = [](const std::string& msg) -> std::optional<aoc::Options> {
        std::println(stderr, "Error: {}", msg);
        print_usage();
        return std::nullopt;
    };

    const auto parse_int = [](std::string_view s, int& out) -> bool {
        if (s.empty())
            return false;
        int value = 0;
        const auto [ptr, ec] = std::from_chars(s.data(), s.data() + s.size(), value);
        if (ec != std::errc{} || ptr != s.data() + s.size())
            return false;
        out = value;
        return true;
    };

    aoc::Options opts;

    if (argc < 2) {
        return opts; // main prints the usage for Command::Help
    }

    const std::string_view cmd = argv[1];

    if (cmd == "-h" || cmd == "--help")
        return opts;

    if (cmd == "all") {
        for (int i = 2; i < argc; ++i) {
            if (argv[i] == "--time"sv) {
                opts.show_time = true;
            } else {
                return fail("unexpected argument for `all`: " + std::string(argv[i]));
            }
        }
        opts.command = aoc::Command::RunAll;
        return opts;
    }

    if (cmd == "test") {
        opts.command = aoc::Command::Test;
        if (argc > 2) {
            if (argv[2] == "all"sv)
                return opts;
            if (!parse_int(argv[2], opts.day))
                return fail("invalid day: " + std::string(argv[2]));
        }
        if (argc > 3)
            return fail("unexpected argument for `test`");
        return opts;
    }

    if (cmd == "new") {
        opts.command = aoc::Command::New;
        if (argc < 3)
            return fail("`aoc new` requires a day number, e.g. `aoc new 3`");
        if (!parse_int(argv[2], opts.day))
            return fail("invalid day: " + std::string(argv[2]));
        if (opts.day < 1 || opts.day > 12)
            return fail("day must be between 1 and 12");
        for (int i = 3; i < argc; ++i) {
            if (argv[i] == "--overwrite"sv) {
                opts.overwrite = true;
            } else {
                return fail("unexpected argument for `new`: " + std::string(argv[i]));
            }
        }
        return opts;
    }

    // aoc <day> [part]
    int day = 0;
    if (!parse_int(cmd, day))
        return fail("unknown command: " + std::string(cmd));
    if (day < 1 || day > 12)
        return fail("day must be between 1 and 12");
    opts.day = day;
    opts.command = aoc::Command::Run;

    if (argc == 3) {
        int part = 0;
        if (!parse_int(argv[2], part) || (part != 1 && part != 2)) {
            return fail("part must be 1 or 2");
        }
        opts.part = part;
    } else if (argc > 3) {
        return fail("unexpected argument: " + std::string(argv[3]));
    }

    return opts;
}

} // namespace

int main(int argc, char** argv) {
    const std::optional<aoc::Options> opts = parse_args(argc, argv);
    if (!opts)
        return 2;

    try {
        switch (opts->command) {
            case aoc::Command::Help:
                print_usage();
                return 0;
            case aoc::Command::Run:
                return aoc::run_day(opts->day, opts->part, /*show_time=*/true);
            case aoc::Command::RunAll:
                return aoc::run_all(opts->show_time);
            case aoc::Command::Test:
                return aoc::run_tests(opts->day);
            case aoc::Command::New:
                return aoc::new_day(opts->day, opts->overwrite);
        }
    } catch (const std::exception& e) {
        std::println(stderr, "Error: {}", e.what());
        return 1;
    }
    return 0;
}
