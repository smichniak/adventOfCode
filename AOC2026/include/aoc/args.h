#pragma once

#include <optional>
#include <string>

namespace aoc {

enum class Command {
    Help,
    Run,    // aoc <day> [part]
    RunAll, // aoc all [--time]
    Test,   // aoc test [day]
    New,    // aoc new <day> [--overwrite]
};

struct Options {
    Command command = Command::Help;
    int day = 0;  // 0 = all days / unset
    int part = 0; // 0 = both parts
    bool show_time = false;
    bool overwrite = false;
};

void print_usage();

// Parses CLI arguments. Returns nullopt on a usage error (the message has
// already been printed to stderr).
std::optional<Options> parse_args(int argc, char** argv);

} // namespace aoc
