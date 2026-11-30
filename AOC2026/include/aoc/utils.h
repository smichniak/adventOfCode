#pragma once

#include <cstdint>
#include <stdexcept>
#include <string>
#include <string_view>
#include <vector>

namespace aoc {

// Reads an entire file into a string. Throws std::runtime_error on failure.
std::string read_file(const std::string& path);

// Splits `s` on every occurrence of `delim`. Empty pieces are kept
// (split("a\n\nb", "\n") -> {"a", "", "b"}), matching std::string_view
// semantics rather than awk-style dropping.
std::vector<std::string> split(std::string_view s, std::string_view delim);

// Splits on '\n', stripping a trailing '\r' from each line (CRLF safe).
// Empty lines are preserved - they often matter (blank-line separated groups).
std::vector<std::string> lines(std::string_view s);

// Whitespace-only view helpers.
std::string_view trim(std::string_view s);
std::string_view ltrim(std::string_view s);
std::string_view rtrim(std::string_view s);

// Returns a copy of `s` with all occurrences of `from` replaced by `to`.
std::string replace_all(std::string s, std::string_view from, std::string_view to);

// Converts "\r\n" line endings to "\n".
std::string normalize_eol(std::string s);

// Strict integer parsing via std::from_chars; throws on anything unparsable.
int64_t to_int(std::string_view s);

// Maps to_int over a list of string tokens.
std::vector<int64_t> to_ints(const std::vector<std::string>& tokens);

// Extracts all (optionally signed) integers from free-form text,
// e.g. "x=-12, y=3" -> {-12, 3}.
std::vector<int64_t> extract_ints(std::string_view s);

} // namespace aoc
