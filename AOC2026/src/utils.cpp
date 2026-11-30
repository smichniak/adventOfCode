#include "aoc/utils.h"

#include <algorithm>
#include <charconv>
#include <fstream>
#include <sstream>

namespace aoc {

std::string read_file(const std::string& path) {
    std::ifstream in(path, std::ios::binary);
    if (!in)
        throw std::runtime_error("cannot open file: " + path);
    std::ostringstream ss;
    ss << in.rdbuf();
    return ss.str();
}

std::vector<std::string> split(std::string_view s, std::string_view delim) {
    std::vector<std::string> out;
    if (delim.empty()) {
        out.emplace_back(s);
        return out;
    }
    size_t pos = 0;
    while (true) {
        const size_t next = s.find(delim, pos);
        out.emplace_back(s.substr(pos, next == std::string_view::npos ? next : next - pos));
        if (next == std::string_view::npos)
            break;
        pos = next + delim.size();
    }
    return out;
}

std::vector<std::string> lines(std::string_view s) {
    std::vector<std::string> out = split(s, "\n");
    for (std::string& line : out) {
        if (!line.empty() && line.back() == '\r')
            line.pop_back();
    }
    return out;
}

std::string_view ltrim(std::string_view s) {
    const auto it = std::find_if(s.begin(), s.end(), [](unsigned char c) { return std::isspace(c) == 0; });
    s.remove_prefix(static_cast<size_t>(it - s.begin()));
    return s;
}

std::string_view rtrim(std::string_view s) {
    const auto it = std::find_if(s.rbegin(), s.rend(), [](unsigned char c) { return std::isspace(c) == 0; });
    s.remove_suffix(static_cast<size_t>(it.base() - s.end()));
    return s;
}

std::string_view trim(std::string_view s) { return rtrim(ltrim(s)); }

std::string replace_all(std::string s, std::string_view from, std::string_view to) {
    if (from.empty())
        return s;
    size_t pos = 0;
    while ((pos = s.find(from, pos)) != std::string::npos) {
        s.replace(pos, from.size(), to);
        pos += to.size();
    }
    return s;
}

std::string normalize_eol(std::string s) { return replace_all(std::move(s), "\r\n", "\n"); }

int64_t to_int(std::string_view s) {
    int64_t value = 0;
    const char* first = s.data();
    const char* last = s.data() + s.size();
    const auto [ptr, ec] = std::from_chars(first, last, value);
    if (ec != std::errc{} || ptr != last) {
        throw std::invalid_argument("not an integer: \"" + std::string(s) + "\"");
    }
    return value;
}

std::vector<int64_t> to_ints(const std::vector<std::string>& tokens) {
    std::vector<int64_t> out;
    out.reserve(tokens.size());
    for (const std::string& token : tokens)
        out.push_back(to_int(trim(token)));
    return out;
}

std::vector<int64_t> extract_ints(std::string_view s) {
    std::vector<int64_t> out;
    size_t i = 0;
    while (i < s.size()) {
        if (std::isdigit(static_cast<unsigned char>(s[i])) ||
            (s[i] == '-' && i + 1 < s.size() && std::isdigit(static_cast<unsigned char>(s[i + 1])))) {
            const size_t start = i;
            if (s[i] == '-')
                ++i;
            while (i < s.size() && std::isdigit(static_cast<unsigned char>(s[i])))
                ++i;
            out.push_back(to_int(s.substr(start, i - start)));
        } else {
            ++i;
        }
    }
    return out;
}

} // namespace aoc
