#pragma once

#include <concepts>
#include <format>
#include <functional>
#include <map>
#include <memory>
#include <stdexcept>
#include <string>
#include <type_traits>
#include <utility>

namespace aoc {

// ---------------------------------------------------------------------------
// Result formatting
// ---------------------------------------------------------------------------
// Converts a part's answer to its printable form. Part functions may return
// any integral / floating point type, std::string, const char* or anything
// else convertible to std::string. Custom structs must be stringified by the
// day itself (return a std::string from part1/part2).

inline std::string to_display(std::string s) { return s; }
inline std::string to_display(const char* s) { return s; }

template <typename T>
    requires(std::integral<T> && !std::same_as<T, char>) || std::floating_point<T>
std::string to_display(T value) {
    if constexpr (std::floating_point<T>) {
        return std::format("{}", value);
    } else {
        return std::to_string(value);
    }
}

// Generic fallback: anything implicitly convertible to std::string
// (e.g. std::string_view).
template <typename T>
    requires(!std::integral<T> && !std::floating_point<T> && !std::same_as<T, std::string> &&
             !std::same_as<T, const char*> && std::convertible_to<const T&, std::string>)
std::string to_display(const T& value) {
    return std::string(value);
}

// ---------------------------------------------------------------------------
// Day interface
// ---------------------------------------------------------------------------
// Derive from aoc::Day<YourDay> (CRTP) and provide:
//
//   struct Day12 : aoc::Day<Day12> {
//       static constexpr int DAY = 12;
//       using Input = std::vector<std::string>;
//       Input parse(const std::string& text) const;   // raw input -> Input
//       std::string part1(const Input& input) const;  // or any displayable type
//       std::string part2(const Input& input) const;
//       // optional: Input parse2(const std::string& text) const;
//   };
//   REGISTER_DAY(12, Day12)
//
// If the day does not define parse2, part 2 reuses parse.
class DayBase {
  public:
    virtual ~DayBase() = default;
    virtual int day() const = 0;
    // Runs one part (1 or 2) on the raw input text and returns the answer
    // in its printable form.
    virtual std::string run_part(int part, const std::string& text) const = 0;
};

template <typename Derived>
concept has_parse2 = requires(const Derived& d, const std::string& s) {
    { d.parse2(s) };
};

template <typename Derived> class Day : public DayBase {
  public:
    int day() const override { return Derived::DAY; }

    std::string run_part(int part, const std::string& text) const override {
        const auto& self = static_cast<const Derived&>(*this);
        switch (part) {
            case 1:
                return to_display(self.part1(self.parse(text)));
            case 2:
                if constexpr (has_parse2<Derived>) {
                    return to_display(self.part2(self.parse2(text)));
                } else {
                    return to_display(self.part2(self.parse(text)));
                }
            default:
                throw std::invalid_argument("part must be 1 or 2");
        }
    }
};

// ---------------------------------------------------------------------------
// Day registry (self-registration, no manual list to maintain)
// ---------------------------------------------------------------------------

using DayFactory = std::function<std::unique_ptr<DayBase>()>;

inline std::map<int, DayFactory>& day_registry() {
    static std::map<int, DayFactory> registry;
    return registry;
}

template <typename Derived> struct DayRegistrar {
    explicit DayRegistrar(int day_num) {
        day_registry().emplace(day_num, [] { return std::make_unique<Derived>(); });
    }
};

} // namespace aoc

#define REGISTER_DAY(DAY_NUM, CLASS)                                                                                   \
    static_assert(CLASS::DAY == (DAY_NUM), "DAY constant must match the registered day number");                       \
    static const aoc::DayRegistrar<CLASS> aoc_day_registrar_##CLASS{(DAY_NUM)};
