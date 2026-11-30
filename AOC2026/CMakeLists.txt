cmake_minimum_required(VERSION 3.28)
project(aoc2026 LANGUAGES CXX)

set(CMAKE_CXX_STANDARD 23)
set(CMAKE_CXX_STANDARD_REQUIRED ON)
set(CMAKE_CXX_EXTENSIONS OFF)

if(NOT CMAKE_BUILD_TYPE)
  set(CMAKE_BUILD_TYPE Release)
endif()

add_compile_options(-Wall -Wextra)

# One translation unit per day keeps incremental builds fast. New days
# scaffolded with `aoc new N` are picked up automatically.
file(GLOB AOC_DAY_SOURCES CONFIGURE_DEPENDS ${CMAKE_CURRENT_SOURCE_DIR}/src/day*.cpp)

add_executable(aoc
  src/main.cpp
  src/utils.cpp
  ${AOC_DAY_SOURCES}
)

target_include_directories(aoc PRIVATE ${CMAKE_CURRENT_SOURCE_DIR}/include)
target_compile_features(aoc PRIVATE cxx_std_23)
# Lets the binary find inputs/templates no matter where it is run from.
target_compile_definitions(aoc PRIVATE AOC_ROOT="${CMAKE_CURRENT_SOURCE_DIR}")

# Example tests as a real test suite: ctest --test-dir build --output-on-failure
enable_testing()
foreach(day_src ${AOC_DAY_SOURCES})
  string(REGEX MATCH "day([0-9]+)\\.cpp" _day_match "${day_src}")
  if(_day_match)
    set(_day_num ${CMAKE_MATCH_1})
    add_test(NAME day${_day_num} COMMAND $<TARGET_FILE:aoc> test ${_day_num})
  endif()
endforeach()
