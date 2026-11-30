#!/usr/bin/env bash
# Fetches the input for a day from adventofcode.com into input/dayNN.in.
#
# Usage: scripts/fetch_input.sh <day> [--force]
#
# Requires your adventofcode.com session cookie in the AOC_SESSION env var
# (browser devtools -> Cookies -> adventofcode.com -> "session"). The cookie
# is a login credential: never commit it or share it.
#
# Please be nice to the AoC servers: run this manually per day, never in a
# loop, and keep the custom User-Agent intact (it lets Eric identify you).

set -euo pipefail

usage() {
    echo "usage: $0 <day> [--force]" >&2
    exit 2
}

[ $# -ge 1 ] || usage
DAY="$1"
shift || true
FORCE=0
[ "${1:-}" = "--force" ] && FORCE=1

case "$DAY" in
'' | *[!0-9]*) usage ;;
esac
[ "$DAY" -ge 1 ] && [ "$DAY" -le 25 ] || usage

YEAR=2026
PAD="$(printf '%02d' "$DAY")"
ROOT="$(cd "$(dirname "$0")/.." && pwd)"
OUT="$ROOT/input/day${PAD}.in"

if [ -s "$OUT" ] && [ "$FORCE" -ne 1 ]; then
    echo "$OUT already exists and is non-empty (use --force to overwrite)" >&2
    exit 1
fi

if [ -z "${AOC_SESSION:-}" ]; then
    echo "AOC_SESSION env var is not set." >&2
    echo "Copy your adventofcode.com session cookie value and run:" >&2
    echo "  AOC_SESSION=<cookie> scripts/fetch_input.sh $DAY" >&2
    exit 1
fi

URL="https://adventofcode.com/${YEAR}/day/${DAY}/input"
TMP="${OUT}.tmp"

curl -fsSL --retry 3 --retry-delay 2 \
    -H "Cookie: session=${AOC_SESSION}" \
    -H "User-Agent: aoc-2026-cpp https://github.com/smichniak/adventOfCode by smichniak" \
    "$URL" -o "$TMP"

# A bad/expired cookie returns an HTML error page with HTTP 200.
if grep -q -e "Please log in" -e "Puzzle inputs differ by user" "$TMP"; then
    echo "Got an error page instead of the input (bad or expired AOC_SESSION?)" >&2
    rm -f "$TMP"
    exit 1
fi

mkdir -p "$ROOT/input"
mv "$TMP" "$OUT"
echo "Saved $URL -> $OUT ($(wc -c <"$OUT" | tr -d ' ') bytes)"
