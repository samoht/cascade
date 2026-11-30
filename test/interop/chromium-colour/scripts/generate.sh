#!/usr/bin/env bash
# Refresh traces/wide-gamut.tsv: the bytes headless Chromium paints for
# wide-gamut color() and color-mix() spellings. Reads CHROME, or takes the
# newest chromium-headless-shell in the playwright cache.
set -euo pipefail

script_dir="$(cd "$(dirname "$0")" && pwd)"
trace_dir="$(cd "${1:-$script_dir/../traces}" && pwd)"

chrome="${CHROME:-}"
if [ -z "$chrome" ]; then
  for cache in "$HOME/Library/Caches/ms-playwright" "$HOME/.cache/ms-playwright"; do
    found="$(ls -d "$cache"/chromium_headless_shell-*/*/chrome-headless-shell 2>/dev/null | sort -V | tail -1 || true)"
    if [ -n "$found" ]; then chrome="$found"; fi
  done
fi
[ -n "$chrome" ] || { echo "no headless Chromium: set CHROME" >&2; exit 1; }
command -v node >/dev/null || { echo "node not on PATH" >&2; exit 1; }

node "$script_dir/generate.js" "$chrome" "$trace_dir/wide-gamut.tsv"
