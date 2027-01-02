#!/usr/bin/env bash
# Fail if a packaged crate is too big for crates.io.
# Usage: check-crate-sizes.sh <dir of .crate files>
set -euo pipefail

# crates.io refuses uploads over 10 MiB (10485760 bytes), and an upload also
# carries the crate's metadata, so stop a little short of that.
limit=10000000

shopt -s nullglob
crates=("$1"/*.crate)
[ "${#crates[@]}" -gt 0 ] || { echo "::error::no .crate files in $1"; exit 1; }

status=0
for crate in "${crates[@]}"; do
  size=$(wc -c < "$crate")
  printf '%9d  %s\n' "$size" "$(basename "$crate")"
  if [ "$size" -gt "$limit" ]; then
    echo "::error::$(basename "$crate") is $size bytes, over $limit. Leave files out with 'exclude' in its Cargo.toml."
    status=1
  fi
done
exit "$status"
