#!/bin/bash
# TypeScript type checker for Fresh plugins
# Usage: ./check-types.sh [files...]
#
# With no files, checks every TypeScript file in the plugins directory —
# plugins, their modules (orchestrator/, workboard/, …), lib/ and examples/
# through `tsconfig.json`, and the unit tests through `tests/tsconfig.json`.
# Both configs include their files by glob, so a new file is checked without
# being listed anywhere. Each file is its own module (`moduleDetection:
# force`), as each plugin runs in its own global scope at runtime, so names
# like `editor` don't conflict.
#
# With files, checks just those, one at a time.

SCRIPT_DIR="$(cd "$(dirname "${BASH_SOURCE[0]}")" && pwd)"
cd "$SCRIPT_DIR"

TSC=(npx -p typescript tsc)
command -v tsc >/dev/null && TSC=(tsc)

if [ $# -eq 0 ]; then
  echo "Checking TypeScript types: plugins (tsconfig.json), then tests (tests/tsconfig.json)..."
  ERRORS=0
  "${TSC[@]}" -p tsconfig.json || ERRORS=$((ERRORS + 1))
  "${TSC[@]}" -p tests/tsconfig.json || ERRORS=$((ERRORS + 1))
  if [ $ERRORS -eq 0 ]; then
    echo "All type checks passed!"
    exit 0
  fi
  echo ""
  echo "$ERRORS project(s) had type errors"
  exit 1
fi

echo "Checking TypeScript types for $# files..."

ERRORS=0
for file in "$@"; do
  if ! "${TSC[@]}" \
    --noEmit \
    --strict \
    --target esnext \
    --module esnext \
    --moduleResolution bundler \
    --lib esnext,dom \
    --skipLibCheck \
    --allowImportingTsExtensions \
    --ignoreConfig \
    --ignoreDeprecations 6.0 \
    "$file" 2>&1; then
    ERRORS=$((ERRORS + 1))
  fi
done

if [ $ERRORS -eq 0 ]; then
  echo "All type checks passed!"
else
  echo ""
  echo "$ERRORS file(s) had type errors"
  exit 1
fi
