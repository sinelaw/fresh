#!/bin/bash
# Run all codegen: JSON schemas, then fresh.d.ts and the plugin API reference,
# then the web client's wire types, then fresh.d.ts as inty declarations
# (the d.ts reads config-schema.json, so schemas must come first; the inty
# declarations are laid out by inty, https://github.com/sinelaw/inty, which
# `INTY` names)
set -e
cd "$(dirname "$0")/.."

cargo run --no-default-features --features dev-bins,runtime --bin generate_schema config > crates/fresh-editor/plugins/config-schema.json
echo "Generated plugins/config-schema.json"

mkdir -p crates/fresh-editor/plugins/schemas
cargo run --no-default-features --features dev-bins,runtime --bin generate_schema theme > crates/fresh-editor/plugins/schemas/theme.schema.json
echo "Generated plugins/schemas/theme.schema.json"

cargo run --no-default-features --features dev-bins,runtime --bin generate_schema package > crates/fresh-editor/plugins/schemas/package.schema.json
echo "Generated plugins/schemas/package.schema.json"

cargo test -p fresh-plugin-runtime --lib write_fresh_dts_file -- --ignored --quiet
echo "Generated plugins/lib/fresh.d.ts and docs/plugins/api/"

cargo run -q -p fresh-editor --features ts --bin generate_wire_types > crates/fresh-editor/web-client/types/wire.d.js
echo "Generated web-client/types/wire.d.js"

# Only with inty, which lays them out: an unformatted file fails CI. Each is
# written in a temporary folder and copied over the old one (keeping its
# mode), so a failed step leaves the old file.
inty=${INTY:-inty}
if command -v "$inty" >/dev/null; then
  tmp=$(mktemp -d "${TMPDIR:-/tmp}/fresh-inty.XXXXXX")
  trap 'rm -rf "$tmp"' EXIT
  cargo run -q -p fresh-editor --features ts --bin generate_plugin_api_inty > "$tmp/fresh.d.js"
  cargo run -q -p fresh-editor --features ts --bin generate_plugin_api_inty -- \
    --host-subset crates/fresh-editor/web-client/types/editor_api.members > "$tmp/editor_api.d.js"
  "$inty" fmt "$tmp/fresh.d.js" "$tmp/editor_api.d.js"
  cat "$tmp/fresh.d.js" > crates/fresh-editor/plugins/lib/fresh.d.js
  echo "Generated plugins/lib/fresh.d.js"
  cat "$tmp/editor_api.d.js" > crates/fresh-editor/web-client/types/editor_api.d.js
  echo "Generated web-client/types/editor_api.d.js"
else
  echo "warning: inty not found, so plugins/lib/fresh.d.js and web-client/types/editor_api.d.js were not regenerated." >&2
  echo "  Install it (the revision .github/workflows/ci.yml pins), or set INTY." >&2
fi
