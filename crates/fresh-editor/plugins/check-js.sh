#!/bin/sh
# Type-check the built-in plugins written in annotated JavaScript with inty
# (https://github.com/sinelaw/inty; CI installs the revision
# .github/workflows/web-client.yml pins), against the plugin API's inty
# declarations, lib/fresh.d.js. That file is generated from lib/fresh.d.ts:
#   cargo run -p fresh-editor --features ts --bin generate_plugin_api_inty -- \
#     getEditor registerHandler editor.setStatus ... > lib/fresh.d.js
# (the API names the plugins use). `INTY` names the binary.
# See docs/internal/shared-plugin-code-design.md.
set -e
here=$(cd "$(dirname "$0")" && pwd)
inty=${INTY:-inty}
cd "$here"
"$inty" fmt --check lib/fresh.d.js diff_nav.js
for f in diff_nav.js; do
  "$inty" --lib lib/fresh.d.js "$f" > /dev/null
done
echo "inty: plugins checked"
