#!/bin/sh
# Type-check the web client (every module under app/js, app/plugins and
# app/tree, the UI library; the vendored xterm.js is declared, not checked)
# against the editor's plugin API (../plugins/lib/fresh.d.js, generated
# from fresh.d.ts; it also declares `Json`), the server's replies
# (types/wire.d.js), the client's own types (types/fresh.d.js), and the
# plugin API as this client implements it (types/editor_api.d.js, generated
# from types/editor_api.members: what `editorFor`'s object is checked
# against)
# with inty:
# https://github.com/sinelaw/inty. `INTY` names the binary (default: `inty`
# on the PATH). Extra arguments go to inty (e.g. `--timings`).
#
# First, the annotations must be laid out as `inty fmt` lays them out: it
# lists the files that would change and fails (fix with `inty fmt app/js
# app/plugins app/tree types`). `#tree-ids` resolves through ../inty.json.
set -e
here=$(cd "$(dirname "$0")" && pwd)
inty=${INTY:-inty}
cd "$here/app"
"$inty" fmt --check js plugins tree ../types
exec "$inty" \
  --lib builtin:worker \
  --lib "$here/types/browser.d.js" \
  --lib tree/types.d.js \
  --lib "$here/../plugins/lib/fresh.d.js" \
  --lib "$here/types/wire.d.js" \
  --lib "$here/types/fresh.d.js" \
  --lib "$here/types/editor_api.d.js" \
  "$@" js/*.js plugins/*.js tree/tree.js tree/dom.js tree/memory.js tree/ids.js
