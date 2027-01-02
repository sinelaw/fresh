#!/usr/bin/env bash
# Remove the gui feature and the fresh-gui dependency from fresh-editor's
# manifest. fresh-gui is publish = false, so it isn't on crates.io and
# fresh-editor can't be packaged while it names it. Edits the checkout in
# place: for CI, or a throwaway worktree.
set -euo pipefail

manifest="$(dirname "$0")/../crates/fresh-editor/Cargo.toml"
sed -i '/fresh-gui/d; /fresh_gui/d' "$manifest"
sed -i '/^gui = \[/,/^\]/d' "$manifest"
