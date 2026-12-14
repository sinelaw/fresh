# Vendored ratatui-wgpu 0.5.0 (patched for Fresh)

Source of `ratatui-wgpu` 0.5.0 from crates.io (MIT OR Apache-2.0), with one
behavioural change: the backend no longer runs the Unicode bidi algorithm over
each screen row, and shapes every run left to right. Fresh writes cells in
visual order itself (see `fresh_core::bidi`), the same contract a terminal in
explicit bidi mode has; the stock backend would reorder them a second time and
treat the gutter, panes and chrome of one row as a single paragraph.

Test-only assets (fonts, golden images) are not vendored.

Changes: `src/backend/wgpu_backend.rs` (single LTR run per row) and
`src/utils/plan_cache.rs` (force left-to-right shaping direction).
