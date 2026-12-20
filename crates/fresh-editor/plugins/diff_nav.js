// Checked by inty against the plugin API's inty declarations
// (lib/fresh.d.js, generated from lib/fresh.d.ts): plugins/check-js.sh.
// A built-in plugin in annotated JavaScript, as the design in
// docs/internal/shared-plugin-code-design.md proposes: the same file runs
// in the terminal editor (no compile step) and in the web client.
const editor = getEditor();

/**
 * Diff Navigation Plugin
 *
 * Provides unified next/previous change commands that merge changes from all
 * available diff sources: git diff AND piece-tree saved-diff. This means a
 * single keybinding pair navigates both committed and unsaved changes.
 *
 * When only one source is available (e.g. file not tracked by git), it still
 * works using that source alone.
 */

// =============================================================================
// Types
// =============================================================================

// A git gutter hunk; `startLine` is 1-indexed.
/** type DiffHunk = {
 *   type: "added" | "modified" | "deleted",
 *   startLine: Number,
 *   lineCount: Number,
 * } */

// Hunk shape published by live_diff.ts on `live_diff_hunks` view state;
// `newStart` is 0-indexed.
/** type LiveDiffHunk = {
 *   kind: "added" | "removed" | "modified",
 *   newStart: Number,
 *   newCount: Number,
 * } */

// A jump target with a byte position for sorting/deduplication; `line` is
// 0-indexed, for scrollToLineCenter (-1: not known yet).
/** type JumpTarget = {bytePos: Number, line: Number} */

// =============================================================================
// Collecting jump targets from all sources
// =============================================================================

/** function collectTargets(bid: Number) => Promise<JumpTarget[]> */
async function collectTargets(bid) {
  /** const targets: JumpTarget[] */
  const targets = [];

  // Source 1: git gutter hunks. (View state is `undefined` when unset:
  // the API's `unknown` says nothing, so the binding must.)
  /** const hunks: DiffHunk[] | Undefined */
  const hunks = editor.getViewState(bid, "git_gutter_hunks");
  if (hunks !== undefined && hunks.length > 0) {
    for (const hunk of hunks) {
      const line = Math.max(0, hunk.startLine - 1); // 0-indexed
      const pos = await editor.getLineStartPosition(line);
      if (pos !== null) {
        targets.push({ bytePos: pos, line });
      }
    }
  }

  // Source 2: live-diff hunks (head/disk/branch comparison from live_diff.ts)
  /** const liveHunks: LiveDiffHunk[] | Undefined */
  const liveHunks = editor.getViewState(bid, "live_diff_hunks");
  if (liveHunks !== undefined && liveHunks.length > 0) {
    for (const hunk of liveHunks) {
      const line = Math.max(0, hunk.newStart);
      const pos = await editor.getLineStartPosition(line);
      if (pos !== null) {
        targets.push({ bytePos: pos, line });
      }
    }
  }

  // Source 3: saved-diff (unsaved changes)
  const diff = editor.getBufferSavedDiff(bid);
  if (diff !== null && !diff.equal) {
    for (const [start, _end] of diff.byte_ranges) {
      // We don't know the line yet; resolve it lazily after dedup
      targets.push({ bytePos: start, line: -1 });
    }
  }

  if (targets.length === 0) return targets;

  // Sort by byte position
  targets.sort((a, b) => a.bytePos - b.bytePos);

  // Deduplicate: if two targets are on the same line, keep the first.
  /** const deduped: JumpTarget[] */
  const deduped = [];
  /** const seenLines: Set<Number> */
  const seenLines = new Set();

  for (const t of targets) {
    if (t.line === -1) {
      // A saved-diff target: a duplicate of one already added at
      // (nearly) the same byte.
      let isDup = false;
      for (const existing of deduped) {
        if (Math.abs(existing.bytePos - t.bytePos) < 2) {
          isDup = true;
          break;
        }
      }
      if (isDup) continue;
      deduped.push(t);
    } else {
      if (seenLines.has(t.line)) continue;
      seenLines.add(t.line);
      // Also check if a saved-diff target at similar byte pos was already added
      let isDup = false;
      for (const existing of deduped) {
        if (existing.line === -1 && Math.abs(existing.bytePos - t.bytePos) < 2) {
          // Replace the unresolved one with this one (which has a known line)
          existing.line = t.line;
          isDup = true;
          break;
        }
      }
      if (isDup) continue;
      deduped.push(t);
    }
  }

  return deduped;
}

// =============================================================================
// Navigation
// =============================================================================

/** function goToTarget(bid: Number, target: JumpTarget) => Undefined */
function goToTarget(bid, target) {
  if (target.line >= 0) {
    const splitId = editor.getActiveSplitId();
    editor.scrollToLineCenter(splitId, bid, target.line);
  }
  editor.setBufferCursor(bid, target.bytePos);
}

/** function changeMessage(idx: Number, total: Number, wrapped: Boolean) => String */
function changeMessage(idx, total, wrapped) {
  // A record is not a `Dict` to inty unless the binding says so.
  /** const args: Dict<String> */
  const args = { n: String(idx + 1), total: String(total) };
  return wrapped ? editor.t("status.change_wrapped", args) : editor.t("status.change", args);
}

/** function diff_nav_next() => Promise<Undefined> */
async function diff_nav_next() {
  const bid = editor.getActiveBufferId();
  const targets = await collectTargets(bid);

  if (targets.length === 0) {
    editor.setStatus(editor.t("status.no_changes"));
    return;
  }

  const cursor = editor.getCursorPosition();
  let idx = targets.findIndex((t) => t.bytePos > cursor);
  let wrapped = false;
  if (idx === -1) {
    idx = 0;
    wrapped = true;
  }

  goToTarget(bid, targets[idx]);
  editor.setStatus(changeMessage(idx, targets.length, wrapped));
}
registerHandler("diff_nav_next", diff_nav_next);

/** function diff_nav_prev() => Promise<Undefined> */
async function diff_nav_prev() {
  const bid = editor.getActiveBufferId();
  const targets = await collectTargets(bid);

  if (targets.length === 0) {
    editor.setStatus(editor.t("status.no_changes"));
    return;
  }

  const cursor = editor.getCursorPosition();
  let idx = -1;
  for (let i = targets.length - 1; i >= 0; i--) {
    if (targets[i].bytePos < cursor) {
      idx = i;
      break;
    }
  }
  let wrapped = false;
  if (idx === -1) {
    idx = targets.length - 1;
    wrapped = true;
  }

  goToTarget(bid, targets[idx]);
  editor.setStatus(changeMessage(idx, targets.length, wrapped));
}
registerHandler("diff_nav_prev", diff_nav_prev);

// =============================================================================
// Registration
// =============================================================================

editor.registerCommand("%cmd.next_change", "%cmd.next_change_desc", "diff_nav_next", null);
editor.registerCommand("%cmd.prev_change", "%cmd.prev_change_desc", "diff_nav_prev", null);

editor.debug("Diff Nav plugin loaded");
