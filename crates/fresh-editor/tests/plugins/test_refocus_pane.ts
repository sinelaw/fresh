/// <reference path="../../plugins/lib/fresh.d.ts" />
const editor = getEditor();

/**
 * Re-focus the pane that already has the focus, the way a plugin restores
 * the pane it borrowed focus from — the code tour's `focusSplit(focusBefore)`
 * once its panel closes, and the same call in merge_conflict, devcontainer,
 * flash and markdown_toc.
 *
 * Nothing about the pane changes, so the only thing this can do is whatever
 * `focusSplit` does to a pane on its own account.
 */
async function refocus_pane(): Promise<void> {
  const splitId = editor.getActiveSplitId();
  editor.focusSplit(splitId);
  await editor.flush();
  editor.setStatus("REFOCUSED");
}
registerHandler("refocus_pane", refocus_pane);

editor.registerCommand(
  "Refocus: Active Pane",
  "Focus the active pane again through focusSplit",
  "refocus_pane",
  null,
);
