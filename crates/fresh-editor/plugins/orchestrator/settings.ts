/// <reference path="../lib/fresh.d.ts" />

// The plugin's settings (Settings → Plugin: orchestrator), read fresh on
// every use so an edit applies without a reload.

import { type DockSettings } from "./types.ts";

const editor = getEditor();

// Re-read on demand rather than caching the values `defineConfigX`
// returned at load time: a Settings-UI edit lands in the config snapshot
// straight away, so the next dock open honours it without a plugin
// reload or an editor restart.
export function dockSettings(): DockSettings {
  return (editor.getPluginConfig() ?? {}) as DockSettings;
}

// Period of the background worktree re-scan, in ms; 0 = off.
export function configuredWorktreeRefreshMs(): number {
  const v = dockSettings().worktree_refresh_seconds;
  const secs = typeof v === "number" && Number.isFinite(v) ? v : 30;
  return secs > 0 ? Math.round(secs * 1000) : 0;
}
