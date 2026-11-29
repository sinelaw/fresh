/// <reference path="../lib/fresh.d.ts" />

// Small helpers with no orchestrator state: path and text formatting,
// shell quoting, UTF-8 offsets.

import { type Utf8Offset } from "./types.ts";

const editor = getEditor();

// Roots from the editor (`WindowInfo.root`) and from workspace files
// (`working_dir`) are both canonical absolute paths, but normalise a
// trailing slash so the two always key the same map entry.
export function normRoot(p: string): string {
  return p.length > 1 && p.endsWith("/") ? p.slice(0, -1) : p;
}

export function clampNum(v: number | undefined, lo: number, hi: number, dflt: number): number {
  return Math.min(hi, Math.max(lo, v ?? dflt));
}

// UTF-8 byte length of a JS (UTF-16) string — text-input cursors are
// byte offsets host-side.
export function utf8Len(s: string): Utf8Offset {
  let b = 0;
  for (let i = 0; i < s.length; i++) {
    const c = s.codePointAt(i)!;
    if (c > 0xffff) i++; // surrogate pair consumed both units
    b += c <= 0x7f ? 1 : c <= 0x7ff ? 2 : c <= 0xffff ? 3 : 4;
  }
  return b as Utf8Offset;
}

// A caret position the host reported for one of its text inputs, which is
// already in UTF-8 bytes.
export function hostCursor(n: number): Utf8Offset {
  return n as Utf8Offset;
}

// =============================================================================
// New-session floating form
// =============================================================================

export function slugify(p: string): string {
  // Drop any leading separator so the slug isn't anchored to the
  // filesystem root; replace remaining separators with underscores.
  return p.replace(/^[\\\/]+/, "").replace(/[\\\/]+/g, "_");
}

// An id is a path segment, so it has to be one that cannot escape the
// directory or collide with the temp files `writeMachineFile` makes.
// `newMachineId` only ever produces `m-<base36>-<base36>`; this is the guard
// that keeps a hand-edited or future id from being load-bearing on the
// filesystem.
export function isSafeMachineId(id: string): boolean {
  return /^[A-Za-z0-9._-]{1,64}$/.test(id) && !id.startsWith(".");
}

// A leading `~` is the user's, not the shell's: nothing in this plugin runs
// through a shell — `spawnCollect` and `readDir` exec and syscall directly —
// so a typed `~/src/repo` reaches `git -C` and `readDir` as a literal tilde
// and simply fails. Bare `~` counts as well as `~/`.
export function expandHome(p: string): string {
  if (p === "~") return homeDir() || p;
  if (!p.startsWith("~/")) return p;
  const home = homeDir();
  return home ? `${home}/${p.slice(2)}` : p;
}

// Quote one argument for a POSIX remote shell. **ssh runs its command
// through the remote `sh`**, unlike `spawnHostProcess`, which execs — so a
// path with a space, a quote or a `$` is the remote shell's to mis-split
// unless it arrives quoted.
export function shQuote(s: string): string {
  return `'${s.replace(/'/g, "'\\''")}'`;
}

// How long ago, for the Machines rows: `2m ago`, `3h ago`, `5d ago`.
export function agoText(at: number): string {
  const s = Math.max(0, Math.floor((Date.now() - at) / 1000));
  if (s < 60) return editor.t("machine.ago_now");
  if (s < 3600) return editor.t("machine.ago", { t: `${Math.floor(s / 60)}m` });
  if (s < 86400) return editor.t("machine.ago", { t: `${Math.floor(s / 3600)}h` });
  return editor.t("machine.ago", { t: `${Math.floor(s / 86400)}d` });
}

// The last line a failed git or ssh wrote, as the reason to show.
export function lastErrorLine(r: SpawnResult): string {
  return (r.stderr || r.stdout || "").split(/\r?\n/).map((l) => l.trim()).filter(Boolean).pop() || "";
}

// Whether two spellings name the same folder on a machine (`~` expanded
// locally; trailing slashes aside).
export function samePath(machineKey: string, a: string, b: string): boolean {
  const norm = (x: string) => (machineKey === "local" ? expandHome(x) : x).replace(/\/+$/, "");
  const [x, y] = [norm(a), norm(b)];
  if (x === y) return true;
  // A remote `~/…` cannot be expanded here; the machine answered with the
  // absolute path, which ends the same way.
  return machineKey !== "local" && x.startsWith("~/") && y.endsWith(x.slice(1));
}

export function parentDir(dir: string): string {
  const t = dir.replace(/\/+$/, "");
  if (t === "" || t === "/") return "/";
  if (t === "~") return expandHome("~").replace(/\/[^/]+$/, "") || "/";
  const i = t.lastIndexOf("/");
  return i <= 0 ? "/" : t.slice(0, i);
}

// The editor's resolved home, not the process env: a test that redirects the
// editor's home directory must redirect what `~/.ssh/config` means with it.
export function homeDir(): string {
  return editor.getHomeDir() || editor.getEnv("HOME") || editor.getEnv("USERPROFILE") || "";
}

// A path under the home directory as `~/…`, the way it is usually typed.
export function tildePath(p: string): string {
  const home = homeDir();
  if (home && (p === home || p.startsWith(home + "/"))) return "~" + p.slice(home.length);
  return p;
}

export function trimmed(value: string | undefined): string {
  return typeof value === "string" ? value.trim() : "";
}
