/// <reference path="../lib/fresh.d.ts" />

// Running commands: collect a process's output, and the shell helpers
// the remote steps share.

import { shQuote } from "./util.ts";

const editor = getEditor();

export function lastNonEmptyLine(s: string): string {
  const lines = (s || "").split(/\r?\n/).filter((l) => l.trim().length > 0);
  return lines.length ? lines[lines.length - 1].trim() : "";
}

export async function spawnCollect(
  command: string,
  args: string[],
  cwd: string,
): Promise<CommandResult> {
  return await editor.runOnTarget(command, args, cwd);
}

// A remote path for a remote shell: `~/x` stays expandable there (quoting the
// tilde would make it literal), everything else is quoted.
export function remoteShellPath(p: string): string {
  if (p === "~") return '"$HOME"';
  if (p.startsWith("~/")) return `"$HOME"/${shQuote(p.slice(2))}`;
  return shQuote(p);
}
