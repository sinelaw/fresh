/// <reference path="./fresh.d.ts" />

/**
 * Opening something outside the editor — a web page in the browser, a link
 * Claude Desktop takes — and saying exactly what will run before it does.
 *
 * The programs are run as argv (`spawnHostProcess` execs, no shell reads
 * them); the quoting here is only for showing them, as the user would type
 * them on this computer.
 */

/** This computer's own authority: its files, its processes, its shell. */
export const LOCAL_AUTHORITY: AuthorityPayload = {
  filesystem: { kind: "local" },
  spawner: { kind: "local" },
  terminal_wrapper: { kind: "host-shell" },
};

/** What opening an item outside the editor does, for its confirmation. */
export interface OutsideOpen {
  /** Where it opens: `"your browser"`, `"Claude Desktop"`. */
  where: string;
  /** The address it opens, when it opens one. */
  url?: string;
  /** The programs it runs, each as argv, exactly as they will be run.
   *  An empty list: there is nothing it would run (its link is not one the
   *  backend opens), and the caller says so instead of asking. */
  commands?: string[][];
  /** How to write the commands for the user to read: as a POSIX shell
   *  would need them typed (default), or as Windows reads a command line. */
  quoting?: "posix" | "windows";
}

/** Whether `url` is a web page (`http`, `https`), and so safe to hand to
 *  the system's opener (`open`, `xdg-open`). Anything else a project's own
 *  files can name — a `file:` URL, a path into the project, a custom URI
 *  handler (`ms-msdt:`, `search-ms:`), an argument `open` reads as an option
 *  — would open, or run, a program. No whitespace or control characters. */
export function isWebUrl(url: string): boolean {
  return /^https?:\/\/[^\s\x00-\x1f\x7f]+$/i.test(url);
}

/** One argument as a POSIX shell would need it written: bare when it is
 *  plain, else single-quoted — so a URL's `?` and `&` read as part of it. */
export function shellQuote(arg: string): string {
  if (/^[\w@%+=:,./-]+$/.test(arg)) return arg;
  return `'${arg.replace(/'/g, `'\\''`)}'`;
}

/** One argument as a Windows command line reads it: bare when it has no
 *  space or quote, else double-quoted with its quotes escaped. No `cmd` is
 *  involved, so `&` and `|` are plain characters and need no quoting. */
export function windowsQuote(arg: string): string {
  if (arg !== "" && !/[\s"]/.test(arg)) return arg;
  return `"${arg.replace(/"/g, '\\"')}"`;
}

/** `argv` as one command line to read, quoted the way `quoting` says. */
export function commandLine(argv: readonly string[], quoting: OutsideOpen["quoting"]): string {
  return argv.map(quoting === "windows" ? windowsQuote : shellQuote).join(" ");
}
