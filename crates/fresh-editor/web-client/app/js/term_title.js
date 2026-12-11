// A terminal's tab title, as the editor names its terminal tabs
// (`ShellPlace::tab_title`, src/services/terminal/place.rs). This client
// cannot read what runs on the server's host, so it has the title its
// program set; when the terminal's shell runs elsewhere (a container's, an
// SSH host's), reached through a client program on the host (`docker exec`,
// `ssh`), the place leads, in brackets, and a title that is only the
// client's own console title (on Windows, the path of the program the
// console started, until a program sets another) is not the shell's.

// The name of the program `path` names: its last component (either
// separator), less `.exe`.
/** function programName(path: String) => String */
export function programName(path) {
  const file = path.split(/[\\/]/).at(-1) ?? path;
  return file.toLowerCase().endsWith(".exe") ? file.slice(0, -4) : file;
}

// Whether `title` is the client's console title.
/** function isClientTitle(relay: TermRelay, title: String) => Boolean */
const isClientTitle = (relay, title) => programName(title.trim()).toLowerCase() === programName(relay.client).toLowerCase();

// The tab title of a terminal whose program set `title` ("": none), its
// shell reached through `relay` (null: its shell is the program): the
// title; for a shell elsewhere, its place in brackets, then the title
// (`[my-app] vscode@…: /bin/bash`). "" when nothing is known.
/** function tabTitle(relay: TermRelay | Null, title: String) => String */
export function tabTitle(relay, title) {
  if (relay === null) return title;
  const shown = isClientTitle(relay, title) ? "" : title;
  return shown === "" ? `[${relay.place}]` : `[${relay.place}] ${shown}`;
}
