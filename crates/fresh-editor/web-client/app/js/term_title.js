// A terminal's tab title, as the editor names its terminal tabs
// (`ShellPlace::tab_title`, src/services/terminal/place.rs): what runs,
// then the title its program set. This client cannot read what runs on the
// server's host, so it has only the title, unless the terminal's shell runs
// elsewhere (a container's, an SSH host's), reached through a client
// program on the host (`docker exec`, `ssh`): then what runs is named by
// the place, and a title that is only the client's own console title (on
// Windows, the path of the program the console started, until a program
// sets another) is not the shell's.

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

// What runs (`program`, "": unknown) and the title (`title`, "": none) in
// one label: the title alone where it names what runs already (vim's
// `file - VIM`); "" when both are unknown.
/** function combined(program: String, title: String) => String */
const combined = (program, title) => {
  if (program === "") return title;
  if (title === "") return program;
  if (title.toLowerCase().includes(program.toLowerCase())) return title;
  return `${program} — ${title}`;
};

// The tab title of a terminal whose program set `title` ("": none), its
// shell reached through `relay` (null: its shell is the program); "" when
// nothing is known.
/** function tabTitle(relay: TermRelay | Null, title: String) => String */
export function tabTitle(relay, title) {
  if (relay === null) return title;
  return combined(relay.place, isClientTitle(relay, title) ? "" : title);
}
