<!-- Generated from the plugin API source. Do not edit: change the doc comments in the Rust source, then run `cargo test -p fresh-plugin-runtime write_fresh_dts_file -- --ignored`. -->

# Files, Paths & Environment

Read and write files, work with paths, watch for changes, read the environment, store plugin data, and reach other machines.

::: v-pre

## Files

### `fileExists`

Check if a file exists on the path's filesystem (a window's authority,
or the local host for a `LocalPath`).

The path may be a file or a directory. Use `fileStatAsync` for more
detailed information.

@deprecated Use `fileExistsAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
fileExists(path: string | LocalPath | WindowPath | AuthorityPath): boolean;
```

### `readFile`

Read file contents from the path's filesystem.

The file is read as a UTF-8 string. Returns `null` if the file does not
exist, cannot be read, or is not valid UTF-8, so binary files cannot be
read this way.

@deprecated Use `readFileAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
readFile(path: string | LocalPath | WindowPath | AuthorityPath): string | null;
```

### `readFileBase64`

Read a file's bytes from the path's filesystem, as base64 (standard
alphabet, padded): how a plugin takes a binary file, a picture a
program drew, into a document it writes (a `data:` URL in an HTML
export). Returns `null` if the file does not exist or cannot be read.

@deprecated Use `readFileBase64Async`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
readFileBase64(path: string | LocalPath | WindowPath | AuthorityPath): string | null;
```

### `writeFile`

Write file contents to a NEW file on the path's filesystem. Parent
directories are created as needed. Returns false if the path already
exists — use `replaceFile` to replace a file deliberately.


@deprecated Use `writeFileAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
writeFile(path: string | LocalPath | WindowPath | AuthorityPath, content: string): boolean;
```

| Parameter | Description |
|-----------|-------------|
| `content` | UTF-8 string to write |

### `replaceFile`

Write to a file, replacing it if it already exists.

`writeFile` refuses an existing path, which is what its documentation
always promised and what stops a plugin destroying a user's file by
accident. Use this when replacing the file is the actual intent — a
plugin rewriting its own cache or state, or re-exporting a report the
user asked for again. The write is atomic: the content goes to a temp
file which is renamed over the destination, so a reader sees either the
old file or the new one, never a partial one.

@deprecated Use `replaceFileAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
replaceFile(path: string | LocalPath | WindowPath | AuthorityPath, content: string): boolean;
```

### `replaceFileBase64`

Replace a file with bytes given as base64 (standard alphabet,
padded), as `replaceFile` does with text: atomically, so a reader
sees the old file or the new one. How a plugin puts a binary file it
made in a directory of its own (`scratchCreate`), a PDF a program
printed, where the user asked for it. Returns false if `base64` is
not base64 or the file cannot be written.

@deprecated Use `replaceFileBase64Async`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
replaceFileBase64(path: string | LocalPath | WindowPath | AuthorityPath, base64: string): boolean;
```

### `readDir`

Read directory contents (returns array of &#123;name, is_file, is_dir})

Entries are in no particular order. Entry names are relative to the
directory; use `pathJoin` to build full paths. Returns an empty array if
the path cannot be read, for example when it is not a directory or
permission is denied.

```ts
const entries = editor.readDir("/home/user");
for (const e of entries) {
  const fullPath = editor.pathJoin("/home/user", e.name);
}
```

@deprecated Use `readDirAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
readDir(path: string | LocalPath | WindowPath | AuthorityPath): DirEntry[];
```

### `discoverSubRepos`

Find the git repos nested below `root` (async). Resolves with the path
of every directory, down to `maxDepth` levels (1 = direct children),
holding a `.git` entry. A found repo is not descended into, and hidden
directories and `node_modules` are skipped. `root` itself is not
reported, and a missing `root` resolves empty.

Runs on the active window's filesystem, off the plugin thread. Prefer it
to a `readDir`/`fileExists` walk, which holds the plugin thread for
every directory read — on a large tree or a slow filesystem that is
seconds in which no hook, command or response reaches any plugin.

```typescript
discoverSubRepos(root: string, maxDepth?: number | null): Promise<string[]>;
```

| Parameter | Description |
|-----------|-------------|
| `root` | Directory to scan below |
| `maxDepth` | Levels to scan; omit for the editor's own monorepo depth, the one its git index watching uses |

### `createDir`

Create a directory (and all parent directories) recursively on the
path's filesystem. Returns true if the directory was created or already
exists.

@deprecated Use `createDirAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
createDir(path: string | LocalPath | WindowPath | AuthorityPath): boolean;
```

### `fileStat`

Get file stat information

Follows symlinks. Returns `null` for a path that does not exist rather than
throwing. Otherwise returns `{ isFile, isDir, size, readonly }`, with `size`
in bytes.

@deprecated Use `fileStatAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
fileStat(path: string | LocalPath | WindowPath | AuthorityPath): unknown;
```

### `openInSystemApp`

Open a file in the app this computer uses for its type, as a file
manager's double click would: an image viewer for a picture, a PDF
reader for a PDF. The editor carries on meanwhile. Resolves once the
system's launcher has finished, with `{ kind: "failed" }` if it could
not open the file; a launcher that stays until its app closes keeps
the promise pending until then.

Only for files on this computer: a `LocalPath`, or a path of a
window whose files are here (a local window, or a container's, which
shares this computer's files). A path of a window on another machine
opens nothing and resolves with `{ kind: "notLocal" }`; such a window
has a `remote` entry in `listWindows()`.

```typescript
openInSystemApp(path: string | LocalPath | WindowPath | AuthorityPath): Promise<OpenInSystemAppResult>;
```

| Parameter | Description |
|-----------|-------------|
| `path` | The file: a `WindowPath` (as a file explorer or tab menu item's handler receives), an absolute `LocalPath`, or a path of the active window, relative to its folder or absolute |

### `readFileAsync`

`readFile`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
readFileAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<string | null>;
```

### `readFileBase64Async`

`readFileBase64`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
readFileBase64Async(path: string | LocalPath | WindowPath | AuthorityPath): Promise<string | null>;
```

### `fileExistsAsync`

`fileExists`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
fileExistsAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<boolean>;
```

### `fileStatAsync`

`fileStat`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's). Its answer:
`null` when there is no such path.

```typescript
fileStatAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<{
  isFile: boolean;
  isDir: boolean;
  size: number;
  readonly: boolean;
} | null>;
```

### `readDirAsync`

`readDir`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
readDirAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<DirEntry[]>;
```

### `writeFileAsync`

`writeFile`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
writeFileAsync(path: string | LocalPath | WindowPath | AuthorityPath, content: string): Promise<boolean>;
```

### `replaceFileAsync`

`replaceFile`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
replaceFileAsync(path: string | LocalPath | WindowPath | AuthorityPath, content: string): Promise<boolean>;
```

### `replaceFileBase64Async`

`replaceFileBase64`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
replaceFileBase64Async(path: string | LocalPath | WindowPath | AuthorityPath, base64: string): Promise<boolean>;
```

### `createDirAsync`

`createDir`, answered as a promise: the form to call, as the web client
answers it so too (its files are the workspace server's).

```typescript
createDirAsync(path: string | LocalPath | WindowPath | AuthorityPath): Promise<boolean>;
```

## Paths

### `pathJoin`

Join path components (variadic - accepts multiple string arguments)
Always uses forward slashes for cross-platform consistency (like Node.js path.posix.join)
Empty segments are skipped. If a segment is absolute, earlier segments are
discarded.

Preserves up to 2 leading slashes, which matters on Windows: paths the
editor hands to plugins, such as `editor.getCwd()`, can carry the
`\\?\` prefix (`\\?\C:\...`). After the backslash→slash
normalization the prefix becomes `//?/C:/...`; collapsing the leading
`//` to a single `/` yields `/?/C:/...`, which every filesystem API on
Windows rejects, breaking `findConfig()`-style plugin logic.

```ts
editor.pathJoin("/home", "user", "file.txt"); // "/home/user/file.txt"
editor.pathJoin("relative", "/absolute"); // "/absolute"
```

```typescript
pathJoin(...parts: string[]): string;
```

### `pathDirname`

Get directory name from path.

Returns the parent directory, or an empty string for a root path or a path
with no parent. Does not resolve symlinks or check that the path exists.

```ts
editor.pathDirname("/home/user/file.txt"); // "/home/user"
editor.pathDirname("/"); // ""
```

```typescript
pathDirname(path: string): string;
```

### `pathBasename`

Get file name from path.

Returns the final component of the path, or an empty string for a root path.
Does not strip the file extension; use `pathExtname` for that.

```ts
editor.pathBasename("/home/user/file.txt"); // "file.txt"
editor.pathBasename("/home/user/"); // "user"
```

```typescript
pathBasename(path: string): string;
```

### `pathExtname`

Get file extension.

Returns the extension including the dot, or an empty string if there is
none. Only the last extension is returned, so "archive.tar.gz" gives ".gz".

```ts
editor.pathExtname("file.txt"); // ".txt"
editor.pathExtname("archive.tar.gz"); // ".gz"
editor.pathExtname("Makefile"); // ""
```

```typescript
pathExtname(path: string): string;
```

### `pathIsAbsolute`

Check if path is absolute.

On Unix, a path is absolute if it starts with "/". On Windows, it must start
with a drive letter and separator (such as `C:\`) or be a UNC path.

```typescript
pathIsAbsolute(path: string): boolean;
```

### `pathStorageKey`

A directory name for data kept *about* a path, such as a plugin's own
per-project state: the path's last component, reduced to letters,
digits, `.`, `_` and `-`, then a `-` and 16 hex digits of a hash of
the whole path.

Use this rather than building a name out of a path yourself. The
result is a single path component of at most 65 characters, holding
nothing a file cannot be called on any platform and no separator or
drive letter for `pathJoin` to read as a prefix — which is what keeps
`pathJoin(getDataDir(), "myplugin", pathStorageKey(project), name)`
under the data dir even when the project is `C:\code\myrepo`.

The hash is what tells two projects apart, so the readable part is
free to be lossy: a name written in another script keeps none of it
and reads `dir`, and a filesystem root reads `root`. Two spellings of
one path give one key, so `/a/b`, `/a//b`, `/a/b/` and `/a/./b` agree.

The answer is the same in every release, so a key can name a
directory that outlives the editor. Nothing turns one back into a
path, so keep the path itself if you will need it later.


```ts
editor.pathStorageKey("/home/user/project"); // "project-4cbcabc04ebf2296"
```

```typescript
pathStorageKey(path: string): string;
```

| Parameter | Description |
|-----------|-------------|
| `path` | the path to name a directory after |

### `fileUriToPath`

Convert a file:// URI to a local file path.
Handles percent-decoding and Windows drive letters.
Returns an empty string if the URI is not a valid file URI.

```typescript
fileUriToPath(uri: string): string;
```

### `pathToFileUri`

Convert a local file path to a file:// URI.
Handles Windows drive letters and special characters.
Returns an empty string if the path cannot be converted.

```typescript
pathToFileUri(path: string): string;
```

### `localPath`

Construct a `LocalPath` — a path that always resolves on the local
editor host, regardless of the active window's authority. Use for
editor-owned state under the config/data dirs.

```typescript
localPath(path: string): LocalPath;
```

### `windowPath`

Construct a `WindowPath` — a path that resolves on a specific window's
authority filesystem, regardless of which window is focused.

```typescript
windowPath(windowId: WindowId, path: string): WindowPath;
```

### `authorityPath`

Construct an `AuthorityPath` — the active window's authority filesystem,
stated explicitly. Routes identically to passing a bare string, but is
self-documenting: bundled plugins use it so bare strings are reserved as
the backward-compatible default for external plugins.

```typescript
authorityPath(path: string): AuthorityPath;
```

## File Watching

### `watchPath`

Register a watch on `path`. Returns a
promise that resolves to a numeric `handle` (also passed
in subsequent `path_changed` event payloads). The promise
rejects when the watch cannot be set up (path missing, kernel limit).

Each change fires a `path_changed` hook with the handle, the changed
path and the change kind. Release the watch with
`unwatchPath(handle)`.

`recursive` defaults to `false`. Non-recursive watches
cover the path itself plus its direct children for
directories.

```typescript
watchPath(path: string, recursive?: boolean): Promise<number>;
```

### `unwatchPath`

Drop a watcher by its handle. Unknown handles are
silently ignored.

```typescript
unwatchPath(handle: number): boolean;
```

## Environment

### `getEnv`

Get an environment variable

@deprecated Use `getEnvAsync`: the same answer as a promise, as the web
client gives it too (its environment is the workspace server's, where
its programs run).

```typescript
getEnv(name: string): string | null;
```

### `getCwd`

Get current working directory

Use it as the base for resolving relative paths.

```typescript
getCwd(): string;
```

### `workspaceTrustLevel`

Current Workspace Trust level for the active project: `"restricted"`,
`"trusted"`, or `"blocked"` (empty when unavailable). Plugins that run
repo-controlled work
should treat anything other than `"trusted"` as "do not execute".

```typescript
workspaceTrustLevel(path?: string): string;
```

| Parameter | Description |
|-----------|-------------|
| `path` | A file to ask about: the level of its own project, when it was opened from another than the workspace's |

### `requestWorkspaceTrust`

Say that something the user just did (a command, a click) runs
`program`, which needs the project trusted. If nobody has decided
about the project yet (and the user hasn't put the question off), the
trust prompt asks, naming `program`; otherwise the status bar says
that it needs trust. Never grants trust: wait for the `trust_changed`
hook. Returns whether the request was sent.

Don't call it for work a plugin starts by itself, such as when a file
or folder opens: skip that quietly, and do it on `trust_changed`.

```typescript
requestWorkspaceTrust(program: string, path?: string): boolean;
```

| Parameter | Description |
|-----------|-------------|
| `program` | What wants to run, e.g. "git" or "direnv" |
| `path` | The folder it works in, when that can be in another project than the workspace's |

### `workspaceTrustChosen`

Whether the Workspace Trust level is one the user chose (the trust
dialog or a trust command) rather than the Restricted stand-in of a
folder nobody has decided about yet. A plugin that runs a document's
own code (not the project's tooling) should wait for a chosen
`"trusted"`.

```typescript
workspaceTrustChosen(path?: string): boolean;
```

| Parameter | Description |
|-----------|-------------|
| `path` | A file to ask about, as for `workspaceTrustLevel` |

### `envActive`

Whether an environment is currently active (set via `editor.setEnv`).
Lets the env-manager plugin
reflect activation and re-establish its file watch after the restart
that `setEnv` triggers.

```typescript
envActive(): boolean;
```

### `detectedEnv`

The environment the editor detected in the workspace, as a JSON string
(`{name, kind, snippet}`) or empty when none. Detection lives only in
the editor; the env-manager
plugin consumes this result instead of probing the filesystem itself.

```typescript
detectedEnv(): string;
```

### `setEnv`

Activate an environment: set the live env recipe (`snippet` run in
`dir`). Applied to every spawn, re-evaluated on demand — no restart.
Honored only when the workspace is Trusted.

```typescript
setEnv(snippet: string, dir: string | null): void;
```

### `clearEnv`

Deactivate the environment — spawns return to the inherited env.

```typescript
clearEnv(): void;
```

### `getEnvAsync`

`getEnv`, answered as a promise: the form to call, as the web client
answers it so too (its environment is the workspace server's, where its programs run).

```typescript
getEnvAsync(name: string): Promise<string | null>;
```

## Plugin Storage

Plugins can't delete, move or overwrite a path they name. There is no
`removePath`, `renamePath` or `copyPath`. The calls below name a *thing*
instead (a staging directory the editor issued, a package, a state entry),
and the editor works out the path itself.

This closes real holes. `removePath` once checked only its top-level
argument, so a symlink inside the target let a recursive delete escape.
`renamePath` had no check and fell back to copy-then-delete, so anything
`removePath` refused could be moved elsewhere and deleted there. Now nothing a
plugin passes decides what gets removed.

Removals a user would notice (replacing or uninstalling a package, deleting a
theme) go to the system trash, so they can be recovered. Staging directories
are the editor's own working space and are deleted outright.

### `scratchCreate`

Create an editor-owned staging directory and return the opaque token
that names it. Write into it with the path `scratchPath` returns, then
either publish it with `installScratch` or drop it with
`scratchDiscard`. `label` only makes the directory recognisable to a
human; it does not decide where the directory goes.

@deprecated Use `scratchCreateAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
scratchCreate(label: string): string | null;
```

### `scratchPath`

The directory a staging token names, or `null` if the token is unknown
or already spent.

```typescript
scratchPath(token: string): string | null;
```

### `scratchDiscard`

Discard a staging directory. The path is looked up from the token, so
an unknown, forged or already-spent token removes nothing.

@deprecated Use `scratchDiscardAsync`: the same answer as a promise, as the web
client gives it too (its files are the workspace server's).

```typescript
scratchDiscard(token: string): boolean;
```

### `installScratch`

Publish a staging directory as the installed package `<kind>/<name>`,
where `kind` is one of `plugin`, `theme`, `language`, `bundle` or `font`. Any
existing install under that name is moved aside, the new package is put
in its place, and only then does the old one go to the system trash, so an
upgrade is recoverable. If the new package cannot be put in place, the old
install is put back, so a failed upgrade never leaves the user without a
package.

`subpath` installs one directory out of the staging tree (a package in
a subdirectory of a cloned monorepo); pass `""` for the whole thing. It
chooses the source only — `kind` and `name` decide where the package
lands. Installing the whole tree spends the token; installing a subpath
leaves it live so the rest can be discarded.

```typescript
installScratch(token: string, kind: string, name: string, subpath: string): boolean;
```

| Parameter | Description |
|-----------|-------------|
| `name` | Package name; must be a single path component |

### `scratchFromDirectory`

Create a staging directory holding a copy of `from`, and return the
token that names it — how a package installed from a local directory
reaches staging.

`from` is a path on the editor host. Staging directories, installed
packages and plugin state all live there by design, so an install
survives the SSH session that started it going away; there is no
authority-path form of this call, so the argument is a plain path
rather than a `LocalPath | WindowPath | AuthorityPath` union with two
thirds of it rejected at runtime.

The copy can only land in the new staging directory, never on anything
else. Symlinks are recreated as symlinks rather than followed; where the
platform does not allow creating one, the target's contents are copied.

Answers `null` if `from` is not a directory or could not be copied,
having discarded anything it had already staged — so there is never a
half-filled staging directory to clean up.

```typescript
scratchFromDirectory(from: string): string | null;
```

### `uninstallPackage`

Move an installed package to the system trash. Returns false if nothing
is installed under that kind and name.

```typescript
uninstallPackage(kind: string, name: string): boolean;
```

### `stateSet`

Write a namespaced state entry, replacing any previous value. The
editor owns the on-disk layout; a plugin names the entry, not the file.

Writes are atomic. `namespace` and `key` must each be a single path
component, and a key may not be empty or start with a dot; otherwise
nothing is written and false is returned. Use this instead of
hand-rolling a temp-file-and-rename dance in a directory of your own.

The web client keeps the state as read when its plugins load: it
answers these at once and writes through to its server, dropping a
value the server refuses once it says so.

```typescript
stateSet(namespace: string, key: string, value: string): boolean;
```

### `stateGet`

Read a namespaced state entry, or `null` if it is unset.

```typescript
stateGet(namespace: string, key: string): string | null;
```

### `stateKeys`

The keys set in a namespace, in no particular order.

```typescript
stateKeys(namespace: string): string[];
```

### `stateDelete`

Clear a namespaced state entry. Returns true if it is gone afterwards,
including when it was already unset.

```typescript
stateDelete(namespace: string, key: string): boolean;
```

### `setGlobalState`

Set plugin-managed global state.
State is automatically isolated per plugin using the plugin's name.
`getGlobalState` returns the new value straight away; `null` or
`undefined` deletes the key. The state is saved to disk as soon as the
editor applies the change, so it survives restarts.

```typescript
setGlobalState(key: string, value: unknown): boolean;
```

### `getGlobalState`

Get plugin-managed global state, as set by `setGlobalState`.
`undefined` if missing.
State is automatically isolated per plugin using the plugin's name.

```typescript
getGlobalState(key: string): unknown;
```

### `getGlobalStateKeys`

The keys of this plugin's global state, sorted: what `getGlobalState`
can read. For a plugin that keeps one record per key — so a save
touches only the record it changed, and two editors running at once
cannot overwrite each other's records — and needs to find them all.

```typescript
getGlobalStateKeys(): string[];
```

### `setWindowState`

Set per-session state on the **active** session, or on the window
`windowId` names. Same
shape as `setGlobalState` (`getWindowState` returns the new value
straight away; null/undefined deletes), but the state belongs to
the active session and swaps with the rest of session state on
`setActiveWindow`.
Plugins that genuinely want per-project state use this;
Orchestrator itself uses `setGlobalState` because its session
list lives above session boundaries.

The state is per plugin. It follows the session across saves and
restores instead of applying globally.

```typescript
setWindowState(key: string, value: unknown, windowId?: WindowId | null): boolean;
```

| Parameter | Description |
|-----------|-------------|
| `windowId` | Write to this window (from `listWindows()` or `createWindowWithTerminal`) instead of the active one. A window just created in the background is not the active one, so tag it by id. |

### `getWindowState`

Get per-session state from the **active** session.
`undefined` if missing.

The state is per plugin, as written by `setWindowState`.

```typescript
getWindowState(key: string): unknown;
```

### `scratchCreateAsync`

`scratchCreate`, answered as a promise: the form to call, as the web client
answers it so too (its staging folders are the workspace server's).

```typescript
scratchCreateAsync(label: string): Promise<string | null>;
```

### `scratchDiscardAsync`

`scratchDiscard`, answered as a promise: the form to call, as the web client
answers it so too (its staging folders are the workspace server's).

```typescript
scratchDiscardAsync(token: string): Promise<boolean>;
```

## Remote & Authority

### `getAuthorityLabel`

Get the active authority's display label.

Empty means the local (default) authority. A non-empty value
means a plugin-installed or SSH authority is in effect (e.g.
`"Container:abc123def456"` for a devcontainer). Intended as a
simple "am I already attached?" check that survives editor
restarts: after the restart the editor goes through when the
authority changes, it already reports the new label.

```typescript
getAuthorityLabel(): string;
```

### `terminalsRunElsewhere`

Whether a terminal this workspace opens runs on another machine — an
SSH host, a container — rather than on the computer the editor runs on.
`false` for an ordinary local workspace.

Ask before handing a terminal's child anything that only means
something here: a path on this computer, or the editor's own control
socket. A terminal that runs elsewhere is given no `FRESH_SESSION`,
`FRESH_BIN` or `FRESH_CMD_TOKEN`, so a program started in it cannot
drive this editor through the `fresh` CLI, and telling it to try only
sends it after a socket and a binary its machine does not have.

Answers for the active workspace. A terminal created with `local` runs
here whatever this says.

```typescript
terminalsRunElsewhere(): boolean;
```

### `setAuthority`

Run the active window's programs (its processes, terminals and
language servers) as an opaque payload says, such as in a container.
Its open files stay as they are. A window on another machine is not
changed.

The payload is a JS object describing filesystem + spawner +
terminal wrapper + display label. The canonical schema lives in
the `AuthorityPayload` type in `fresh-editor`; plugins should
hand-build objects that match it. Fire-and-forget: returns before the
authority is live and reloads nothing, so follow-up work belongs in an
`authority_changed` handler.

```typescript
setAuthority(payload: AuthorityPayload): boolean;
```

### `clearAuthority`

Leave where the active window's programs run, or its machine: a window
on this computer has its programs run here again, and one on another
machine closes, for one on this computer. Fire-and-forget, as
`setAuthority`.

```typescript
clearAuthority(): void;
```

### `attachRemoteAgent`

Attach to a remote agent that needs a live connection (an SSH host or a
`kubectl exec` agent in a Kubernetes pod). The connect is asynchronous —
the editor spawns the carrier, bootstraps the agent and builds the
session in the background — and this returns a promise that settles on
the real outcome:

  * resolves once the session (always a window of its own) is fully
    constructed, so a caller can keep its dialog open until there is a
    real session to show;
  * rejects with the failure reason (e.g. ssh "Could not resolve
    hostname") if the connect or window creation fails — in which case
    no window is created and the editor stays on its current authority.

The payload schema (`RemoteAgentSpec`) lives in `fresh-editor`;
plugins hand-build an object matching it.

```typescript
attachRemoteAgent(payload: RemoteAgentSpec): Promise<void>;
```

### `cancelRemoteAgent`

Cancel any in-flight `attachRemoteAgent` connect — the New-Session
dialog's Cancel. The pending promise rejects with "cancelled" and the
background connect's late result is discarded, so no window is built.
A no-op when nothing is connecting.

```typescript
cancelRemoteAgent(): void;
```

### `setRemoteIndicatorState`

Override the Remote Indicator's displayed state. Plugins call
this to surface lifecycle transitions that the authority layer
doesn't know about yet — "Connecting" while `devcontainer up`
runs, "FailedAttach" after a non-zero exit, etc.

Accepts a tagged JS object:
```ts
editor.setRemoteIndicatorState({ kind: "connecting", label: "Building" });
editor.setRemoteIndicatorState({ kind: "failed_attach", error: "exit 1" });
editor.setRemoteIndicatorState({ kind: "connected", label: "Container:abc" });
editor.setRemoteIndicatorState({ kind: "local" });
```

The override sticks until replaced or cleared via
`clearRemoteIndicatorState`. It survives an authority change but not a
relaunch.

```typescript
setRemoteIndicatorState(state: RemoteIndicatorStatePayload): boolean;
```

### `clearRemoteIndicatorState`

Drop any active Remote Indicator override. Safe to call even
without a prior `setRemoteIndicatorState`.

```typescript
clearRemoteIndicatorState(): void;
```

## Machines

### `openMachine`

Open a machine to read without attaching it to a window.
 `{ kind: "window", window?: WindowId }` borrows a window's own authority
 (the active window's when `window` is omitted): `run` on it runs where
 that window's files are, whichever window is active.
 `{ kind: "ssh" | "kubectl-exec", ... }` connects to a machine nothing is
 attached to; it is read-only, so `run` resolves with `code` -1. Anything else is an
 `AuthorityPayload`, as `setAuthority` takes.

```typescript
openMachine(spec: {
  kind: "window";
  window?: WindowId;
} | RemoteAgentTransport | AuthorityPayload): Promise<FreshMachine>;
```

### `walkTree`

```typescript
walkTree(root: string, options?: WalkTreeOptions): Promise<WalkTreeResult>;
```

### `readFilePrefixes`

```typescript
readFilePrefixes(requests: {
  path: string;
  maxBytes: number;
}[]): Promise<FilePrefix[]>;
```

### `runOnTarget`

Run a command on the active window's machine, without a shell: a remote
 window runs it there, unlike `spawnHostProcess`. For another window, use
 `run` on the machine `openMachine({ kind: "window", window })` returns.
 `stdoutTo` streams stdout into that file instead (`stdout` then resolves
 empty). Resolves with a non-zero `code` rather than rejecting, and with
 `code` -1 (the reason in `stderr`) when the command could not be
 started; `kill()` stops it, as `run` says. The replacement for
 `spawnProcess`.

```typescript
runOnTarget(program: string, args?: string[], cwd?: string, stdoutTo?: string): ProcessHandle<CommandResult>;
```

### `machineEnv`

```typescript
machineEnv(names: string[]): Promise<Record<string, string>>;
```

:::
