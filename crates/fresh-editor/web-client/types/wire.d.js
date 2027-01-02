// The workspace server's replies, as the web client reads them: generated
// from `src/workspace_server/protocol/msg.rs` (ts-rs) by
//   cargo run -p fresh-editor --features ts --bin generate_wire_types \
//     > crates/fresh-editor/web-client/types/wire.d.js
// Do not edit: change the Rust types and generate it again (CI checks it
// is current). `Json` (`serde_json::Value`) is declared with the plugin
// API's types, in plugins/lib/fresh.d.js.

// What a [`Call`] answers when it succeeds.
/** type Answer =
 *   | {kind: "done"}
 *   | {kind: "style", value: PathStyle}
 *   | {kind: "bytes", value: Bytes}
 *   | {kind: "count", value: Number}
 *   | {kind: "digest", value: ContentDigest}
 *   | {kind: "metadata", value: FileMetadata}
 *   | {kind: "entries", value: FsDirEntry[]}
 *   | {kind: "path", value: HostPathBuf}
 *   | {kind: "paths", value: HostPathBuf[]}
 *   | {kind: "bool", value: Boolean}
 *   | {kind: "uid", value: Number}
 *   | {kind: "matches", value: SearchMatch[]}
 *   | {kind: "handle", value: Number}
 *   | {kind: "position", value: Number}
 *   | {kind: "walked", value: {entries: Walked[], end: Boolean}} */

/** type BaselineId = {baseline: Number} */

/** type BaselineLines = {lines: String[][]} */

// Bytes, base64 on the wire.
/** type Bytes = String */

// What a program drew: the cells it takes, and the picture of them, a PNG
// of `width` × `height` pixels (the cells at the cell size asked).
/** type CapturedPicture = {
 *   cols: Number,
 *   rows: Number,
 *   width: Number,
 *   height: Number,
 *   png64: String,
 * } */

// The file's mtime (ms since the epoch) when it changed; none when not.
/** type ChangedOnDisk = {mtime_ms: Number | Null} */

/** type Changes = {version: Number, chunks: Chunk[]} */

// `original_len` bytes of the file at `offset` replaced by `content`.
/** type Chunk = {offset: Number, original_len: Number, content: Text} */

// A document let go: whether it was dropped, and else how many other
// clients still hold it.
/** type Closed = {dropped: Boolean, others: Number} */

// One hunk of a [`CompareResult`], with the geometry a side-by-side view
// paints from.
/** type CompareHunk = {left: CompareSide, right: CompareSide, eolOnly: Boolean} */

// Result of `compareBuffers`: the line diff of two buffers, measured in
// their own bytes.
/** type CompareResult = {
 *   hunks: CompareHunk[],
 *   leftLines: Number,
 *   rightLines: Number,
 *   leftLen: Number,
 *   rightLen: Number,
 *   leftVersion: Number,
 *   rightVersion: Number,
 * } */

// One side of a [`CompareHunk`]: where the hunk's lines are, in lines and
// in the buffer's own bytes.
/** type CompareSide = {
 *   start: Number,
 *   count: Number,
 *   from: Number,
 *   to: Number,
 *   jump: Number,
 *   lines: [Number, Number][],
 *   spans: ([Number, Number] | Null)[],
 * } */

// A cell of a pane's line: its text (a character, with any zero-width
// ones after it), the columns it takes, the UTF-16 index in the line of
// the source character it shows (a tab's spaces all show the tab; none:
// one with no source character), and whether it is a changed character,
// selected, or the cursor's (drawn where the split has the focus).
/** type CompositeCell = {
 *   text: String,
 *   width: Number,
 *   at: Number | Null,
 *   changed: Boolean,
 *   selected: Boolean,
 *   cursor: Boolean,
 * } */

// A composite view as drawn: where it is scrolled to, its cursor and the
// rows on screen.
/** type CompositeFrame = {
 *   rows: Number,
 *   scroll_row: Number,
 *   cursor_row: Number,
 *   cursor_column: Number,
 *   focused_pane: Number,
 *   panes: CompositePane[],
 *   separator_width: Number,
 *   gutter_width: Number,
 *   visible: CompositeRow[],
 *   cursor_lines: (Number | Null)[],
 *   consumed: Boolean,
 *   action: EditorBinding | Null,
 *   copied: String | Null,
 *   no_hunk: Boolean,
 * } */

/** type CompositeId = {composite: Number} */

// A pane's line on a row, from the pane's first column shown, laid out
// by the editor's composite renderer (`view::composite_view::pane_row`):
// its cells, then `pad` blank columns to the pane's edge, the cursor's
// drawn `pad_cursor` columns into them when it is past the text.
/** type CompositeLine = {cells: CompositeCell[], pad: Number, pad_cursor: Number | Null} */

/** type CompositePane = {label: String, width: Number, left_column: Number} */

// A row on screen: its kind (`context`, `deletion`, `addition`,
// `modification`, `hunk_header`), each pane's line (none: a padding row
// there), each pane's text as the editor lays it out (none: a padding
// row, or a line its source no longer has), and the focused pane's
// selected columns on it (`end` none: to the line's end).
/** type CompositeRow = {
 *   kind: String,
 *   lines: (Number | Null)[],
 *   cells: (CompositeLine | Null)[],
 *   selection: [Number, Number | Null] | Null,
 * } */

// A file's size and the SHA-256 of its bytes: enough to tell whether it
// still holds bytes seen earlier, without keeping them. SHA-256 so the
// answer is the same on any host and in any release — a remote agent
// computes it where the file lives ([`FileSystem::content_digest`]).
/** type ContentDigest = {size: Number, sha256: Number[]} */

/** type Copied = {path: String} */

// Result of a host-side baseline diff (`diffAgainstBaseline` /
// `diffBaselinePair`).
/** type DiffBaselineResult = {
 *   revision: Number,
 *   fidelity: "exact" | "byteCoarse",
 *   hunks: LineDiffHunk[],
 * } */

/** type DiffGutterRows = {numbers: String[], width: Number} */

/** type DirEntries = {entries: DirEntry[]} */

// Directory entry returned by readDir
/** type DirEntry = {name: String, is_file: Boolean, is_dir: Boolean} */

/** type Discarded = {discarded: Boolean} */

/** type DocFormats = {languages: Language[], encodings: EncodingName[], line_endings: String[]} */

// What a document is, at a version.
/** type DocInfo = {
 *   doc: Number,
 *   path: String | Null,
 *   untitled: Number | Null,
 *   len: Number,
 *   version: Number,
 *   lines: Number | Null,
 *   large: Boolean,
 *   modified: Boolean,
 *   language: String | Null,
 *   syntax: String | Null,
 *   comment: String | Null,
 *   encoding: String,
 *   line_ending: String,
 *   line_endings_normalized: Boolean,
 *   readonly: Boolean,
 *   binary: Boolean,
 *   copy_of: String | Null,
 * } */

/** type DocTextReply = {text: Text, version: Number} */

// A window of a document's text: bytes `start` to `end`, of a document
// `len` bytes long at log version `version`, starting at line
// `first_line` (none: the document has no line index yet). A window of a
// huge line starts or ends inside it: `head_cut`, its first line starts
// before `start`; `tail_cut`, its last line goes on past `end`.
/** type DocWindowReply = {
 *   start: Number,
 *   end: Number,
 *   text: Text,
 *   first_line: Number | Null,
 *   bof: Boolean,
 *   eof: Boolean,
 *   head_cut: Boolean,
 *   tail_cut: Boolean,
 *   len: Number,
 *   version: Number,
 * } */

/** type Edited = {version: Number} */

// A key or chord and the editor action it runs.
/** type EditorBinding = {keys: String, action: String, args: Dict<Json>} */

/** type EditorKeymap = {keymap: String, bindings: EditorBinding[], labels: Dict<Dict<String>>} */

/** type EditorSettingsReply = {settings: Dict<Json>, paths: Dict<String>, keymaps: String[]} */

// A reply with nothing in it.
/** type Empty = {} */

/** type EncodingName = {name: String, description: String} */

/** type Entries = {entries: Json[]} */

// Type of filesystem entry
/** type EntryType = "File" | "Directory" | "Symlink" */

/** type EnvValue = {value: String | Null} */

/** type Expanded = {texts: String[]} */

// A row's slots: the leading one (before its name), the trailing one (a
// badge after it) with its tooltip, and its name's colour. Colours are
// `#rrggbb`, in the theme asked; none is the row's own.
/** type ExplorerRowSlot = {
 *   leading: ExplorerSlotText | Null,
 *   trailing: ExplorerSlotText | Null,
 *   tooltip: ExplorerTooltip | Null,
 *   name: String | Null,
 * } */

// Each row's slots, in the order asked.
/** type ExplorerRowSlots = {rows: ExplorerRowSlot[]} */

// A slot's text, its colour and the columns it takes.
/** type ExplorerSlotText = {text: String, fg: String | Null, width: Number} */

/** type ExplorerTooltip = {title: String, lines: String[]} */

// Whether the save was recorded (never for a file the server reaches on
// another host, whose state the next start cannot take).
/** type ExternalSave = {journaled: Boolean} */

// Why a [`Call`] failed: the filesystem's error, as the editor reads it
// (its kind kept), or that a replacement would not be the same file.
/** type Failure =
 *   | {io: {kind: String, message: String}}
 *   | {identity_not_preserved: {hard_links: Boolean, message: String}} */

// How a fetch went: the HTTP status the server answered (the file is
// written only for a 2xx one), or why there was none (`error`).
/** type Fetched = {status: Number | Null, error: String | Null} */

/** type FileBytes = {data64: String} */

// Metadata about a file or directory
/** type FileMetadata = {
 *   size: Number,
 *   modified: {secs_since_epoch: Number, nanos_since_epoch: Number} | Null,
 *   permissions: FilePermissions | Null,
 *   is_hidden: Boolean,
 *   is_readonly: Boolean,
 *   uid: Number | Null,
 *   gid: Number | Null,
 * } */

// Opaque file permissions wrapper
/** type FilePermissions = Number */

/** type FileText = {text: String} */

/** type Files = {files: String[]} */

/** type Found = {pos: Number | Null} */

// A directory entry returned by `read_dir`
/** type FsDirEntry = {
 *   path: HostPathBuf,
 *   name: String,
 *   entry_type: EntryType,
 *   metadata: FileMetadata | Null,
 *   symlink_target_is_dir: Boolean,
 * } */

/** type GlobalState = {state: Dict<Dict<Json>>} */

/** type HelloReply = {client: Number, ordered: String[], attached: Boolean} */

// The manual as the editor shows it, in the read-only buffer named `name`
// (`*Fresh Manual*`): its text as drawn (the escape codes in it hidden, as
// the editor's renderer hides them) and the styles those codes give it.
/** type HelpManual = {name: String, text: String, styles: StyledRange[]} */

// An owned path belonging to some filesystem. The borrowed form is [`HostPath`].
/** type HostPathBuf = String */

/** type Indentation = {tab_size: Number, use_tabs: Boolean} */

// A plain-valued map's values as controls: each entry's, in order, and a
// new entry's. A client hands back the entries' keys and these controls as
// edited; the server reads the values from them.
/** type InlineValues = {values: SettingControl[], blank: SettingControl} */

/** type Installed = {installed: Boolean} */

/** type Killed = {killed: Boolean} */

// A language a document can be set to: its id, its grammar, and its name
// for people.
/** type Language = {language: String, syntax: String | Null, name: String} */

// One hunk from `computeLineDiff`: a maximal run of differing lines.
// Line indices are 0-based; a line is a `\n`-terminated (or final
// unterminated) segment of the input text. `old_count == 0` is a pure
// insertion, `new_count == 0` a pure deletion, both non-zero a
// replacement. Equal regions between hunks are not reported.
/** type LineDiffHunk = {oldStart: Number, oldCount: Number, newStart: Number, newCount: Number} */

// Whether an operation that may be skipped (`ignore_existing`) was made.
/** type Made = {made: Boolean} */

/** type MintedWindow = {id: WindowId} */

// None when the name stands for no file of a known language. `syntax`:
// the grammar its text is highlighted with (none for a language only
// tree-sitter knows).
/** type NamedLanguage = {language: String | Null, syntax: String | Null} */

// What the editor's Enter reads of a language's configuration: whether it
// auto-indents, the language's own indentation patterns
// (`languages.<id>.indent`), and its edit rules (`languages.<id>.edit_rules`).
/** type NewLineConfig = {auto_indent: Boolean, indent: Json, edit_rules: Json[]} */

/** type ParsedKeys = {keys: (String | Null)[], labels: (String | Null)[]} */

// Which platform's rules a path follows.
/** type PathStyle = "Posix" | "Windows" */

/** type PipeOpened = {proc: Number} */

/** type PluginDone = {ok: Boolean} */

// One plugin: its name (its file's, without the extension), its script
// (its imports bundled in), and its strings in the editor's locale
// (`editor.t`'s templates, `%{name}` taking an argument).
/** type PluginSource = {name: String, js: String, strings: Dict<String>} */

/** type PluginState = {state: Dict<Dict<String>>} */

/** type PluginStateSetDone = {ok: Boolean} */

/** type Plugins = {
 *   plugins: PluginSource[],
 *   errors: String[],
 *   data_dir: String,
 *   home_dir: String,
 *   dock_open: Boolean,
 *   locale: String,
 * } */

// The documents `doc.recover` brought text back into: those asked about,
// and the untitled copies beside them that no client shows yet.
/** type Recovered = {docs: UnshownDoc[]} */

// The latest release's notes. Returned by `editor.releaseNotes()`.
/** type ReleaseNotes = {version: String, markdown: String} */

// The latest release's notes as written (none: a build without the
// changelog).
/** type ReleaseNotesReply = {notes: ReleaseNotes | Null} */

/** type ResolvedConfig = {config: Json} */

/** type ScratchToken = {token: String | Null, path: String | Null} */

// A single search match with position and context.
/** type SearchMatch = {
 *   byte_offset: Number,
 *   length: Number,
 *   line: Number,
 *   column: Number,
 *   context: String,
 *   context_offset: Number,
 * } */

/** type SerializedCursor = {position: Number, anchor: Number | Null, sticky_column: Number} */

// Per-file state within a split
/** type SerializedFileState = {
 *   cursor: SerializedCursor,
 *   additional_cursors: SerializedCursor[],
 *   scroll: SerializedScroll,
 *   view_mode: SerializedViewMode,
 *   compose_width: Number | Null,
 *   line_numbers: Boolean | Null | Undefined,
 *   line_wrap: Boolean | Null | Undefined,
 *   virtual_space: VirtualSpaceMode | Null | Undefined,
 *   indentation_guide: Boolean | Null | Undefined,
 *   fold_indicators: Boolean | Null | Undefined,
 *   use_tabs: Boolean | Null | Undefined,
 *   whitespace_indicators: Boolean | Null | Undefined,
 *   tab_indicators: Boolean | Null | Undefined,
 *   highlight_current_line: Boolean | Null | Undefined,
 *   highlight_occurrences: Boolean | Null | Undefined,
 *   paragraph_direction: String | Null | Undefined,
 *   plugin_state: Dict<Json> | Undefined,
 *   folds: SerializedFoldRange[] | Undefined,
 * } */

// Line-based folded range for persistence
/** type SerializedFoldRange = {
 *   header_line: Number,
 *   end_line: Number,
 *   placeholder: String | Null,
 *   header_text: String | Null,
 * } */

/** type SerializedScroll = {top_byte: Number, top_view_line_offset: Number, left_column: Number} */

/** type SerializedViewMode = "Source" | "PageView" */

// A setting's control, as the editor's settings screen holds it. A map's
// `previews` and an array's `rows` are what the screen shows for each
// entry; `editable` says its entries open in an entry editor
// (`settings.entry`). Inside an entry, a map or array is edited as JSON.
/** type SettingControl =
 *   | {kind: "toggle", checked: Boolean, inherited: Boolean}
 *   | {kind: "number", value: Number, min: Number | Null, max: Number | Null, integer: Boolean, percent: Boolean}
 *   | {kind: "dropdown", options: String[], values: String[], selected: Number}
 *   | {kind: "text", value: String, placeholder: String}
 *   | {kind: "text_list", items: String[], integer: Boolean}
 *   | {kind: "dual_list", options: SettingOption[], included: String[], excluded: String[]}
 *   | {kind: "map", entries: SettingEntry[], previews: String[], no_add: Boolean, editable: Boolean, inline: InlineValues | Null}
 *   | {kind: "object_array", items: Json[], rows: SettingRow[], editable: Boolean}
 *   | {kind: "json", text: String}
 *   | {kind: "complex", type_name: String} */

// A map's entry: its key and value.
/** type SettingEntry = {key: String, value: Json} */

// One setting: its JSON pointer, name and description, its control, its
// default, whether the edited layer sets it, the layer its value comes
// from ("system", "user", "project" or "session"), and its section.
/** type SettingItem = {
 *   path: String,
 *   name: String,
 *   description: String | Null,
 *   control: SettingControl,
 *   default: Json | Null,
 *   modified: Boolean,
 *   layer: String,
 *   read_only: Boolean,
 *   nullable: Boolean,
 *   is_null: Boolean,
 *   section: String | Null,
 * } */

// A dual list's option: the value stored, and its name.
/** type SettingOption = {value: String, name: String} */

// An array item's row as the settings screen shows it.
/** type SettingRow = {text: String, detail: String} */

// A value written at a JSON pointer.
/** type SettingWrite = {path: String, value: Json} */

// An entry's fields as items (a map entry's first is its key, `__key__`).
/** type SettingsEntry = {items: SettingItem[], is_new: Boolean, no_delete: Boolean} */

/** type SettingsEntrySaved = {
 *   control: SettingControl,
 *   changes: SettingWrite[],
 *   deletions: String[],
 * } */

// A page of settings: a category of the configuration.
/** type SettingsPage = {
 *   name: String,
 *   display_name: String,
 *   path: String,
 *   description: String | Null,
 *   items: SettingItem[],
 *   subpages: SettingsPage[],
 *   parent: String | Null,
 * } */

/** type SettingsPages = {pages: SettingsPage[], layer: String} */

/** type Signalled = {signalled: Number} */

// `{key: text}`.
/** type Strings = {strings: Dict<String>, rtl: Boolean} */

// A byte range of a text in one style, as the editor's ANSI parser
// (`AnsiParser`) reads the escape codes before it: colours as the plugin
// API writes them (`[r, g, b]`, a named colour, `"Indexed:N"`; none: the
// text's own).
/** type StyledRange = {
 *   start: Number,
 *   end: Number,
 *   fg: TokenColor | Null,
 *   bg: TokenColor | Null,
 *   bold: Boolean,
 *   italic: Boolean,
 *   underline: Boolean,
 *   reverse: Boolean,
 *   strike: Boolean,
 * } */

/** type TermOpened = {term: Number, colors: TermPaneColors} */

// The colors a terminal is drawn in, by every client, and what its
// program is told when it asks (`OSC 10/11/12 ; ?`, `OSC 4 ; n ; ?`), so
// the answer is what shows: the workspace's, with those the program set
// itself (OSC 4/10/11) over them. Each `[r, g, b]`.
/** type TermPaneColors = {
 *   foreground: [Number, Number, Number],
 *   background: [Number, Number, Number],
 *   palette: [Number, Number, Number][],
 * } */

// The facts of the server's process and its host: a client in another
// process reads none of them as its own.
/** type TermProcesses = {
 *   process: Number,
 *   pid: Number | Null,
 *   foreground: Number | Null,
 *   tty: String | Null,
 *   master_fd: Number | Null,
 * } */

// Bytes of a document, in order: its UTF-8 runs (strings) and the bytes
// that are part of no character (numbers).
/** type Text = (String | Number)[] */

// Color carried by a `ViewTokenStyle`. Untagged so JSON plugins can
// keep passing `[r, g, b]` arrays, while richer themes can use named
// ANSI colors (`"Red"`, `"LightGreen"`, `"Default"`) or theme keys
// (`"editor.diff_remove_bg"`). The renderer resolves named/theme
// strings against the active theme at draw time; unknown strings
// fall through to the terminal's default color.
//
// A 256-color palette value is written as `"Indexed:N"` (N from 0 to
// 255).
/** type TokenColor = [Number, Number, Number] | String */

/** type Unnamed = {kept: UnnamedText[]} */

/** type UnnamedText = {id: String, text: String | Null, place: String} */

/** type Unsaved = {version: Number, ranges: [Number, Number][]} */

/** type Unshown = {docs: UnshownDoc[]} */

/** type UnshownDoc = {
 *   doc: Number,
 *   path: String | Null,
 *   untitled: Number | Null,
 *   copy_of: String | Null,
 * } */

// None: nothing is kept for the file (or it is one the editor keeps none
// for: `ephemeral_file_patterns`).
/** type ViewState = {state: SerializedFileState | Null} */

// Where the cursor may move beyond the end of a line (virtual space).
/** type VirtualSpaceMode = "off" | "block" | "on" */

// One entry a walk reported: `WalkEntry`, owning its path.
/** type Walked = {path: HostPathBuf, rel: String, entry_type: EntryType, metadata: FileMetadata} */

/** type Watching = {watch: Number} */

// A window's id: the durable identity (`ws-…`) of its workspace — a
// project-rooted unit of editor state (file tree, language servers,
// splits, buffers) the user switches between as a whole. It is unique
// across processes and machines and kept across restarts, so it still
// names the same workspace after the editor comes back.
/** type WindowId = String */

/** type WindowState = {state: Dict<Dict<Json>>} */

/** type WorkspaceOpened = {workspace: Json} */

// The trust of the project a `workspace.trust_ask` is about, now.
/** type WorkspaceTrustAsked = {level: String} */
