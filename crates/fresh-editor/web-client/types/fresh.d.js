// Types shared by the web client's modules, for the inty checker
// (`../typecheck.sh`). Declarations only: nothing here runs.

// An edit primitive over byte offsets (ot.js); an edit is a sequence of them.
/** type Op = {t: "ins", pos: Number, text: String} | {t: "del", pos: Number, len: Number} */
// The server sends an insert's text as `{raw: [byte]}` when it is not UTF-8
// (a binary file read again): see `onEvent`.
// An op as a document's log has it: with the newlines it inserted or
// deleted (`doc.ops`).
/** type LoggedOp =
 *   | {t: "ins", pos: Number, text: String, nl: Number}
 *   | {t: "del", pos: Number, len: Number, nl: Number}
 */

// A JSON value: what a plugin hands the client to pass on as it is, and
// what the client hands a plugin's handler as the editor would (a hook's
// arguments).
/** type Json = Null | Boolean | Number | String | Json[] | Dict<Json> */
// A widget panel's event, as its plugin's `widget_event` hook hears it.
/** type WidgetEvent = {
 *   window_id: Number,
 *   panel_id: Number,
 *   widget_key: String,
 *   event_type: String,
 *   payload: Json,
 *   focus_key: String,
 * } */

// A plugin's widget panel as this client's widget runtime reads it
// (widget_spec.js, from `plugins/lib/widgets.ts`' builders): the kinds the
// orchestrator and workboard plugins use. `key` is "" for a widget given none.
/** type WSpec =
 *   | {kind: "row", key: String, children: WSpec[], wrap: Boolean, justifyEnd: Boolean}
 *   | {kind: "col", key: String, children: WSpec[]}
 *   | {kind: "hintBar", key: String, entries: WHint[]}
 *   | {kind: "label", key: String, text: String, segments: WSegment[], style: Style | Null, labelWidth: Number, wrap: Boolean, elide: String, role: String}
 *   | {kind: "raw", key: String, entries: Entry[]}
 *   | {kind: "toggle", key: String, checked: Boolean, label: String, labelFirst: Boolean, labelWidth: Number, disabled: Boolean, indeterminate: Boolean}
 *   | {kind: "dropdown", key: String, options: String[], selectedIndex: Number, label: String, labelWidth: Number, placeholder: String}
 *   | {kind: "radio", key: String, options: String[], selectedIndex: Number, label: String, labelWidth: Number}
 *   | {kind: "button", key: String, label: String, intent: String, disabled: Boolean, focusable: Boolean, bare: Boolean, fullWidth: Boolean, style: Style | Null, hoverStyle: Style | Null}
 *   | {kind: "spacer", key: String, cols: Number, flex: Boolean}
 *   | {kind: "divider", key: String, ch: String, style: Style | Null}
 *   | {kind: "list", key: String, items: Entry[], itemSpecs: WSpec[], itemKeys: String[], selectedIndex: Number, visibleRows: Number, focusable: Boolean, typeAhead: Boolean}
 *   | {kind: "tree", key: String, nodes: WNode[], itemKeys: String[], selectedIndex: Number, visibleRows: Number, expandedKeys: String[], checkable: Boolean, itemHeight: Number, cardBorders: Boolean, indentCols: Number, toggleOnClick: Boolean}
 *   | {kind: "text", key: String, value: String, cursorByte: Number, label: String, placeholder: String, rows: Number, minRows: Number, maxRows: Number, fieldWidth: Number, fullWidth: Boolean, completions: String[], labelWidth: Number, readOnly: Boolean, combo: Boolean, markdown: Boolean}
 *   | {kind: "labeledSection", key: String, label: String, child: WSpec, widthPct: Number, widthCols: Number, hoverStyle: Style | Null}
 *   | {kind: "board", key: String, columns: WColumn[], selected: String}
 *   | {kind: "overlay", key: String, child: WSpec} */
// A board's column: its key (what `move` names it by), its heading, the
// theme key of the rule under it ("" for the border's colour), what an
// empty one says, and its cards.
/** type WColumn = {
 *   key: String,
 *   heading: Entry,
 *   accent: String,
 *   emptyText: String,
 *   cards: WCard[],
 * } */
// A board's card: its key (unique on the board), its lines, and whether
// it can be dragged to another place.
/** type WCard = {key: String, lines: Entry[], draggable: Boolean} */
// A tree's node: its row, how deep it is, whether it has children, its
// check box (none: no box), the rows under it, and the plugin's action of
// its hover `⋯` (none: none).
/** type WNode = {
 *   text: Entry,
 *   depth: Number,
 *   hasChildren: Boolean,
 *   flush: Boolean,
 *   draggable: Boolean,
 *   checked: Boolean | Null,
 *   extraLines: Entry[],
 *   action: String | Null,
 * } */
/** type WHint = {keys: String, label: String} */
/** type WSegment = {text: String, style: Style | Null} */

// A floating panel's mount (floating.js): `mountFloatingWidget`'s
// arguments after the spec, as the server takes them (`WidgetFloat`).
/** type FloatArgs = {
 *   width_pct: Number,
 *   height_pct: Number,
 *   dock: Boolean,
 *   focus_marker: Boolean,
 *   title: String | Null,
 *   closable: Boolean,
 *   start_blurred: Boolean,
 *   mode: String | Null,
 *   label_align: String | Null,
 * } */

// The editor's plugins' own values (js/boundary/plugin_scope.js): a
// plugin's scope (its `globalThis`), a function of its, what it names a
// handler by (its name, or the function), and the names its handlers
// given as functions are kept under.
/** nominal type PluginScope = {} */
/** nominal type PluginFunction = {} */
/** nominal type HandlerRef = {} */
/** nominal type HandlerNames = {} */
// A plugin's buffer group's layout (`createBufferGroup`): splits ("h":
// side by side) of panels, each named, scrollable or of a fixed height in
// rows, showing a file, a buffer, or (neither) a buffer of the group's own.
/** type GroupPanel = {id: String, bufferId: Number | Null, path: String | Null} */
/** type GroupLayout =
 *   | {type: "split", direction: String, ratio: Number, first: GroupLayout, second: GroupLayout}
 *   | {type: "scrollable", panel: GroupPanel}
 *   | {type: "fixed", panel: GroupPanel, height: Number} */

// A window as the editor's `listWindows` gives it (`WindowInfo`): a
// workspace, its project (the repository it is a worktree of, else its
// root), and `remote` for one on another machine (else undefined).
/** type WindowInfo = {
 *   id: Number,
 *   stable_id: String,
 *   label: String,
 *   root: String,
 *   project_path: String,
 *   remote: RemoteBackend?,
 * } */
// The latest release's notes, as the editor compiled them in
// (`releaseNotes`, `release.notes`): its version, and its notes in
// markdown.
/** type ReleaseNotes = {version: String, markdown: String} */
// The editor's manual (`help.manual`): the name of the buffer the editor
// shows it in, its text as drawn, and the styles its escape codes give
// byte ranges of it (colours as a plugin's overlay writes them).
/** type StyledRange = {
 *   start: Number,
 *   end: Number,
 *   fg: Color | Null,
 *   bg: Color | Null,
 *   bold: Boolean,
 *   italic: Boolean,
 *   underline: Boolean,
 *   reverse: Boolean,
 *   strike: Boolean,
 * } */
/** type HelpManual = {name: String, text: String, styles: StyledRange[]} */
// The editor's Settings, as its settings screen builds them (the server's
// settings_ui.rs: `settings.pages`, `settings.entry`, `settings.entry_save`,
// `settings.save`): pages of settings, each with its control.
/** type SettingsPages = {pages: SettingsPage[], layer: String} */
/** type SettingsPage = {
 *   name: String,
 *   display_name: String,
 *   path: String,
 *   description: String | Null,
 *   items: SettingItem[],
 *   subpages: SettingsPage[],
 *   parent: String | Null,
 * } */
/** type SettingItem = {
 *   path: String,
 *   name: String,
 *   description: String | Null,
 *   control: SettingControl,
 *   default: Json,
 *   modified: Boolean,
 *   layer: String,
 *   read_only: Boolean,
 *   nullable: Boolean,
 *   is_null: Boolean,
 *   section: String | Null,
 * } */
/** type SettingEntry = {key: String, value: Json} */
/** type SettingOption = {value: String, name: String} */
/** type SettingRow = {text: String, detail: String} */
/** type SettingWrite = {path: String, value: Json} */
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
 *   | {kind: "complex", type_name: String}
 */
// A plain-valued map's values as controls, edited in its rows: each
// entry's, in order, and a new entry's (handed back with the keys).
/** type InlineValues = {values: SettingControl[], blank: SettingControl} */
// An entry's fields (a map entry's first is its key, `__key__`).
/** type SettingsEntry = {items: SettingItem[], is_new: Boolean, no_delete: Boolean} */
// A setting or entry field as edited: its control, and whether it is left
// unset (inherited).
/** type SettingEdit = {path: String, control: SettingControl, is_null: Boolean} */
// An entry editor of those open one over another: the field of the one
// below holding its entry ("" for the first: the setting's own), the
// entry's index there (none: a new one), and its fields as edited.
/** type EntryLevel = {field: String, entry: Number | Null, items: SettingEdit[]} */
/** type SettingsEntrySaved = {
 *   control: SettingControl,
 *   changes: SettingWrite[],
 *   deletions: String[],
 * } */
// A suggestion a plugin gives its prompt (`setPromptSuggestions`): its
// text, and the value it puts in the input (none: its text).
/** type PromptSuggestion = {
 *   id: String?,
 *   text: String,
 *   value: String?,
 *   description: String?,
 *   keybinding: String?,
 * } */

// A style as a plugin gives it (the editor's `OverlayOptions`): a
// virtual buffer entry's, an inline overlay's, a virtual line's part.
/** type PluginStyle = {
 *   fg: Color | Null | Undefined,
 *   bg: Color | Null | Undefined,
 *   bold: Boolean | Null | Undefined,
 *   italic: Boolean | Null | Undefined,
 *   underline: Boolean | Null | Undefined,
 *   strikethrough: Boolean | Null | Undefined,
 *   extendToLineEnd: Boolean | Null | Undefined,
 *   reversed: Boolean | Null | Undefined,
 *   url: String | Null | Undefined,
 * } */
// A namespace's overlay's options, as a plugin gives them (`addOverlay`):
// its style's, and where it is drawn (`composeOnly`: only in a composing
// split; `fgOnCollisionOnly`: its colour only where another overlay's
// background is).
/** type PluginOverlay = {
 *   fg: Color | Null | Undefined,
 *   bg: Color | Null | Undefined,
 *   bold: Boolean | Null | Undefined,
 *   italic: Boolean | Null | Undefined,
 *   underline: Boolean | Null | Undefined,
 *   strikethrough: Boolean | Null | Undefined,
 *   extendToLineEnd: Boolean | Null | Undefined,
 *   reversed: Boolean | Null | Undefined,
 *   url: String | Null | Undefined,
 *   composeOnly: Boolean | Null | Undefined,
 *   fgOnCollisionOnly: Boolean | Null | Undefined,
 * } */
// A virtual line's options, as a plugin gives them (`addVirtualLine`):
// its style's, its text's styled parts, its glyph in the gutter (in
// `gutterColor`), and whether only a composing split draws it.
/** type VirtualLineOptions = {
 *   fg: Color | Null | Undefined,
 *   bg: Color | Null | Undefined,
 *   bold: Boolean | Null | Undefined,
 *   italic: Boolean | Null | Undefined,
 *   underline: Boolean | Null | Undefined,
 *   strikethrough: Boolean | Null | Undefined,
 *   extendToLineEnd: Boolean | Null | Undefined,
 *   reversed: Boolean | Null | Undefined,
 *   url: String | Null | Undefined,
 *   composeOnly: Boolean | Null | Undefined,
 *   textOverlays: TextOverlay[] | Null | Undefined,
 *   gutterGlyph: String | Null | Undefined,
 *   gutterColor: Color | Null | Undefined,
 * } */
// Virtual text's options, as a plugin gives them
// (`addVirtualTextStyled`): its style's, the column it pads to, and
// whether only a composing split draws it.
/** type VirtualTextOptions = {
 *   fg: Color | Null | Undefined,
 *   bg: Color | Null | Undefined,
 *   bold: Boolean | Null | Undefined,
 *   italic: Boolean | Null | Undefined,
 *   underline: Boolean | Null | Undefined,
 *   strikethrough: Boolean | Null | Undefined,
 *   extendToLineEnd: Boolean | Null | Undefined,
 *   reversed: Boolean | Null | Undefined,
 *   url: String | Null | Undefined,
 *   composeOnly: Boolean | Null | Undefined,
 *   padToColumn: Number | Null | Undefined,
 * } */
// A soft break's prefix, as a plugin gives it (`addSoftBreak`): its text
// and the few style fields the editor reads there.
/** type SoftBreakPrefix = {
 *   text: String | Null | Undefined,
 *   fg: Color | Null | Undefined,
 *   bg: Color | Null | Undefined,
 *   bold: Boolean | Null | Undefined,
 *   italic: Boolean | Null | Undefined,
 * } */
// A styled byte range of a virtual line's or a conceal's text, as a
// plugin gives it (`VirtualLineTextOverlay`): its range, and its style's
// fields as a `PluginStyle`'s are.
/** type TextOverlay = {
 *   start: Number,
 *   end: Number,
 *   fg: Color | Null | Undefined,
 *   bg: Color | Null | Undefined,
 *   bold: Boolean | Null | Undefined,
 *   italic: Boolean | Null | Undefined,
 *   underline: Boolean | Null | Undefined,
 *   strikethrough: Boolean | Null | Undefined,
 *   extendToLineEnd: Boolean | Null | Undefined,
 *   reversed: Boolean | Null | Undefined,
 *   url: String | Null | Undefined,
 * } */
// A plugin's virtual buffer entry as the editor lays it out
// (`TextPropertyEntry`, normalized: wasm.js `normalizeEntries`), with its
// inline overlays in bytes of its text.
/** type LaidEntry = {
 *   text: String,
 *   properties: Dict<Json>,
 *   style: PluginStyle | Undefined,
 *   inlineOverlays: LaidOverlay[] | Undefined,
 * } */
/** type LaidOverlay = {
 *   start: Number,
 *   end: Number,
 *   style: PluginStyle,
 *   properties: Dict<Json> | Undefined,
 * } */
// A virtual buffer as a plugin asks for one (`createVirtualBuffer`,
// `createVirtualBufferInSplit`, `createVirtualBufferInExistingSplit`):
// the editor's options, each but the name optional.
/** type VirtualBufferOptions = {
 *   name: String,
 *   entries: PluginValue[] | Null | Undefined,
 *   mode: String | Null | Undefined,
 *   readOnly: Boolean | Null | Undefined,
 *   editingDisabled: Boolean | Null | Undefined,
 *   showLineNumbers: Boolean | Null | Undefined,
 *   showCursors: Boolean | Null | Undefined,
 *   scrollable: Boolean | Null | Undefined,
 *   lineWrap: Boolean | Null | Undefined,
 *   panelId: String | Null | Undefined,
 *   role: String | Null | Undefined,
 *   direction: String | Null | Undefined,
 *   ratio: Number | Null | Undefined,
 *   before: Boolean | Null | Undefined,
 *   splitId: Number | Null | Undefined,
 *   initialCursorLine: Number | Null | Undefined,
 *   hiddenFromTabs: Boolean | Null | Undefined,
 *   indentationGuide: Boolean | Null | Undefined,
 *   background: Boolean | Null | Undefined,
 *   highlightCurrentLine: Boolean | Null | Undefined,
 * } */
// The buffer a plugin's virtual buffer is, and the split showing it (none:
// it is shown in none).
/** type CreatedBuffer = {bufferId: Number, splitId: Number | Null} */
// A buffer as the editor's `listBuffers` describes it.
/** type BufferInfo = {
 *   id: Number,
 *   window_id: Number,
 *   path: String,
 *   name: String,
 *   modified: Boolean,
 *   length: Number,
 *   line_count: Number | Null,
 *   is_virtual: Boolean,
 *   is_terminal: Boolean,
 *   editing_disabled: Boolean,
 *   view_mode: String,
 *   is_composing_in_any_split: Boolean,
 *   compose_width: Number | Null,
 *   language: String,
 *   is_preview: Boolean,
 *   splits: Number[],
 *   tab_size: Number,
 *   use_tabs: Boolean,
 * } */
// The editor as its `describeWorkspace` describes it: its window, every
// window, and its panes, each with its place and size in cells.
/** type WorkspaceDescription = {
 *   cwd: String,
 *   windowId: Number,
 *   stableId: String,
 *   windows: WindowInfo[],
 *   panes: PaneDescription[],
 *   activeSplitId: Number,
 * } */
/** type PaneDescription = {
 *   splitId: Number,
 *   bufferId: Number,
 *   kind: String,
 *   label: String | Null,
 *   path: String | Null,
 *   name: String,
 *   active: Boolean,
 *   modified: Boolean,
 *   x: Number,
 *   y: Number,
 *   width: Number,
 *   height: Number,
 * } */
// The editor's configuration (`config.get`) as the client reads it: the
// estimated line length, and each plugin's settings; the plugins read the
// whole of it (`getConfig`).
/** type EditorConfig = {
 *   editor: {
 *     estimated_line_length: Number,
 *     status_bar: {left: String[], right: String[], separator: String},
 *   },
 *   file_browser: {show_hidden: Boolean},
 *   plugins: Dict<{settings: Dict<Json> | Undefined}>,
 * } */

// The editor's hooks this client fires (`editor.on`), each with what its
// handlers are given, as the editor gives it.
/** type HookEvent =
 *   | {hook: "buffer_activated", args: BufferPathArgs}
 *   | {hook: "buffer_deactivated", args: {buffer_id: Number}}
 *   | {hook: "after_file_open", args: BufferPathArgs}
 *   | {hook: "after_file_save", args: BufferPathArgs}
 *   | {hook: "after_file_revert", args: BufferPathArgs}
 *   | {hook: "buffer_closed", args: BufferPathArgs}
 *   | {hook: "buffer_modified", args: {buffer_id: Number, window_id: Number}}
 *   | {hook: "after_insert", args: AfterInsertArgs}
 *   | {hook: "after_delete", args: AfterDeleteArgs}
 *   | {hook: "cursor_moved", args: CursorMovedArgs}
 *   | {hook: "viewport_changed", args: ViewportArgs}
 *   | {hook: "lines_changed", args: LinesChangedArgs}
 *   | {hook: "buffer_group_closed", args: {group_id: Number, window_id: Number}}
 *   | {hook: "prompt_changed", args: {prompt_type: String, input: String}}
 *   | {hook: "prompt_selection_changed", args: {prompt_type: String, selected_index: Number}}
 *   | {hook: "prompt_confirmed", args: {prompt_type: String, input: String, selected_index: Number | Null}}
 *   | {hook: "prompt_cancelled", args: {prompt_type: String, input: String}}
 *   | {hook: "path_changed", args: {handle: Number, path: String, kind: String}}
 *   | {hook: "diagnostics_updated", args: {uri: String, count: Number}}
 *   | {hook: "lsp_references", args: LspListedArgs}
 *   | {hook: "lsp_implementation", args: LspListedArgs}
 *   | {hook: "widget_event", args: WidgetEvent}
 *   | {hook: "chrome_focus_changed", args: ChromeFocusArgs}
 *   | {hook: "active_window_changed", args: {previous_id: Number, active_id: Number}}
 *   | {hook: "resize", args: {width: Number, height: Number}}
 *   | {hook: "mouse_click", args: MouseClickArgs}
 *   | {hook: "confirm_result", args: {id: String, button_id: String}}
 *   | {hook: "focus_gained", args: {}}
 *   | {hook: "config_changed", args: {}}
 *   | {hook: "plugins_loaded", args: {}}
 *   | {hook: "editor_initialized", args: {}}
 *   | {hook: "after_file_explorer_change", args: {path: String}}
 *   | {hook: "ready", args: {}}
 *   | {hook: "window_created", args: {id: Number, label: String, root: String}}
 *   | {hook: "window_closed", args: {id: Number}}
 *   | {hook: "window_interaction", args: {window_id: Number}}
 *   | {hook: "workspace_server_event", args: {event: ServerEvent}} */
// Where the keyboard is (`region`: "editor", "explorer", "dock" or
// "section"; for a section, its plugin and panel).
/** type ChromeFocusArgs = {
 *   window_id: Number,
 *   region: String,
 *   plugin: String | Null,
 *   panel_id: Number | Null,
 * } */
// A press in a buffer's split: in cells from the page's corner, the
// button ("left", "right", "middle"), "shift" or "", the split's text's
// corner, and the buffer's line and byte column pressed (none: on no
// text, as on a composite).
/** type MouseClickArgs = {
 *   column: Number,
 *   row: Number,
 *   button: String,
 *   modifiers: String,
 *   content_x: Number,
 *   content_y: Number,
 *   buffer_id: Number,
 *   buffer_row: Number | Null,
 *   buffer_col: Number | Null,
 * } */
// A line hunk between a baseline and a text (`diffAgainstBaseline`).
/** type LineDiffHunk = {oldStart: Number, oldCount: Number, newStart: Number, newCount: Number} */
// A text diffed against a baseline: the hunks, and the version of the
// text diffed.
/** type DiffBaselineResult = {revision: Number, fidelity: String, hunks: LineDiffHunk[]} */
// A buffer and its file's path ("": none).
/** type BufferPathArgs = {buffer_id: Number, path: String} */
/** type AfterInsertArgs = {
 *   buffer_id: Number,
 *   window_id: Number,
 *   position: Number,
 *   text: String,
 *   affected_start: Number,
 *   affected_end: Number,
 *   start_line: Number,
 *   end_line: Number,
 *   lines_added: Number,
 * } */
/** type AfterDeleteArgs = {
 *   buffer_id: Number,
 *   window_id: Number,
 *   start: Number,
 *   end: Number,
 *   deleted_text: String,
 *   affected_start: Number,
 *   deleted_len: Number,
 *   start_line: Number,
 *   end_line: Number,
 *   lines_removed: Number,
 * } */
/** type CursorMovedArgs = {
 *   buffer_id: Number,
 *   cursor_id: Number,
 *   old_position: Number,
 *   new_position: Number,
 *   line: Number,
 *   text_properties: Dict<Json>[],
 * } */
// A split's view: its buffer, top byte and line (null: not known), and
// its size in cells.
/** type ViewportArgs = {
 *   split_id: Number,
 *   buffer_id: Number,
 *   window_id: Number,
 *   top_byte: Number,
 *   top_line: Number | Null,
 *   width: Number,
 *   height: Number,
 * } */
// Lines offered to the plugins (`lines_changed`), of the buffer's version
// `epoch`, each with its region and table roles where the syntax knows
// them (absent: not known).
/** type LinesChangedArgs = {
 *   buffer_id: Number,
 *   lines: LineInfo[],
 *   epoch: Number,
 *   is_composing_in_any_split: Boolean,
 * } */
/** type LineInfo = {
 *   line_number: Number,
 *   byte_start: Number,
 *   byte_end: Number,
 *   content: String,
 *   region: RegionPart?,
 *   table: {role: TableRole, first_row: Boolean, last: Boolean}?,
 * } */
// The references or implementations of a symbol a language server listed,
// each place 1-based.
/** type LspListedArgs = {
 *   symbol: String,
 *   locations: {file: String, line: Number, column: Number}[],
 * } */

// A colour as plugins and themes give it: a theme key ("syntax.keyword"), a
// CSS colour, a colour name, "Indexed:N", or [r, g, b].
/** type Color = String | Number[] */

// A style as drawn: CSS colours (null for none) and attributes. `mono` is
// inline code; `markup` a document's markup shown as written (on a line
// holding a cursor), drawn dim; `wavy` a diagnostic's underline colour;
// `reverse` swaps the colours; `url`: the text is a link to it.
/** type Drawn = {
 *   fg: String | Null,
 *   bg: String | Null,
 *   bold: Boolean,
 *   italic: Boolean,
 *   underline: Boolean,
 *   strike: Boolean,
 *   mono: Boolean,
 *   reverse: Boolean,
 *   url: String | Null,
 *   markup: Boolean,
 *   wavy: String | Null,
 * } */

// A marker where it is now (markers.js): its id and its range in bytes.
/** type PlacedMarker = {id: Number, start: Number, end: Number} */

// A bracket on a line (brackets.js): its UTF-16 index and character.
/** type Bracket = {k: Number, c: String} */

// What a view's layout is made with (view.js `layoutOpts`; layout.js):
// the view's mode, wrapping and width, tab stop, carets (bytes),
// folds (line ranges) and whitespace setting, a line's syntax spans, the
// decorated style at a byte, and the background an overlay or the syntax
// carries to a row's end at a byte (none: no fill).
/** type LayoutOptions = {
 *   syntax: (Number) => Span[],
 *   mode: String,
 *   wrap: Boolean,
 *   width: Number,
 *   tab: Number,
 *   cursors: Number[],
 *   folds: Range[],
 *   whitespace: Boolean,
 *   extendAt: (Number, Number) => String | Null,
 *   decoStyle: (Number, Number, Number, Drawn) => Drawn,
 *   styleAt: (Number, Number, Number) => Drawn,
 *   styleAtByte: (Number) => Drawn,
 * } */

// A drawn cell of a row (layout.js): its text (one cluster, or a tab),
// the byte it stands for (none: text that is not the buffer's), its style
// and columns.
/** type Cell = {ch: String, src: Number | Null, style: Drawn, w: Number} */

// A syntax span of a line: UTF-16 [s, e) and its finished style.
/** type Span = {s: Number, e: Number, style: Drawn} */

// ---------------------------------------------------------------- syntax

// A line's roles as the syntax engine found them while parsing (hl.js,
// `lineRoles`): unknown (not parsed exactly yet, or touched by an edit it
// has not answered), or its part in an embedded region (a Markdown fence:
// the opening line, a line inside, the closing line, or none) and its line
// of a table (none: in no table). `firstRow`: the table's first data row;
// `last`: its last line.
/** type RegionPart = "open" | "body" | "close" | "none" */
/** type TableRole = "header" | "delimiter" | "row" */
/** type TableLine = {role: TableRole, firstRow: Boolean, last: Boolean} */
/** type LineRoles =
 *   | {kind: "unknown"}
 *   | {kind: "known", region: RegionPart, table: TableLine | Null} */

// Rows of a plugin's buffer that carry code (`setSyntaxRegions`): bytes
// [start, end) from a row's first byte to just past a row's newline, the
// language (a token such as "rust" or a path such as "src/main.rs"; it
// only picks the grammar), the bytes at each row's start that are not code
// (a diff's `+`), and the parse streams the rows feed, the first colouring
// them (empty: stream 0). Regions sharing a stream continue one parse
// across the rows between them (the two sides of a hunk).
/** type SyntaxRegion = {
 *   start: Number,
 *   end: Number,
 *   language: String,
 *   prefix: Number,
 *   streams: Number[],
 * } */
// What became of a declared region: coloured; kept but left as styled (no
// grammar claims its language); dropped, as it overlaps the region before
// it or is empty.
/** type RegionStatus = "kept" | "unknown-language" | "overlaps" | "empty" */

// A plugin's grammar (`registerGrammar`, grammars.js): its language, its
// `.sublime-syntax` YAML, the file extensions it colours (no dot) and the
// name its syntax goes by in the built set.
/** type Grammar = {language: String, source: String, extensions: String[], syntax: String} */
// A grammar as the grammar worker builds it: the name it is reported by.
/** type GrammarSource = {name: String, source: String} */
// What the grammar worker is told (grammar-worker.js), and answers.
/** type ToGrammarWorker =
 *   | {kind: "start", module: WebAssemblyModule, packdump: Uint8Array}
 *   | {kind: "build", id: Number, grammars: GrammarSource[]} */
/** type FromGrammarWorker =
 *   | {kind: "built", id: Number, packdump: Uint8Array}
 *   | {kind: "failed", id: Number, why: String} */

// A byte range [start, end).
/** type Range = {start: Number, end: Number} */
// A fold hiding a line, and the last line it keeps.
/** type Hidden = {fold: Range, keep: Number} */
// A screen place: row and column.
/** type XY = {r: Number, x: Number} */
// Mouse presses in a row: the last one's time and client place, and how
// many there were.
/** type Clicks = {t: Number, x: Number, y: Number, n: Number} */
// A block selection's corner: a line and a screen column (perhaps past
// the line's end).
/** type Corner = {line: Number, col: Number} */
// A view's options: its compose width in columns (none: the pane's),
// whether lines wrap, and whether line numbers show (`lineNumbersPinned`:
// as the user chose, over its buffer's default); `currentLine`: whether the
// cursor's line is highlighted, when its buffer's plugin said (none: the
// setting); `columnGuides`: a plugin's guide columns (`setLayoutHints`).
/** type ViewOptions = {
 *   composeWidth: Number | Null,
 *   wrap: Boolean,
 *   lineNumbers: Boolean,
 *   lineNumbersPinned: Boolean,
 *   cursors: Boolean,
 *   scrollable: Boolean,
 *   currentLine: Boolean[],
 *   columnGuides: Number[],
 * } */

// A buffer's held lines (a BufferHandle's lines()): their text, their byte
// starts, and the document line of the first (null without a line index).
/** type HeldLines = {lines: String[], starts: Number[], firstLine: Number | Null} */

// ---------------------------------------------------------------- records
//
// A record lists every field, at each place one is made. Only a field that
// may have no value is nullable (`T | Null`, written `null`); any other has
// a real default (`bold: false`, `when: "always"`). No spread overrides a
// field of one.

// ---------------------------------------------------------------- decorations
// (host.js's DecorationSet). `when` is "always", or the view mode a
// decoration applies in ("source" or "compose").

// A decoration's style: its colours (none: the text's own) and the
// attributes it turns on. `mono` is inline code;
// `extendToLineEnd` carries an overlay's background to the row's end;
// `reverse` swaps the colours; `url` makes the text a link.
/** type Style = {
 *   fg: Color | Null,
 *   bg: Color | Null,
 *   bold: Boolean,
 *   italic: Boolean,
 *   underline: Boolean,
 *   strike: Boolean,
 *   mono: Boolean,
 *   extendToLineEnd: Boolean,
 *   reverse: Boolean,
 *   url: String | Null,
 * } */

// `mark`: the line is marked on the scrollbar in the style's background;
// `above`: drawn over the selection and the occurrence highlight.
/** type OverlayOptions = {when: String, mark: Boolean, above: Boolean} */

// `side`: "before" or "after" the character at the position; `edge`: at the
// row's right edge instead.
/** type InlineOptions = {style: Style, side: String, edge: Boolean, when: String} */

// A whole row of text above or below a line; rows at one line go by `order`.
/** type LineOptions = {text: String, style: Style, above: Boolean, order: Number, when: String} */

/** type GutterOptions = {glyph: String, color: Color, title: String} */

// The decorations a buffer holds (js/decor.js), each in a plugin's
// namespace `ns`: the options above, placed. An overlay's
// `fgOnCollision`: its foreground only where the text's own is the
// background's colour (the editor's `fgOnCollisionOnly`).
/** type Overlay = {
 *   ns: String,
 *   start: Number,
 *   end: Number,
 *   style: Style,
 *   when: String,
 *   mark: Boolean,
 *   above: Boolean,
 *   fgOnCollision: Boolean,
 * } */
// Part of a drawn text styled (bytes [start, end) of it).
/** type TextPart = {start: Number, end: Number, style: Style} */
// A conceal: the range drawn as `text` (its `parts` styled), active while
// a cursor is in `scope` (`ifCursorIn`), else while none is (no scope:
// always), as the editor's `activation`.
/** type Conceal = {
 *   ns: String,
 *   start: Number,
 *   end: Number,
 *   text: String,
 *   parts: TextPart[],
 *   scope: Range | Null,
 *   ifCursorIn: Boolean,
 *   when: String,
 * } */
// A row break before byte `pos` (a space there is consumed), the next row
// indented `indent` columns with `prefix` drawn in them; active as a
// conceal is.
/** type SoftBreak = {
 *   ns: String,
 *   pos: Number,
 *   indent: Number,
 *   prefix: {text: String, style: Style}[],
 *   scope: Range | Null,
 *   ifCursorIn: Boolean,
 *   when: String,
 * } */
// A plugin's marker (`createMarker`): a range kept by its key.
// `payload`: whatever value the plugin gave, handed back to it as given.
/** nominal type PluginValue = {} */
/** type PluginMarker = {key: String, start: Number, end: Number, payload: PluginValue | Null} */
// A plugin's value as what it is (js/boundary/plugin_scope.js `viewOf`):
// what a plugin gives where the editor's API takes any value (a buffer
// group's layout, a document line), read here as the editor reads it.
/** type PluginValueView =
 *   | {kind: "none"}
 *   | {kind: "boolean", value: Boolean}
 *   | {kind: "number", value: Number}
 *   | {kind: "string", value: String}
 *   | {kind: "list", items: PluginValue[]}
 *   | {kind: "object", fields: Dict<PluginValue>}
 *   | {kind: "other"} */
// `spaced`: set off from the text by a space as the editor spaces a
// plugin's virtual text; `pad`: drawn at its row's end, padded to that
// column.
/** type InlineText = {
 *   ns: String,
 *   pos: Number,
 *   text: String,
 *   style: Style,
 *   side: String,
 *   edge: Boolean,
 *   spaced: Boolean,
 *   pad: Number | Null,
 *   when: String,
 * } */
/** type VirtualLine = {
 *   ns: String,
 *   pos: Number,
 *   text: String,
 *   style: Style,
 *   parts: TextPart[],
 *   above: Boolean,
 *   order: Number,
 *   when: String,
 *   glyph: GutterGlyph[],
 * } */
// A program's picture over a buffer's rows (`placeProgramImage`): its
// image (an object URL), the cells it takes, whether it covers its line's
// own row too (then it steps aside while a cursor is on the line), and
// whether only a compose view draws it (as it does its blank lines); as
// shown, at its line's place.
/** type PlacedPicture = {
 *   url: String,
 *   cols: Number,
 *   rows: Number,
 *   overLine: Boolean,
 *   compose: Boolean,
 * } */
/** type ShownPicture = {pos: Number, picture: PlacedPicture} */
// A picture a program drew, as a plugin's handle keeps it: its image (an
// object URL), its size in cells, and whether it was placed.
/** type ProgramImage = {url: String, cols: Number, rows: Number, placed: Boolean} */
// A virtual line's mark in the gutter (at most one): its text and colour
// (none: the line numbers').
/** type GutterGlyph = {text: String, color: Color | Null} */
// What a line is in a document (the editor's `DocumentLine`, as a plugin
// declares it, checked): its block's `kind`, whether it `continues` the
// block above, a heading's `level`, an item's or a quote's `depth`, an
// item's `marker`, a code block's `lang`, a table line's `row` ("header",
// "delimiter", "body"; "": none) with the delimiter row's `align` and a
// row's `cells`, and its markup (`text`: drawn in its place; "": nothing);
// an image's file (`src`; "": none) and text (`alt`), a code block's
// drawing (a list of at most one: rows of text a program drew).
/** type DocMarkup = {start: Number, end: Number, text: String} */
/** type DrawnRow = {text: String, parts: TextPart[]} */
/** type DocDrawing = {title: String, rows: DrawnRow[]} */
/** type DocDeclaration = {
 *   kind: String,
 *   continues: Boolean,
 *   level: Number,
 *   depth: Number,
 *   indent: Number,
 *   underlines: Number,
 *   marker: String,
 *   lang: String,
 *   row: String,
 *   align: (String | Null)[],
 *   cells: Range[],
 *   markup: DocMarkup[],
 *   src: String,
 *   alt: String,
 *   drawing: DocDrawing[],
 * } */
// As decor.js holds it: in a namespace, its cells and markup as markers.
/** type HeldDocLine = {
 *   ns: String,
 *   kind: String,
 *   continues: Boolean,
 *   level: Number,
 *   depth: Number,
 *   indent: Number,
 *   underlines: Number,
 *   marker: String,
 *   lang: String,
 *   row: String,
 *   align: (String | Null)[],
 *   cells: Number[],
 *   markup: {id: Number, text: String}[],
 *   src: String,
 *   alt: String,
 *   drawing: DocDrawing[],
 * } */
// As a lookup gives it: at its line's start, placed where it is now.
/** type DocLine = {
 *   start: Number,
 *   kind: String,
 *   continues: Boolean,
 *   level: Number,
 *   depth: Number,
 *   indent: Number,
 *   underlines: Number,
 *   marker: String,
 *   lang: String,
 *   row: String,
 *   align: (String | Null)[],
 *   cells: Range[],
 *   markup: DocMarkup[],
 *   src: String,
 *   alt: String,
 *   drawing: DocDrawing[],
 * } */
/** type GutterMark = {
 *   ns: String,
 *   start: Number,
 *   end: Number,
 *   glyph: String,
 *   color: Color,
 *   title: String,
 *   priority: Number,
 * } */
// A mark on the scrollbar over the lines of [start, end] (the editor's
// scrollbar markers); of several on one row, the highest `priority` shows.
/** type ScrollMark = {
 *   ns: String,
 *   start: Number,
 *   end: Number,
 *   color: Color,
 *   priority: Number,
 * } */

// ---------------------------------------------------------------- navigation

// Where a file opens (`fresh.open`): at `line` (1-based; null: where
// its view is) and `column` (UTF-16, 1-based), in `place` ("tab", "split"
// or "right"), as the split's preview tab (`preview` true), in a tab of its
// own (false) or as it is shown already (null); `focus: false` leaves the
// keyboard where it is (a list previewing what it selects).
/** type OpenOptions = {
 *   line: Number | Null,
 *   column: Number,
 *   place: String,
 *   preview: Boolean | Null,
 *   focus: Boolean,
 * } */

// A view's cursor: its position, its selection's anchor (null: no
// selection) and the column vertical motion aims for (null: its own).
/** type Cursor = {pos: Number, anchor: Number | Null, goalX: Number | Null} */

// The layout a workspace's page remembers (session.js): each split's
// tabs (a file by its path, an untitled document by its number) and the
// one shown, the splits' directions and ratios, the active split, and
// whether the sidebar and terminal show.
// What a remembered tab shows: a file, an untitled document, a terminal.
/** type TabRef =
 *   | {kind: "file", path: String}
 *   | {kind: "untitled", n: Number}
 *   | {kind: "terminal", term: Number}
 */
/** type SavedTab = {ref: TabRef, preview: Boolean} */
// The editor area's layout (app.js): a pane, or a split of two layouts;
// a split's `fixed` side is that many rows or columns (app.js `relayout`).
/** type Fixed = {side: String, cells: Number} */
/** type Fork<P> = {
 *   dir: String,
 *   size: {ratio: Number, fixed: Fixed[]},
 *   a: Layout<P>,
 *   b: Layout<P>,
 * } */
/** type Layout<P> = {kind: "pane", pane: P} | {kind: "split", fork: Fork<P>} */
// A piece of a group's tab title (`setBufferGroupTitle`): `panel`, the
// panel whose file it names.
/** type TitleSegment = {text: String, panel: String | Null} */

/** type SavedNode =
 *   | {kind: "pane", tabs: SavedTab[], active: String | Null}
 *   | {kind: "split", dir: String, ratio: Number, a: SavedNode, b: SavedNode} */
/** type SavedLayout = {tree: SavedNode, active: Number, sidebar: Boolean} */
/** type SessionData = {layout: SavedLayout | Null, recent: String[], sizes: Dict<Number>} */

// The editor's settings: those on or off by name (`flags`), the auto-save
// delay, the columns ruled, a compose view's width (0: the full width),
// the keymap, the theme and the zoom (settings.js: most are the editor's
// configuration's, a few this browser's).
/** type Settings = {
 *   flags: Dict<Boolean>,
 *   auto_save_seconds: Number,
 *   rulers: Number[],
 *   page_width: Number,
 *   keymap: String,
 *   theme: String,
 *   zoom: Number,
 * } */
// The editor's settings this client has an equivalent of, as its
// configuration holds them (`settings.get`; src/workspace_server/host/settings.rs
// names where each is in it, the dot path `config.save` writes it by), and
// the keymaps it has.
/** type EditorSettings = {
 *   keymap: String,
 *   theme: String,
 *   auto_close: Boolean,
 *   auto_save: Boolean,
 *   auto_save_seconds: Number,
 *   highlight_current_line: Boolean,
 *   highlight_occurrences: Boolean,
 *   highlight_brackets: Boolean,
 *   rainbow_brackets: Boolean,
 *   indentation_guide: String,
 *   inlay_hints: Boolean,
 *   rulers: Number[],
 *   page_width: Number | Null,
 *   preview_tabs: Boolean,
 *   explorer_hidden: Boolean,
 *   explorer_ignored: Boolean,
 * } */
/** type EditorSettingsReply = {settings: EditorSettings, paths: Dict<String>, keymaps: String[]} */
// What this browser keeps of the settings (settings.js says why each).
/** type LocalSettings = {
 *   show_whitespace: Boolean,
 *   scroll_sync: Boolean,
 *   zoom: Number,
 *   skin_theme: String | Null,
 * } */
// A setting to write: its name and its value as JSON.
/** type SettingChange = {name: String, json: String} */
// The editor's keymap (`keymap.get`): each key or chord in the editor's
// compact syntax ("C-x C-s", "M-S-<", "f12") with the action it runs and
// the action's arguments, single keys first and fewer modifiers first.
/** type EditorBinding = {keys: String, action: String, args: Dict<String>} */
// `labels`: what `getKeybindingLabel(action, context)` answers, by action then
// context.
/** type EditorKeymap = {keymap: String, bindings: EditorBinding[], labels: Dict<Dict<String>>} */
// A keymap both ways (keymap.js): key -> command, command -> its keys
// (the first is the one shown), and the keys that begin a chord.
/** type Bindings = {
 *   byKey: Map<String, String>,
 *   byCommand: Map<String, String[]>,
 *   prefixes: Set<String>,
 * } */

// A cursor moved (`setCursor`, `select`): `center` scrolls it to the middle.
/** type CursorOptions = {center: Boolean} */

// ---------------------------------------------------------------- panels

// A panel (`fresh.panel`) in `place`: "bottom" (the dock), "sidebar",
// "left" (a column before the sidebar), "right", "bar" (above the editor)
// or "dialog"; `onClose` runs when it is closed.
/** type PanelOptions = {
 *   id: String,
 *   title: String,
 *   place: String,
 *   onClose: (() => Undefined) | Null,
 * } */

// A language's server in the workspace: running (with the methods it
// answers, as its capabilities say: none until it has started), stopped by
// the user, or failed to start (why); stopped and failed stay so until
// restarted.
/** type LspState =
 *   | {kind: "running", offers: String[]}
 *   | {kind: "stopped"}
 *   | {kind: "failed", why: String}
 */

// ---------------------------------------------------------------- panel UI
//
// What a panel shows (ui.js): a tree of elements, each built by its
// kind's function from its props (handlers get the tree library's `Ev`), every prop given (start from the kind's
// defaults: `button({ ...BUTTON, onClick }, "Save")`). A `key` names a
// control across renders: its focus, caret and (a list's or a tree's)
// selection, scroll and expansion are kept by it. A list of at most one
// is a prop that may be absent.

/** type Point = {x: Number, y: Number} */

// A box's class, and its key among its siblings ("": its place): a box
// given another key is another box (its scroll, its children's state anew).
/** type BoxProps = {class: String, key: String} */
/** type TextProps = {
 *   class: String,
 *   dim: Boolean,
 *   mono: Boolean,
 *   bold: Boolean,
 *   color: String[],
 *   title: String,
 * } */
// `field`: part of a box beside it (a ▾ for its values), drawn as the box is.
// `menu`: a menu it drops (a list of at most one: its items, made as it
// is pressed), under it or under the joined group (a row of class
// `ui-joined`) it is in.
/** type ButtonProps = {
 *   primary: Boolean,
 *   field: Boolean,
 *   disabled: Boolean,
 *   title: String,
 *   menu: (() => MenuItem[])[],
 *   onClick: (Ev) => Undefined,
 * } */
// A compact on/off button, as in find bars: [Aa] [ab] [.*].
/** type ToggleProps = {
 *   key: String,
 *   on: Boolean,
 *   title: String,
 *   onChange: (Boolean) => Undefined,
 * } */
// `onKey` true: the key is taken (nothing else happens); `list`: the list
// the arrow keys move; `onEnter` gets the text and the key.
/** type InputProps = {
 *   key: String,
 *   value: String,
 *   placeholder: String,
 *   grow: Boolean,
 *   list: String[],
 *   onInput: (String) => Undefined,
 *   onEnter: (String, Ev) => Undefined,
 *   onKey: (Ev) => Boolean,
 * } */
// Text of several lines (Enter is a new line), `rows` tall.
/** type TextareaProps = {
 *   key: String,
 *   rows: Number,
 *   value: String,
 *   placeholder: String,
 *   onInput: (String) => Undefined,
 *   onKey: (Ev) => Boolean,
 * } */
/** type CheckboxProps = {
 *   key: String,
 *   checked: Boolean,
 *   disabled: Boolean,
 *   title: String,
 *   onChange: (Boolean) => Undefined,
 * } */
// A choice among `options` (any type of value), `selected` the index of
// the one chosen.
/** type SelectOption<T> = {value: T, label: String} */
/** type SelectProps<T> = {
 *   key: String,
 *   options: SelectOption<T>[],
 *   selected: Number,
 *   onChange: (T) => Undefined,
 * } */
// A choice as ui.js draws it: its options' labels, and what choosing the
// one at an index does.
/** type Choice = {
 *   key: String,
 *   labels: String[],
 *   selected: Number,
 *   choose: (Number) => Undefined,
 * } */

// A list of `items` (virtualised: any number), each row drawn by `render`;
// the keys move its selection. `how` an item was selected: "mouse" (a
// press) or "key" (the arrows); activated: "click" (`activateOnClick`, the
// first click of one or more), "double" or "key" (Enter); the event says
// which modifiers were held. `header` rows are skipped by the keys;
// `marked` rows are in a multiple selection (drawn as selected). A tree's
// rows (`depth` given) keep the rows of the folders holding the top
// visible row pinned at the top. `onKey` gets the selected item (none in
// an empty list), and the point under it (for a menu the key opens). `drop`: rows can be dragged onto rows (or empty space
// below them: none).
/** type ListDrop<T> = {canDrop: (T, T[]) => Boolean, onDrop: (T, T[]) => Undefined} */
/** type ListProps<T> = {
 *   key: String,
 *   class: String,
 *   items: T[],
 *   render: (T, Number) => UINode,
 *   selected: Number[],
 *   activateOnClick: Boolean,
 *   depth: ((T) => Number)[],
 *   header: (T) => Boolean,
 *   marked: (T) => Boolean,
 *   onSelect: (T, Number, String, Ev) => Undefined,
 *   onActivate: (T, Number, String, Ev) => Undefined,
 *   onContext: (T, Number, Point) => Undefined,
 *   onKey: (Ev, T[], Number, Point) => Undefined,
 *   drop: ListDrop<T>[],
 * } */
// A list as ui.js draws it: its rows by index (`count` of them).
/** type RowDrop = {
 *   canDrop: (Number, Number[]) => Boolean,
 *   onDrop: (Number, Number[]) => Undefined,
 * } */
/** type Rows = {
 *   key: String,
 *   class: String,
 *   count: Number,
 *   row: (Number) => UINode,
 *   selected: Number[],
 *   activateOnClick: Boolean,
 *   depth: ((Number) => Number)[],
 *   header: (Number) => Boolean,
 *   marked: (Number) => Boolean,
 *   onSelect: (Number, String, Ev) => Undefined,
 *   onActivate: (Number, String, Ev) => Undefined,
 *   onContext: (Number, Point) => Undefined,
 *   onKey: (Ev, Number, Point) => Undefined,
 *   drop: RowDrop[],
 * } */

// A tree of nodes holding the plugin's `data` (a leaf has no children, a
// folder may have none; `open` at first); which are open is kept by id.
/** type TreeNode<D> = {
 *   id: String,
 *   label: UINode,
 *   children: TreeNode<D>[],
 *   open: Boolean,
 *   leaf: Boolean,
 *   data: D,
 * } */
/** type TreeProps<D> = {
 *   key: String,
 *   nodes: TreeNode<D>[],
 *   onActivate: (D, TreeNode<D>) => Undefined,
 *   onSelect: (D, TreeNode<D>) => Undefined,
 *   onContext: (D, TreeNode<D>, Point) => Undefined,
 *   onKey: (Ev, D[], Point) => Undefined,
 * } */
// A tree as ui.js draws it: each node with what it does.
/** type Branch = {
 *   id: String,
 *   label: UINode,
 *   children: Branch[],
 *   open: Boolean,
 *   leaf: Boolean,
 *   activate: () => Undefined,
 *   select: () => Undefined,
 *   context: (Point) => Undefined,
 *   key: (Ev, Point) => Undefined,
 * } */

/** type UINode =
 *   | {kind: "row", props: BoxProps, children: UINode[]}
 *   | {kind: "col", props: BoxProps, children: UINode[]}
 *   | {kind: "spacer"}
 *   | {kind: "text", props: TextProps, text: String}
 *   | {kind: "prose", props: BoxProps, md: String}
 *   | {kind: "button", props: ButtonProps, label: String}
 *   | {kind: "toggle", props: ToggleProps, label: String}
 *   | {kind: "checkbox", props: CheckboxProps, label: String}
 *   | {kind: "input", props: InputProps}
 *   | {kind: "textarea", props: TextareaProps}
 *   | {kind: "select", props: Choice}
 *   | {kind: "list", rows: Rows}
 *   | {kind: "tree", key: String, nodes: Branch[], none: (Ev, Point) => Undefined} */

// What the UI kit asks of the editor (ui.js): the keyboard back to it,
// and its panes redrawn (the dock took or gave room).
/** type UIKitEditor = {focus: () => Undefined, redraw: () => Undefined} */


// ---------------------------------------------------------------- buffers

// A buffer's indentation as the editor resolves it (`config.indentation`).
/** type Indentation = {tab_size: Number, use_tabs: Boolean} */

// A piece of a virtual buffer's text: `props` are the plugin's own (read
// back with `propsAt`), `style` overlays it.
/** type Entry = {text: String, props: Dict<Json>, style: Style | Null, inline: EntryPart[]} */
// A styled byte range of an entry's text (its `inlineOverlays`, laid out),
// with the props it adds there.
/** type EntryPart = {start: Number, end: Number, style: Style, props: Dict<Json>} */

// A virtual buffer (`fresh.createVirtual`): `mode` names the keys
// that apply in it (`fresh.defineMode`), `keep` keeps it while no view
// shows it, `place` shows it ("tab", "split" or "right"; null: not shown).
/** type VirtualOptions = {
 *   name: String,
 *   entries: Entry[],
 *   mode: String | Null,
 *   readOnly: Boolean,
 *   language: String | Null,
 *   keep: Boolean,
 *   place: String | Null,
 *   lineNumbers: Boolean,
 * } */

// ---------------------------------------------------------------- handles
//
// What a plugin holds of a buffer, a view and a buffer's decorations
// (host.js): functions, each reading or changing the application's own as
// it is when called.

// A buffer's decoration set (`decorations(name)`; each plugin names its
// own): `gutters()` and `overlays()` are its marks as edits moved them.
/** type DecorationSet = {
 *   clear: () => Undefined,
 *   clearRange: (Number, Number) => Undefined,
 *   overlay: (Number, Number, Style, OverlayOptions) => Undefined,
 *   inline: (Number, String, InlineOptions) => Undefined,
 *   line: (Number, LineOptions) => Undefined,
 *   gutter: (Number, GutterOptions) => Undefined,
 *   gutters: () => {pos: Number, glyph: String}[],
 *   overlays: () => Range[],
 * } */

// A buffer: `path()` is its file's path (a list of at most one: none
// while untitled, or for a plugin's buffer); `whole()`: its whole text is
// held (an ordinary file, or a virtual buffer); `indentation()` the
// editor's for it (`config.indentation`); `text(start, end)` is null
// where the text is not held; `lines()` the held lines; `propsAt(pos)` a
// virtual buffer's entries' props there; `setFoldRanges` the foldable
// blocks as document line ranges (a language server's; folding uses
// indentation where none are given).
/** type BufferHandle = {
 *   id: Number,
 *   isVirtual: Boolean,
 *   path: () => String[],
 *   name: () => String,
 *   language: () => String | Null,
 *   indentation: () => Indentation,
 *   length: () => Number,
 *   modified: () => Boolean,
 *   whole: () => Boolean,
 *   text: (Number, Number) => String | Null,
 *   textAsync: (Number, Number) => Promise<String>,
 *   lines: () => HeldLines | Null,
 *   edit: (Op[]) => Undefined,
 *   insert: (Number, String) => Undefined,
 *   delete: (Number, Number) => Undefined,
 *   replace: (Number, Number, String) => Undefined,
 *   save: () => Promise<Undefined>,
 *   decorations: (String) => DecorationSet,
 *   views: () => ViewHandle[],
 *   setEntries: (Entry[]) => Undefined,
 *   propsAt: (Number) => Dict<Json>[],
 *   setFoldRanges: (LspFold[]) => Undefined,
 *   render: () => Undefined,
 * } */

// A view of a buffer: its primary cursor and selection. `setCursor` and `select` (the caret at the end) resolve once
// the text there is loaded and the view shows it.
/** type ViewHandle = {
 *   buffer: BufferHandle,
 *   cursor: () => Number,
 *   selection: () => Range | Null,
 *   setCursor: (Number, CursorOptions) => Promise<Undefined>,
 *   select: (Number, Number, CursorOptions) => Promise<Undefined>,
 * } */

// What a buffer event says of a change: its ops ("buffer.changed"),
// whether it was made here, and the text an edit deleted (when known).
/** type BufferChange = {ops: Op[], local: Boolean, gone: String[]} */

// A process's exit (`proc.exit`): its code (none when a signal ended it,
// or it was killed) and output.
/** type ProcResult = {code: Number | Null, stdout: String, stderr: String} */
// A process started on the workspace's host (`startProcess`): its id, its
// result once it exits, and `kill`, which stops it and its process group
// there: whether it was still running (its result then comes, without a
// code).
/** type ProcessHandle = {id: Number, result: Promise<ProcResult>, kill: () => Promise<Boolean>} */

// ---------------------------------------------------------------- protocol

// A document as the server describes it (`doc.open`, `doc.saved`).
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
 *   readonly: Boolean,
 *   binary: Boolean,
 *   copy_of: String | Null,
 * } */
// A document holding unsaved text no client shows (`doc.unshown`): its
// file, or its number while untitled, and the file it is an unsaved copy
// of (none: it is no copy).
/** type UnshownDoc = {
 *   doc: Number,
 *   path: String | Null,
 *   untitled: Number | Null,
 *   copy_of: String | Null,
 * } */

// A buffer's replica of a server document (buffer.js): the log version
// seen; this client's edits sent and not yet sequenced (a batch at most),
// and those not yet sent; the log as sequenced lately (for a window or
// diagnostics read at an earlier version), the version its first entry
// follows (`from`); the window being fetched (at most one); and the waits
// on its log (each true once over).
/** type LogEntry = {version: Number, ops: LoggedOp[]} */
/** type Replica = {
 *   doc: Number,
 *   version: Number,
 *   inflight: Op[][],
 *   pending: Op[],
 *   from: Number,
 *   recent: LogEntry[],
 *   fetching: Promise<Undefined>[],
 *   waiting: (() => Boolean)[],
 * } */
// A plugin's entry in its buffer: its bytes, properties and style.
/** type EntryRange = {start: Number, end: Number, props: Dict<Json>, style: Style | Null} */
// Where a buffer's text comes from: a server document (its replica), a
// plugin's entries, or a terminal (its tab has no text).
// What a buffer's text is, as people name it: a file (its path), an
// untitled document (its number: Untitled-N), or neither (a plugin's
// buffer, a terminal).
/** type Origin = {kind: "file", path: String} | {kind: "untitled", n: Number} | {kind: "other"} */
/** type Source =
 *   | {kind: "file", replica: Replica}
 *   | {kind: "virtual", ranges: EntryRange[]}
 *   | {kind: "terminal", term: Number} */

// A language server's diagnostic, at byte offsets.
/** type Diagnostic = {
 *   start: Number,
 *   end: Number,
 *   severity: Number,
 *   message: String,
 *   source: String | Null,
 * } */

// ---------------------------------------------------------------- language servers

// What `fresh.lspRequest` answers, one shape per method (src/lsp_shapes.rs).
// Positions are the protocol's: lines and UTF-16 columns.
// An explorer row's slots as the server resolves them (`explorer.rows`):
// its leading slot (a file-type icon or a plugin's), its badge and the
// badge's tooltip, and its name's colour. Colours are "#rrggbb".
/** type ExplorerSlotText = {text: String, fg: String | Null, width: Number} */
/** type ExplorerRowSlot = {
 *   leading: ExplorerSlotText | Null,
 *   trailing: ExplorerSlotText | Null,
 *   tooltip: {title: String, lines: String[]} | Null,
 *   name: String | Null,
 * } */
/** type LspPos = {line: Number, character: Number} */
/** type LspRange = {start: LspPos, end: LspPos} */
// A language server's diagnostic as it sent it (`lsp.published`, a
// workspace's `published`): its fields as the protocol writes them, some
// left out.
/** type PublishedDiagnostic = {
 *   range: LspRange,
 *   message: String,
 *   severity: Number | Undefined,
 *   source: String | Null | Undefined,
 * } */
// definition, declaration, typeDefinition, implementation, references:
/** type LspLocation = {path: String, range: LspRange} */
// documentSymbol (the range is the name's):
/** type LspSymbol = {
 *   name: String,
 *   kind: Number,
 *   container: String | Null,
 *   range: LspRange,
 *   children: LspSymbol[],
 * } */
// workspace/symbol:
/** type LspWorkspaceSymbol = {
 *   name: String,
 *   kind: Number,
 *   container: String | Null,
 *   path: String,
 *   range: LspRange,
 * } */
// formatting, and a file's edits in a rename or a code action:
/** type LspTextEdit = {range: LspRange, newText: String} */
// A step of a rename's or a code action's edit (`lsp_edit.rs`): a file's
// edits, in the order they apply in; a file created; a file or folder moved
// (`ignore`: nothing when the target exists).
/** type LspEditStep =
 *   | {kind: "edit", path: String, edits: LspTextEdit[]}
 *   | {kind: "create", path: String, ignore: Boolean}
 *   | {kind: "rename", path: String, to: String, ignore: Boolean}
 */
// A command, its arguments as JSON text: the server's own, sent back as
// they came (workspace/executeCommand).
/** type LspCommand = {command: String, arguments: String} */
// codeAction, and codeAction/resolve (`resolve`: the action as JSON text
// when it is to be filled in by codeAction/resolve before it is applied;
// null: it is complete):
/** type LspAction = {
 *   title: String,
 *   kind: String | Null,
 *   edit: LspEditStep[] | Null,
 *   command: LspCommand | Null,
 *   resolve: String | Null,
 * } */
// completion, and completionItem/resolve:
// (`range`: what it replaces, at the version asked about; null: the word
// before the cursor. `edits`: what it changes elsewhere, an import.
// `resolve`: the item as JSON text, which completionItem/resolve takes.)
/** type LspCompletion = {
 *   label: String,
 *   detail: String | Null,
 *   insert: String,
 *   range: LspRange | Null,
 *   edits: LspTextEdit[],
 *   documentation: String | Null,
 *   resolve: String,
 * } */
// documentHighlight (kind: 1 text, 2 read, 3 write):
/** type LspHighlight = {range: LspRange, kind: Number} */
// prepareRename (null: nothing to rename there; either field null: the
// client's own idea of the word at the cursor):
/** type LspRenameAt = {range: LspRange | Null, placeholder: String | Null} */
// codeLens, and codeLens/resolve (`title` and `command` null until it is
// resolved; `resolve`: the lens as JSON text, which codeLens/resolve takes):
/** type LspLens = {
 *   range: LspRange,
 *   title: String | Null,
 *   command: LspCommand | Null,
 *   resolve: String,
 * } */
// semanticTokens/full (its legend's names; positions UTF-16, on one line):
/** type LspToken = {
 *   line: Number,
 *   character: Number,
 *   length: Number,
 *   type: String,
 *   modifiers: String[],
 * } */
// signatureHelp (the active signature; null for none):
/** type LspSignature = {label: String, documentation: String | Null} */
// inlayHint:
/** type LspHint = {position: LspPos, label: String, paddingLeft: Boolean, paddingRight: Boolean} */
// foldingRange (document lines):
/** type LspFold = {start: Number, end: Number} */

// A menu's item (js/menu.js: action, actionOf, submenu, SEPARATOR): an
// action runs `run` (its `keys` shown beside it; `checked` true or false
// gives the row a check; `disabled` greys it out), a submenu opens `items`.
/** type MenuItem =
 *   | {kind: "action", label: String, keys: String | Null, checked: Boolean | Null, disabled: Boolean, run: () => Undefined}
 *   | {kind: "submenu", label: String, items: MenuItem[]}
 *   | {kind: "separator"} */

// A DOM element whose element-valued members (its children, its parent,
// `closest`) are elements again.
/** type El = Element<El> */

// A skin as the server lists it (`skin.list`, src/skins.rs): what it
// extends, its frame ("full" or "bezel"), its scale (null: the base's),
// its furniture stylesheet and theme, and whether it is built in or the
// user's ("builtin", "user").
/** type SkinInfo = {
 *   id: String,
 *   name: String,
 *   description: String,
 *   author: String,
 *   extends: String | Null,
 *   frame: String,
 *   scale: Number | Null,
 *   furniture: String | Null,
 *   theme: String | Null,
 *   source: String,
 * } */

// Pick from a list (`fresh.pick`): `value` is the text typed at first;
// `start` the index of the item selected at first (the current one, where
// one is: a theme, a skin); `onChange` runs as an item is selected (a
// preview, the first one's included), `onAccept` with the
// item chosen, `onCancel` when it is given up (Escape, or Enter with
// nothing left to pick).
/** type PickItem<T> = {label: String, detail: String, value: T} */
/** type PickOptions<T> = {
 *   title: String,
 *   value: String,
 *   items: PickItem<T>[],
 *   start: Number,
 *   onAccept: (PickItem<T>) => Undefined,
 *   onChange: (PickItem<T>) => Undefined,
 *   onCancel: () => Undefined,
 * } */
// Ask for text (`fresh.input`): `value` the text at first (all selected
// when `select`), `hint` shown under it.
/** type AskOptions = {title: String, value: String, hint: String, select: Boolean} */

// A key of a buffer mode (`fresh.defineMode`): `run` when it is pressed
// in a buffer of that mode; `shortcut`: on a widget panel, ahead of its
// controls; `on`: on a widget panel, only while one of the controls of
// these focus keys holds its focus (none: whichever does).
/** type ModeKey = {key: String, run: () => Undefined, shortcut: Boolean, on: String[]} */

// A row a palette mode lists (`fresh.paletteMode`): `run` when it is
// chosen, `preview` when it is selected; a row with neither is a note.
// Where a view was, to go back to: remembered for Go Back, or restored.
/** type Spot = {remember: () => Undefined, restore: () => Undefined} */

/** type PaletteItem = {
 *   label: String,
 *   detail: String | Null,
 *   run: (() => Undefined) | Null,
 *   preview: (() => Undefined) | Null,
 * } */

// A workspace as the orchestrator lists it (src/session.rs: entry,
// status; src/terminal.rs: a terminal).
/** type TermInfo = {
 *   id: Number,
 *   name: String,
 *   command: String | Null,
 *   agent: Boolean,
 *   resume: String | Null,
 *   title: String,
 *   state: String,
 *   bells: Number,
 *   question: {line: String, rule: String, index: Number} | Null,
 *   lines: String[],
 *   output_at: Number | Null,
 *   osc: Boolean | Null,
 *   worked: Boolean,
 * } */
/** type WorkspaceStatus = {
 *   trusted: Boolean,
 *   docs: Number,
 *   modified: Number,
 *   terminals: TermInfo[],
 *   agent: {state: String, terminal: Number | Null},
 *   procs: Number,
 *   errors: Number,
 *   warnings: Number,
 *   branch: String | Null,
 *   viewers: Number,
 *   worked: Number,
 *   attention: String | Null,
 * } */
/** type Worktree = {repo: String, branch: String} */
// The document formats the server knows (`doc.formats`): languages,
// encodings (a name and what it is) and line endings.
// A language the server's grammar catalog knows: its id (the language
// server's key), the grammar that colours it, and its name.
/** type Language = {language: String, syntax: String | Null, name: String} */
/** type DocFormats = {
 *   languages: Language[],
 *   encodings: {name: String, description: String}[],
 *   line_endings: String[],
 * } */
// The language a virtual buffer's name stands for (`language.of_name`),
// none when it stands for no file of a known one.
/** type NamedLanguage = {language: String | Null, syntax: String | Null} */
// A machine a workspace is on (host/authority.rs HostSpec): this one,
// another over ssh (with an identity file and more ssh options), a
// container, the remote agent here, or one an editor window reached another
// way (a Kubernetes pod, a plugin's container), by its name there.
/** type HostSpec =
 *   | {kind: "local"}
 *   | {kind: "ssh", target: String, identity: String | Null, options: String[]}
 *   | {kind: "container", id: String}
 *   | {kind: "agent"}
 *   | {kind: "other", label: String} */
// A machine the user declared, or a host found in ~/.ssh/config
// (`ssh_config`): its name and how it is reached.
/** type Machine = {name: String, host: HostSpec, ssh_config: Boolean} */
// A workspace on another machine as the editor's `listWindows` names it
// (`WindowInfo.remote`): "ssh" or "kubernetes", who and where, and whether
// it is connected.
/** type RemoteBackend = {kind: String, detail: String, connected: Boolean} */
/** type WorkspaceEntry = {
 *   id: Number,
 *   stable_id: String,
 *   name: String,
 *   label: String | Null,
 *   root: String,
 *   host: HostSpec,
 *   remote: RemoteBackend | Null,
 *   folder: String,
 *   pinned: Boolean,
 *   created: Number,
 *   worktree: Worktree | Null,
 *   status: WorkspaceStatus | Null,
 *   error: String | Null,
 * } */

// The workspace a page views, as `hello` answers with it: its terminals,
// whether it is trusted, and the languages whose servers it has (none
// until it is trusted).
/** type WorkspaceHello = {
 *   id: Number,
 *   name: String,
 *   root: String,
 *   host: HostSpec,
 *   authority_label: String,
 *   trusted: Boolean,
 *   terminals: TermInfo[],
 *   lsp: String[],
 *   servers: Dict<LspState>,
 *   published: Dict<PublishedDiagnostic[]>,
 * } */

// A command's argument: what the palette passes after a prefix, a
// plugin's own (a theme's key); none for most.
// A part's item in the status bar (App `statusItem`): `set(text, {title,
// onClick})` shows it (onClick null: not clickable).
/** type StatusItem = {
 *   set: (String, {title: String, onClick: (() => Undefined) | Null}) => Undefined,
 * } */
/** type CommandArg = String | Undefined */
// A command: its title, what it does, where it came from (a plugin's
// name, "core"), and whether the palette leaves it out.
/** type Command = {
 *   title: String,
 *   run: (CommandArg) => Promise<Undefined>,
 *   source: String,
 *   hidden: () => Boolean,
 * } */
// A command as the plugin API lists it.
/** type CommandInfo = {id: String, title: String, source: String, hidden: Boolean} */
// The palette's rows for commands (`keys`: the keys bound to it, none for
// most) and open buffers (`stored`: the server keeps it; `path`: its
// file's, a list of at most one: none while untitled).
/** type PaletteCommand = {title: String, keys: String[], source: String, run: () => Undefined} */
/** type PaletteBuffer = {
 *   name: String,
 *   path: String[],
 *   modified: Boolean,
 *   stored: Boolean,
 *   show: () => Undefined,
 * } */
// What skins ask of the editor (skins.js): report a failure, say
// something, measure the cell again, put an editor theme on, pick from a
// list, and count the open files and their problems.
/** type SkinsEditor = {
 *   report: (String) => Undefined,
 *   say: (String) => Undefined,
 *   remeasure: () => Undefined,
 *   useTheme: (String) => Promise<Undefined>,
 *   shown: () => Undefined,
 *   pick: (PickOptions<String>) => Undefined,
 *   counts: () => {files: Number, errors: Number, warnings: Number},
 * } */
// What macros ask of the editor (macros.js): say something, a command's
// keys and title, redraw the status bar, run a command, type text, pick a
// register, and show a text.
/** type MacrosEditor = {
 *   say: (String) => Undefined,
 *   keyLabel: (String) => String[],
 *   updateStatus: () => Undefined,
 *   run: (String, CommandArg) => Promise<Undefined>,
 *   insert: (String, Boolean) => Undefined,
 *   pick: (PickOptions<String>) => Undefined,
 *   titleOf: (String) => String,
 *   showText: (String, String) => Undefined,
 * } */
// What the menu bar asks of the editor (menubar.js): a command's title
// (none: no such command), its keys, run it, whether a toggle is on (a
// "setting" or a view "state"), and one of the editor's menu context keys
// (none: one it has no value for).
/** type MenuEditor = {
 *   title: (String) => String | Null,
 *   keyLabel: (String) => String[],
 *   run: (String) => Undefined,
 *   isOn: ("setting" | "state", String) => Boolean,
 *   menuContext: (String) => Boolean[],
 * } */
// Where a plugin's menu row goes (`addMenuItem`'s `after` or `before`):
// next to the row named `name`, by its label, or by its command, one of
// `commands` (those of the editor's action of that name).
/** type MenuPlace = {after: Boolean, name: String, commands: String[]} */
// What terminals ask of the editor (terminal.js): to take a key pressed
// in a terminal (true: it did), and that a terminal's label changed or a
// terminal appeared (another client opened it).
/** type TerminalsEditor = {
 *   key: (DomEvent<El>) => Boolean,
 *   changed: (Number) => Undefined,
 *   appeared: (Number) => Undefined,
 *   typed: () => Undefined,
 * } */
// What the palette asks of the editor (palette.js): where the active view
// is, go to a line (from 0), the commands, buffers, root and recent files
// it lists, open a file (at a line and column, from 1), and focus.
/** type PaletteEditor = {
 *   here: () => Spot[],
 *   goto: (Number) => Undefined,
 *   commands: () => PaletteCommand[],
 *   buffers: () => PaletteBuffer[],
 *   root: () => String,
 *   recent: () => String[],
 *   open: (String) => Undefined,
 *   openAt: (String, Number, Number) => Undefined,
 *   focus: () => Undefined,
 *   activeFile: () => String[],
 *   showHidden: () => Boolean,
 *   report: (String) => Undefined,
 *   fuzzy: Fuzzy,
 * } */
// The editor's fuzzy matcher (wasm.js `fuzzyScores`): each target's score
// against a query, higher is better; null when it does not match.
/** type Fuzzy = (String, String[]) => (Number | Null)[] */

// An operation's outcome (rpc.js `attempt`): its answer, or the server's
// refusal (`code`: its stable reason, `detail`: its words).
/** type Outcome<T> = {kind: "ok", value: T} | {kind: "refused", code: String, detail: String} */

// What the server pushes over the event stream.
// A terminal's output (from stream offset `at`), its exit, its new size.
/** type TermEvent =
 *   | {ev: "term.data", term: Number, at: Number, data: String}
 *   | {ev: "term.exit", term: Number}
 *   | {ev: "term.size", term: Number, cols: Number, rows: Number} */
// Edits the server sequenced, as a document's log pushes them, with the
// document's length and line count (none: not counted yet) after them.
/** type DocOps = {
 *   ev: "doc.ops",
 *   doc: Number,
 *   version: Number,
 *   client: Number,
 *   ops: LoggedOp[],
 *   len: Number,
 *   lines: Number | Null,
 *   modified: Boolean,
 * } */
// A document's diagnostics, at the version they describe, with the URI
// its language server names it by (null: it has none, it is no file).
/** type LspDiagnostics = {
 *   ev: "lsp.diagnostics",
 *   doc: Number,
 *   uri: String | Null,
 *   version: Number,
 *   items: Diagnostic[],
 * } */
/** type ServerEvent =
 *   | DocOps
 *   | {ev: "doc.saved", doc: Number, info: DocInfo}
 *   | {ev: "doc.renamed", doc: Number, info: DocInfo}
 *   | {ev: "doc.info", doc: Number, info: DocInfo}
 *   | {ev: "doc.deleted", doc: Number, info: DocInfo}
 *   | {ev: "doc.reloaded", doc: Number, info: DocInfo, lost: Boolean}
 *   | {ev: "doc.changed_on_disk", doc: Number}
 *   | {ev: "lsp.status", status: Dict<LspState>}
 *   | {ev: "lsp.ended", language: String, why: String}
 *   | {ev: "lsp.edited", label: String | Null, changes: Number, opened: String[]}
 *   | {ev: "lsp.published", uri: String, items: PublishedDiagnostic[]}
 *   | {ev: "lsp.refresh", language: String, what: String}
 *   | {ev: "workspace.added", workspace: WorkspaceEntry}
 *   | {ev: "workspace.changed", workspace: WorkspaceEntry}
 *   | {ev: "workspace.removed", workspace: Number}
 *   | {ev: "workspace.status", workspace: Number, status: WorkspaceStatus}
 *   | {ev: "orchestrator.folders", folders: String[]}
 *   | {ev: "doc.indexing", doc: Number, done: Number, total: Number}
 *   | {ev: "doc.indexed", doc: Number, lines: Number, version: Number}
 *   | {ev: "doc.index_failed", doc: Number, why: String}
 *   | LspDiagnostics
 *   | TermEvent
 *   | {ev: "proc.exit", proc: Number, code: Number | Null, stdout: String, stderr: String}
 *   | {ev: "fs.changed", watch: Number, path: String}
 *   | {ev: "workspace.trusted", lsp: String[]}
 *   | {ev: "settings.changed"}
 *   | SearchFoundEvent
 */

// A project search's match, as the editor's `GrepMatch` (`bufferId`: the
// server's document id in an event, this client's buffer id in `take()`;
// 0 when the file is not open).
/** type GrepMatch = {
 *   file: String, bufferId: Number, byteOffset: Number, length: Number,
 *   line: Number, column: Number, context: String, contextOffset: Number,
 * } */
// Matches of a client's search `search` (`search.begin`), the last batch
// with `done`.
/** type SearchFoundEvent = {
 *   ev: "search.found",
 *   search: Number,
 *   matches: GrepMatch[],
 *   done: Boolean,
 *   truncated: Boolean,
 *   error: String | Null,
 * } */
// A search's matches not yet taken, and how it ended.
/** type SearchFound = {
 *   matches: GrepMatch[],
 *   done: Boolean,
 *   truncated: Boolean,
 *   error: String | Null,
 *   ended: () => Undefined,
 * } */
// `beginSearch`'s options, as a plugin gives them.
/** type SearchOptions = {
 *   fixedString: Boolean | Undefined, caseSensitive: Boolean | Undefined, wholeWords: Boolean | Undefined,
 *   maxResults: Number | Undefined, fileGlob: String | Undefined, sourceBufferId: Number | Undefined, bufferId: Number | Undefined,
 * } */
/** type SearchTake = {
 *   matches: GrepMatch[],
 *   done: Boolean,
 *   truncated: Boolean,
 *   error: String | Undefined,
 * } */
/** type SearchHandle = {searchId: Number, take: () => SearchTake, cancel: () => Undefined} */
// `replaceInFile`'s regex: the search the matches came from.
/** type ReplaceRegex = {pattern: String, caseSensitive: Boolean, wholeWords: Boolean} */
/** type ReplaceResult = {replacements: Number, bufferId: Number} */
