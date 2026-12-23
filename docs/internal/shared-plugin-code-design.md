# Sharing code between the terminal editor and the web client

Status: design, proof of concept, stages 1–3, the stage-4 spike, and the
first three steps of stage 4 as revised (branch `claude/shared-plugin-js`, PR
#4027). Results: §7 (stage 1), §8 (stage 2), §9 (stage 3), §10 (the
spike), §11 (stage 4 revised: the widget contract).

**The goal for the web client**, as the maintainer put it: a fat client
with the best web experience, not tied to decisions made for the
terminal. It should answer the same plugin-facing semantics, so that
plugins can be shared. This doc's stage 4 was revised to fit it (§11).
Nothing here is a mass conversion. The proof of concept converts one
plugin and adds a header generator; everything else is a proposal.

## The question

Fresh has two front ends: the terminal editor (Rust), and the web client
(`crates/fresh-editor/web-client/`, plain ES modules checked by
[inty](https://github.com/sinelaw/inty)). Much behaviour exists twice. The
proposal was to:

- write the built-in plugins (`crates/fresh-editor/plugins/`) in
  JavaScript annotated for inty, instead of TypeScript;
- keep TypeScript for external and user plugins;
- check the JavaScript with inty against a header generated, like
  `fresh.d.ts`, from `ts_export.rs`;
- perhaps translate the TypeScript to annotated JavaScript once, by
  machine.

**Short answer.** The plugins themselves are not duplicated: the same
plugin source already runs in both front ends. The server compiles it
with the editor's compiler and ships it in `plugins.list`. The
duplication is in the hosts, which are written twice:

- the plugin API: about 24k lines of Rust against 4k lines of JS;
- the widget runtime: about 25k lines of Rust against 2.5k lines of JS;
- the features that only the web reimplements as client plugins.

Changing the language the plugins are written in removes none of that.
What does remove it is one generated inty header for the API, used to
check the web host as well as the plugins, plus moving the widget
runtime into shared code. The JS conversion of plugins is worth doing
only as a later, gradual step, if at all. The recommendation and a staged
plan are at the end.

## 1. Where the two front ends duplicate logic

Line counts are from `wc -l` at the base of this branch.

### 1.1 The plugin API (largest, and the source of drift)

| Side | Files | Lines |
|---|---|---|
| Rust: the API object | `fresh-plugin-runtime/src/backend/quickjs_backend.rs` | 16,284 |
| Rust: the editor's answers | `fresh-editor/src/app/plugin_dispatch.rs` | 7,878 |
| Rust: API declarations | `fresh-plugin-api-macros/src/lib.rs` (1,629), `fresh-plugin-runtime/src/ts_export.rs` (2,130, with ~550 lines of hand-written TS trailer) | 3,759 |
| Generated | `plugins/lib/fresh.d.ts` | 11,326 |
| JS: the API over the web client | `web-client/app/js/editor_plugins.js` | 3,992 |
| JS: hand-written inty types | `web-client/types/fresh.d.js`: 215 types, including hand copies of `WindowInfo` and `BufferInfo` | 1,800 |

`EditorAPI` in `fresh.d.ts` has about 396 members. The web's `editorFor()`
object has about 265, and all of them are in `fresh.d.ts`. That leaves **about 132
members missing on the web**: for example `spawnProcess`, `httpFetch`,
`openInSystemApp`, `sendLspRequest`, `prompt`, `getNextKey`,
`defineMacro`, `searchBuffer`, `walkTree`, `loadPlugin`, `addVirtualText`,
`getUserConfig` and `parseJsonc`. Some members that exist are also
partly refused inside, such as the kitty image calls and
`mountFloatingWidget`.

The two hosts also disagree on shape:

- **Sync or async.** `readFile`, `fileExists`, `readDir`, `writeFile`,
  `createDir` and `replaceFile` are synchronous in `fresh.d.ts`. On the
  web they (and `fileStat`, `getEnv`) return promises, because the files
  are the server's. `web-client/app/test/plugin_sources.test.mjs` keeps
  the plugins portable with a regex: a call whose answer is used must be
  `await`ed. That works only because `await` on a non-promise is
  harmless in the terminal.
- **Nothing checks the web host against the contract.**
  `plugin_scope.d.js` types `setEditor` as `<E>(PluginScope, E)`, so the
  API object can have any shape. A wrong signature or a missing method
  shows up only when a plugin calls it.

### 1.2 Widgets

| Side | Files | Lines |
|---|---|---|
| Rust runtime | `fresh-editor-core/src/widgets/**`: 23 kind modules, `render.rs` (6,497), registry, actions | 15,962 |
| Rust, "widgets as descriptions" | `fresh-editor/src/view/shell/widgets.rs` | 8,967 |
| TS builders, shared by both | `plugins/lib/widgets.ts` | 1,814 |
| JS runtime | `web-client/app/js/widget_spec.js` (211), `widget_runtime.js` (2,263) | 2,474 |

The web draws `row`, `col`, `hintBar`, `tabs`, `label`,
`labeledSection`, `button`, `toggle`, `text`, `list`, `tree`, `dropdown`,
`radio`, `board`, `divider`, `spacer`, `raw` and `overlay`. It refuses
`number`, `image`, `dualList`, `popup`, `component` and `windowEmbed`
(`widget_spec.js:193`), and it has no arm for `table` or `popupList`.
That is why the Export dialog (`plugins/markdown_compose/export_dialog.ts`)
cannot mount in the browser.

A third path exists for some panels (stage 4a, `git_grep`): the server
lays the panel out with the editor's own code over `widget.*` RPC, and the
client only draws the cells. So the widget runtime is implemented twice,
and one feature also has a server-side path.

### 1.3 Plugins and client plugins

- **The editor's plugins.** The 22 in `RUNS` (`editor_plugins.js:45`)
  run unchanged in the browser. This part is already shared.
- **Client plugins** (`web-client/app/plugins/*.js`, 2,671 lines): `lsp`
  (821), `explorer` (574), `settings` (442), `search` (412), `themes`
  (213), `bookmarks` (100) and `keybindings` (87). They run over a
  web-only host API: `host.js`, `api.js` (389) and `ui.js` (960). The
  plan (`docs/internal/web-client-plan.md`) deletes each one once an
  editor plugin in `RUNS` covers its job. Several of them reimplement
  what is Rust core in the terminal (LSP, the file explorer, settings),
  not plugins.

### 1.4 Other duplication found

| Area | Terminal | Web |
|---|---|---|
| Markdown | pulldown-cmark | `js/prose.js` (268), a separate parser for hovers and markdown `text` widgets |
| i18n interpolation | `fresh-i18n` | `js/words.js` `interpolate` |
| Keymap | resolved server-side (`keymap.get`) | `keymap.js` (245), `keyboard.js` (296), plus the client's own bindings in browser storage |
| Palette, layout, menus | Rust | `palette.js` (627, "as in the editor"), `layout.js` (657), `menu.js`/`menubar.js` (956) |
| Highlighting | syntect | **shared** through WASM; `hl.js`, `highlight.js` and `grammars.js` (~1,050) are scheduling glue |

### 1.5 What is already shared, and how

- **Through WASM:** `web-client/app/js/wasm.js` loads one module,
  `crates/fresh-highlight-wasm` (2,462 lines), built by
  `web-client/build_web_client.rs`. It holds highlighting, markers,
  grapheme clusters, URI conversion, scroll sync, `entries_normalize`,
  `config_field`, fuzzy scores, OT rebase, word motion and line editing.
  These were real duplications, moved one by one.
- **Through generated declarations:** `web-client/types/wire.d.js` is
  generated from the server's Rust types by ts-rs, then translated into
  inty's syntax (`src/workspace_server/protocol/wire_types.rs`, 573
  lines). CI checks that it is current. That translator is the basis of
  the proof of concept below.
- **Plugin source:** one source, compiled once by the editor (or at
  build time: precompiled plugins), run in both.

## 2. Proof of concept

Everything below is committed on this branch.

1. **`plugins/diff_nav.ts` → `plugins/diff_nav.js`** (git rename). The
   logic is unchanged. Interfaces became `/** type … */`, function
   signatures became `/** function f(a: T) => R */`, and each `as` cast
   became an annotated binding (`/** const hunks: DiffHunk[] | Undefined */`).
   One small refactor (`changeMessage`) removed a repeated ternary.
2. **A header generator**, `src/services/plugins/inty_header.rs`, with
   the binary `generate_plugin_api_inty` (`--features ts`). It reads the
   generated `fresh.d.ts`, reuses the wire types' TS→inty translator
   (`wire_types.rs`, extended with function types), and writes inty
   declarations for the API names given, plus every type they reach. With
   `--report`, it lists what translated and what did not. The checked-in
   `plugins/lib/fresh.d.js` was first its output for the 14 API names
   `diff_nav.js` uses; since stage 1 it is the whole API (§7).
3. **`plugins/check-js.sh`** runs `inty fmt --check`, then checks
   `diff_nav.js` against `lib/fresh.d.js`.
4. **Loading in the terminal editor.** `build.rs` `is_plugin_source` now
   takes `*.js` (not `*.d.js`) as well as `*.ts`. A plain `.js` plugin
   with no imports already "compiles" to itself (`compile_plugin`), and
   `prepare_dir` already scanned `.js`. The test harness's `copy_plugin`
   learned `.js`.
5. **Loading in the web client.** The client gets plugins from
   `plugins.list`, which goes through the same `prepare_source`, so no
   client change is needed. `plugin_sources.test.mjs` now reads `NAME.js`
   when it exists.

### Results

- `inty --lib lib/fresh.d.js diff_nav.js` passes (inty at the revision
  CI pins).
- **Planted mistakes are caught.** Each of these gives an error with a
  precise span: a misspelt API method (`setBufferCusor`); a wrong argument
  type (`String` for a byte offset); a missing null check
  (`getLineStartPosition` returns `Number | Null`); a misspelt field of
  the plugin's own type (`hunk.newstart`); a missing `await` (a `Promise`
  where a `String` is expected).
- **Terminal:** the `services::plugins::embedded` tests pass, including
  `every_embedded_plugin_is_precompiled` and
  `embedded_plugins_load_without_typescript`, and `diff_nav.js` appears
  in the precompiled table. The new e2e test
  `tests/e2e/plugins/diff_nav.rs` drives Next/Previous Change over unsaved
  edits through the command palette, including the wrap, and passes. Its
  first run failed and found a real conversion bug (see below).
- **Web:** `e2e/editor-plugins.spec.mjs` already has the test "git_gutter
  marks the lines changed…; diff_nav steps through them and unsaved edits"
  ("Change 1/2", then "Change 3/3"). It runs `diff_nav` from
  `plugins.list`, now `diff_nav.js`, and passes, as does the rest of
  `editor-plugins.spec.mjs` (26 passed, 1 skipped as before) and
  `app/test/plugin_sources.test.mjs`.
- **Coverage of the whole API.** Run over all of `fresh.d.ts`, the
  generator translates **390 `EditorAPI` members and 134 named types**
  (after stage 1's fixes; at first 385 and 116), and the whole output
  type-checks with inty. That needed no change to inty or, apart from
  declaring missing types, to the API. What is left out, and why:

  | Left out | Why | Fix |
  |---|---|---|
  | `ProcessHandle<T> extends PromiseLike<T>`, which takes out `spawnProcess`, `spawnBackgroundProcess`, `spawnHostProcess`, `runOnTarget`, `httpFetch`, `openMachine` and `FreshMachine` | inty has no "thenable": a row can't be `await`ed | inty: treat a row with `then` as awaitable; or the API returns `{result: Promise<T>, kill, processId}` and plugins await `.result` |
  | `t(key, ...args)`, `pathJoin(...parts)` | no variadic functions | done: an override table gives bounded optional parameters, as `browser.d.js` does for `Element.append` |
  | `on`/`off(event, handler: (args: HookEventMap[K]) => …)` overloads | indexed access `T[K]`; inty has one signature per name | done (override): `handler` is a type parameter, so a name or a function is taken; the handler's own annotation types its argument. 179 of the 241 `editor.on` calls in the plugins pass a function. |
  | `searchBuffer` | `Promise<…> & {…}` intersection | the same shape as `ProcessHandle` |
  | `defineConfigEnum`, the typed `getPluginApi`/`getPluginConfig` overloads | `<E extends string>`, `keyof FreshPluginRegistry`, `<T = unknown>` | inty cannot say them; plugins use the untyped signature. Every dropped overload is listed in the header |
  | `namespace FreshConfig`, so `getConfig` and `getUserConfig` | ambient namespaces (`FreshConfig.ThemeOptions`) | emit the namespace's types flat (`FreshConfig_ThemeOptions`) |
  | `HookEventMap.workspace_server_event` | an inline type the translator misreads | translator fix |
  | `TreeNode`, `WidgetSpec`, `WidgetMutation` (at first) | **`fresh.d.ts` used `TableCell`, `TabEntry`, `CompletionItem`, `DualListOption` and `TableColumn` without declaring them** | fixed in stage 1: a real bug in `ts_export.rs`'s hand-kept type list, which tsc (with `skipLibCheck`) hides; a test now fails on any undeclared type |
  | `Partial<OverlayOptions>` | mapped type | done: the generator writes out the fields, each optional |

### What inty can't express that TypeScript does

From the conversion and from counting constructs in the code (comments
and strings stripped) of the 155 non-test plugin sources (103k lines):

| TS construct | Occurrences | In inty |
|---|---|---|
| `x as T` casts | ~520, plus 49 `as const`; 55 of them `as unknown`/`as any` (a first count of 1,740 included the word "as" in comments) | No casts. Annotate the binding (`/** const x: T */`) when the value comes from an `unknown`-returning API. That works because the generator makes such results a type parameter: `getViewState: <A>(…) => A`. A cast in the middle of an expression has to be pulled out into a binding. This is the largest manual cost. |
| `unknown`/`any` annotations | ~90 | A concrete type, `Json`, or a type parameter |
| Record literal passed as `Record<string, T>` | common (`t()` arguments, option maps) | A record is not a `Dict` unless the binding is annotated `Dict<…>` (found in `diff_nav.js`) |
| Rest parameters | 13 typed | **supported** from inty `d139d75` (§14); before it, bounded optional parameters |
| `keyof`/`typeof` in types, constrained generics, overloads, `satisfies`, `declare global` (9), declaration merging | ~40 | No form; widen, or write the type out |
| Thenables (`ProcessHandle`) | API-wide | **supported** from inty `d139d75` (§14): a row with a `then` is awaited |
| Indexed access, `HookEventMap[K]` | `editor.on` with a function (179 calls) | No form: the handler is a type parameter, so its argument is typed only by the plugin's own annotation |
| Optional fields that may be explicitly `undefined` | common in options objects | inty's `x?: T` means the field may be *absent*; passing `x: undefined` is an error (TS allows it unless `exactOptionalPropertyTypes`). Omit the field instead |
| Optional fields in a union's members | a few API types (`RemoteIndicatorStatePayload`) | an inty bug until `d139d75` (§7, §14); the generator's rewrite to `x: T \| Undefined` is gone |
| `class … extends` | 2 | inty rejects `extends`/`super` |
| `?.`/`??` (2,141 uses), spread, generic aliases, class fields | | **supported** (from the first pinned revision) |
| Tuples (`[number, number]`) | | **supported** (`BufferSavedDiff.byte_ranges`) |
| Cross-module types (`import type`, 25 uses; 409 imports in all) | | Not tried in the proof of concept. inty checks module graphs and has `inty bundle`, but how a type alias crosses a module boundary must be checked before any multi-file plugin (`orchestrator/`, `markdown_compose/`, `lib/widgets.ts`) is converted |

**A lesson from the first run.** The first conversion annotated
`getViewState`'s result as `DiffHunk[] | Null` and tested `!== null`. inty
accepted it, because the generated header turns the API's `unknown` result
into a type parameter, which is exactly as trusting as a TS `as`. The
terminal e2e test then failed: an unset key is `undefined` in both hosts
(the doc comment says so; the type does not). The TS original survived
only because it tested truthiness. So the widening is as unsound as the
casts it replaces. The fix belongs in the API: a result that can be
missing should say `T | undefined` in Rust's declaration, so that both
headers force the check. Stage 1 should audit the `unknown` results
(there are a handful) for this.

On ergonomics: inty's errors were precise and its inference filled in
every local (`const line: Number` and so on). Annotations were needed
only on types, signatures and casts. `diff_nav.js` has 9 annotation
comments against the 6 interfaces, signatures and casts of the TS
original.

## 3. Options

### (a) Status quo

Built-in plugins stay TS. The web host is ported by hand, call by call,
in stages (`RUNS`).

- **Type safety:** tsc checks the plugins. Nothing checks the web host
  against the API. The sync/async split is policed by a regex test.
- **Debian/no-oxc:** works through esbuild at build time
  (`FRESH_REQUIRE_PRECOMPILED_PLUGINS`). Without oxc, no `.d.ts` is
  emitted for plugin exports.
- **Startup:** precompiled plugins: no transpile at run time in default
  builds.
- **External plugins:** unchanged.
- **Headers:** `fresh.d.ts` only. `web-client/types/fresh.d.js` is
  hand-kept and can drift.
- **Migration cost:** none. The running cost is that every API method
  and widget kind is written twice, and the web lags (~132 methods, 6+
  widget kinds).

### (b) Built-in plugins in inty-annotated JS, with a generated API header

The proposal, as prototyped.

- **Type safety:** comparable to tsc for most code, and stricter in two
  places: inty has no `any`, and nulls are checked. It is weaker where TS
  expresses more (table above). Casts become annotated bindings, which
  is about as unsound as `as`, but visible. One checker (inty) would then
  serve the web client and the built-ins. tsc stays for user plugins.
- **Debian/no-oxc:** a single-file `.js` plugin needs no compiler at
  all, at build or run time. Multi-file plugins still need bundling. That
  could be `inty bundle`, or native ES modules in QuickJS (it supports
  them; the runtime bundles today because plugins run as scripts in a
  shared context). **But oxc or esbuild stays** as long as user plugins
  are TS, and they are. So (b) removes the compiler only from the
  built-ins' path, which `precompiled-plugins` already removes at run
  time.
- **Startup:** no change in default builds (precompiled already). In
  builds without precompilation, the built-ins skip the transpile step.
- **External plugins:** unchanged. They keep `fresh.d.ts`.
- **Headers:** two headers from one source. `fresh.d.ts` stays what
  `ts_export.rs` writes. `fresh.d.js` is translated from it (the proof of
  concept), so overloads and hand-written blocks reach both. CI checks
  that both are current, as it does for `wire.d.js`. An alternative is
  for the macro to emit a neutral signature model that both writers
  consume; that is more work for little gain, since the text translation
  already covers 390 of about 396 members.
- **Migration cost:** high. 155 files and 103k lines, about 570 casts
  to rewrite by hand, plus multi-file plugins that depend on
  cross-module types (untested). The tests in `plugins/tests/*.test.ts`
  use `node --experimental-strip-types` and would need to change too.
- **Translation tooling:** see §5.
- **What it does not fix:** the API and the widget runtime are still
  written twice. The web still lacks the same ~132 methods and 6 widget
  kinds.

### (c) Keep TS, share more runtime code

Shared runtime code can mean two things.

- **(c1) Widget behaviour in one JS module both hosts load.** The
  terminal's widget runtime is Rust (`fresh-editor-core/src/widgets`,
  16k lines, with focus, key handling, scrolling, layout and paint).
  Moving it into JS run by QuickJS would mean rewriting the larger,
  better-tested half in the weaker host, and putting a JS hop on every
  key press in the terminal. **Not recommended.**
- **(c2) The Rust widget runtime compiled to WASM for the web. Not
  recommended, given the goal above** (§11): it would bring the
  terminal's layout (a grid of cells) and its keyboard-and-focus model
  to the web along with the behaviour. The rest of this item is the
  original case for it, kept for the record. The runtime would be
  compiled for the web, as `fresh-highlight-wasm` already does for highlighting, OT, word motion
  and so on. `fresh-editor-core` is the editor-independent core, so the
  widgets' layout, state and event handling could be exported. The web
  would keep only the paint step: cells to DOM, which it already has for
  the stage-4a server-laid-out panels. All 23 kinds (Export's `number`,
  `dualList` and `popup` included) would then arrive at once. Risks: the
  WASM size, the raw-u32 ABI (`wasm.js`) growing a widget surface, and
  whatever terminal-only dependencies `render.rs` has. A spike should
  measure both before committing. The server-side variant (`widget.*`
  RPC, as `git_grep` uses) needs no WASM but costs a round trip per
  interaction.
- **Type safety, Debian, startup, external plugins:** unchanged from
  (a). A WASM module adds build time to the `web` feature only.
- **Migration cost:** moderate, and it removes code (`widget_runtime.js`,
  2.3k lines) rather than adding it.
- **(c3) Share the widget contract, not the runtime (recommended, §11).**
  What a plugin sends (the widget spec) and what it gets back (widget
  events) are shared; how a widget looks and responds stays each
  client's own. Two things keep the two in step: the spec's types are
  generated from Rust, and the web's reader of a spec is checked against
  them (stage 4, step 1); a shared conformance suite then checks that the
  same spec and the same user actions give a plugin the same events in
  both clients. Behaviour is still written twice, but it is checked, and
  the web is free to draw native controls. A few small, pure rules where
  exact agreement matters and look doesn't (clamping a number input, the
  text-editing rules plugins rely on) can still be shared through
  `wasm.js`, as word motion and line editing are.

### (d) Hybrid (recommended)

Take from (b) the part that pays off at once: the generated inty header.
Use it first to check the web host, not the plugins. Take (c3) for
widgets. Keep converting plugins to JS as an option, judged by measured
benefit rather than started en masse.

1. **Generate the full `fresh.d.js`** (all 390 members) and check it in,
   with a CI freshness check. Replace the hand-kept duplicates in
   `web-client/types/fresh.d.js` (`WindowInfo`, `BufferInfo`, …) with the
   generated ones.
2. **Type the web host's API object against it.** Give `editorFor()`'s
   object the type of the members it implements. The generator's
   arguments are that list, so the web's coverage lives in one checked
   place. Every signature mismatch then becomes an inty error. This was
   tried: a host whose `readFile` returns a promise fails with *expected
   `String | Null`, found `Promise<String | Null>`*. This turns the
   biggest source of drift into a compile error.
3. **Close the sync/async split** in the API itself. Add async file calls
   in Rust (or make the existing ones async), deprecate the sync forms,
   and delete `plugin_sources.test.mjs`'s regex. Then plugin code reads
   the same on both hosts by type, not by convention.
4. **Widgets through a shared contract** (c3): generated spec types, the
   web's reader checked against them, and a conformance suite for the
   events a plugin sees.
5. **Built-in plugins in JS: opt-in, small and leaf first,** after inty
   gains thenables and cross-module types are proven. Convert a plugin
   when it is touched anyway and is single-file, or when its TS uses
   nothing in the table above. A plugin is `.ts` or `.js`, not both: `build.rs`
   refuses two sources for one plugin.

## 4. Generating both headers from `ts_export.rs`

Today:

- `fresh-plugin-api-macros` emits the `JsEditorApi` method signatures as
  TS strings (`JSEDITORAPI_TS_EDITOR_API`).
- `ts_export.rs` adds ts-rs declarations for the referenced types (a
  hand-kept name→type `match`) and a hand-written trailer: `FreshMachine`,
  `WalkTree*`, typed overloads, and four extra `interface EditorAPI`
  blocks. It validates and formats the result with oxc, and writes
  `fresh.d.ts` (`cargo test -p fresh-plugin-runtime write_fresh_dts_file
  -- --ignored`).

Proposed:

- **`fresh.d.ts` stays the single source.** `generate_plugin_api_inty`
  reads it and writes `fresh.d.js`. The same text translation already
  serves the wire types (`wire_types.rs`), and this branch extends that
  translator with function types instead of starting a second one.
  Translating the final text means the hand-written blocks and
  declaration merging are handled once, and a TS-only construct is left
  out by name instead of being guessed at.
- **Widenings, each documented in the module.** An `unknown` result
  becomes a method type parameter (the inty spelling of a cast at the
  call site). An `unknown` or `Function` parameter becomes a type
  parameter. A nested `unknown` becomes `Json`. `Partial<X>` is written
  out. Rest parameters come from a small override table.
- **Where it runs.** The generator needs only text, so it could also live
  in `fresh-plugin-runtime` next to `write_fresh_dts` and run in the same
  ignored test, writing both files at once. On this branch it sits in
  `fresh-editor` because the translator it reuses lives there. Moving the
  translator into a small shared module (or `fresh-plugin-runtime`)
  would put both generators side by side. That also fits Debian:
  `ts_export` is already left out of no-oxc builds, and the inty header
  needs no oxc.
- **CI:** regenerate both and diff, as `web-client.yml` does for
  `wire.d.js`. Run `plugins/check-js.sh` in the job that already
  installs inty.

## 5. Translation tooling (for the opt-in conversion)

A one-off `ts2inty` developer tool, not shipped:

1. **Parse with oxc** (already a dependency), keeping comments.
2. **Declarations:** each `interface` and `type` becomes `/** type … */`,
   through the same translator as the header (`Ty`).
3. **Signatures:** a function or method with TS annotations gets
   `/** function f(a: T) => R */` and loses the inline types. Arrow
   functions assigned to `const` become `/** const f: (…) => R */`.
4. **Explicit annotations:** `const x: T = …` becomes an annotated
   binding.
5. **Casts:** `const x = e as T` becomes an annotated binding. A cast in
   the middle of an expression is extracted into a temporary when that
   is safe, or flagged `// TODO(inty): cast` for a person.
6. **Strip what is left** with the existing transpiler
   (`transpile_typescript`) and diff the runtime JS against the original
   compile output. Equal JS means the conversion changed only types, a
   cheap and strong check.
7. **Check with inty.** On success, inty prints the program with every
   inferred type, which is useful when reviewing. Errors go to a person.

Estimate: about 1–2k lines for the tool. The manual work then scales with
the ~570 casts, the ~90 `any`/`unknown` annotations and the 179
`editor.on(event, fn)` handlers, whose argument types must be written
out, not with the 103k lines.

## 6. Recommendation and staged plan

**Recommendation: option (d).** Generate the inty header now and use it
to type the web host first. Unify the async file API. Share the widgets'
contract, not their runtime, so the web client draws its own controls. Convert built-in plugins to JS
only opportunistically. A mass conversion would cost the most and remove
none of the duplication the question is about. Its gains (no compiler for
built-ins, one checker) are real but small next to the host work, because
precompiled plugins already avoid run-time compiling and user plugins keep
TS anyway.

| Stage | Work | Removes | Size |
|---|---|---|---|
| 0 (this branch) | Generator, `diff_nav.js`, `.js` built-ins load, `check-js.sh` | – | done |
| 1 (done, §7) | Full `fresh.d.js` + CI freshness check and `check-js.sh` (in the `wire-types` job); the undeclared types in `ts_export.rs`; the web typecheck reads the generated header; still open: "missing" in `unknown` results (`getViewState`: `unknown \| undefined`), and moving the translator to a shared module | 9 hand-kept API types in `web-client/types/fresh.d.js`, and the drift they hid | S |
| 2 (done, §8) | Type `editorFor()` against the generated `EditorAPI` subset, listed in `web-client/types/editor_api.members` | drift in signatures; the ~132-method gap becomes a visible, checked list | M |
| 3 (done, §9) | `…Async` forms of the file calls on both hosts; the sync forms deprecated; the built-ins' awaited calls moved over | the divergence for plugins that call the async forms; `plugin_sources.test.mjs` now asks for them | M |
| 4 (revised, §11–§13; done but `windowEmbed`) | 1: the spec's types generated, and the web's reader checked against them. 2: the spec's meaning separated from terminal layout hints. 3: a conformance suite (spec + user actions → the events a plugin sees) run on both clients. 4: the refused kinds drawn natively on the web, `number`, `dualList` and `popup` first | drift between the two widget readers; the refused kinds, so Export mounts in the browser | L |
| 5 | inty: thenables (`ProcessHandle`), proven cross-module types; the generator handles namespaces | the remaining 11 untranslated members | M (inty) |
| 6 | Optional: convert single-file built-ins when they are touched; `ts2inty` if more than a handful | per-plugin TS compile for built-ins | per plugin |

Not recommended: moving the terminal's widget runtime into JS (c1),
compiling it to WASM for the web (c2: it would tie the web to the
terminal's layout and input model), and a
mass TS→JS conversion before stages 1–5.

## 7. Stage 1: what was done, and what it showed

Done on this branch:

- **The whole API as inty declarations.** `plugins/lib/fresh.d.js` is
  generated from `fresh.d.ts` (`scripts/gen_schema.sh`, laid out by
  `inty fmt` rather than copying its layout rules). Its head comment
  lists every declaration left out and why, overloads that were not kept
  included, so a change to what inty can say shows up in review. CI's
  `wire-types` job regenerates it with the same `ts` build it already
  makes, fails if it differs from the committed copy, and runs
  `plugins/check-js.sh`.
- **The web client is checked against it.** `web-client/typecheck.sh`
  loads the generated header. Nine hand-kept copies in
  `web-client/types/fresh.d.js` are deleted (`BufferInfo`, `WindowInfo`,
  `GrepMatch`, `SearchHandle`, `SearchTake`, `ReplaceResult`,
  `PromptSuggestion`, `PaneDescription`, `WorkspaceDescription`). `Json`
  is declared once, in the generated header; `wire.d.js` no longer
  declares it.
- **`fresh.d.ts` declares what it uses.** Five types were missing
  (`TableCell`, `TabEntry`, `CompletionItem`, `DualListOption`,
  `TableColumn`); tsc hid it. A test (`inty_header`'s
  `fresh_d_ts_declares_what_it_refers_to`) now fails on any.

What it showed:

1. **The hand-kept copies had drifted from the API, and the web host
   with them.** Once the web typecheck read the real types:
   - the web's `SearchTake` lacked `totalSeen`, which the API promises
     (`beginSearch(...).take()`); the web host now counts it;
   - the web's `WindowInfo` lacked `shared_worktree`. (A window on no
     other machine has no `remote` in either client: the editor leaves
     the field out, `skip_serializing_if`, and so does the web.)

   No plugin used `totalSeen` yet, so no test caught it. This is the drift
   stage 2 aims to stop for the whole API object.
2. **Duplicate generated types conflict.** Two declarations of the same
   recursive alias (`Json` in both `wire.d.js` and the header) are two
   types to inty, even with identical text. Each type must be declared
   once. Ten more types are generated into both files from the same Rust
   (`CompareResult`, `DirEntry`, …); they don't conflict today because
   they are not recursive, but one source per type is the safe rule.
   Generating both files from one pass is a stage-1 follow-up.
3. **inty limitations met, with workarounds in the generator:**
   - *Optional fields in a union's members.* `{kind: "b", label: String
     | Null} | {kind: "c", label: String | Null} | {kind: "d", error?:
     String}` does not unify with itself, nor does `{kind: "a", l?:
     String} | {kind: "b", l?: String}`. Inside a union, optional fields
     are written `x: T | Undefined`. This is worth reporting upstream.
   - *`x?: T` is "may be absent", not "may be `undefined`".* Code that
     passes `x: undefined` must omit the field.
   - *No widening through generic callbacks.* A record built in a
     `.map(...)` callback gets the callback's narrower field types
     (`Undefined | RemoteBackendInfo`) and then fails against the
     declared `RemoteBackendInfo | Null | Undefined`. Building it where
     the type is known (pushing into an annotated array, returning from
     an annotated function) works.
4. **An independent review of the generator** (a second agent, given the
   code but not the conclusions) found two real bugs, both now fixed:
   - optional fields had been made required (`x: T | Undefined`), so an
     options object leaving a field out was rejected;
   - an overload that did not translate was dropped without being listed,
     which silently lost `editor.on(event, handler)`.

   It also corrected this doc's cast count, which was 3× too high, and
   pointed out that the real blockers for a conversion were missing: the
   function-handler `on`, and the optional fields. Smaller fixes from the
   review: a translator panic that is not one of the parser's refusals is
   now reported as a translator error, not as "TypeScript it does not
   read"; a block declaration ends at its `}`, anything else at its `;`;
   `build.rs` refuses a plugin with both `x.ts` and `x.js`; the CI steps
   joined the existing `ts` build instead of adding a cold one.
5. **Cost.** The header is about 1,300 lines; regenerating it takes the
   `ts` build CI already makes, plus installing inty there (about a
   minute; cached by rust-cache afterwards).

## 8. Stage 2: the web client's API object is checked

`editorFor`'s object (`web-client/app/js/editor_plugins.js`) is annotated
`WebEditorAPI`. `generate_plugin_api_inty --host-subset` writes that type
into `web-client/types/editor_api.d.js` from `fresh.d.ts` and
`web-client/types/editor_api.members`, a list of the members the client
implements. inty's records are closed, so the list and the object must
match exactly: a member missing from either side is an error, and so is a
signature that drifted. The CI job that regenerates the header also
regenerates this file and runs the web typecheck, so an API change the
client doesn't follow fails there.

**The host view.** A member is written as a host receives it. What a
plugin passes that is more than a primitive (a record, a list of records,
a function) is the client's opaque `PluginValue`, which it reads
defensively (`viewOf`), because plugin code is not trusted to follow its
types. What the client gives back is exactly the API's type. Without this
rule, about a fifth of the members fail only because the client reads its
inputs defensively, which is a deliberate choice and not drift.

**Results**, for 268 members, by how much the type check really covers
(measured after a second review; inty fills a member's type parameters in
from the implementation rather than holding them, so a generic member's
result is not checked):

| | Members | What is checked |
|---|---|---|
| Fully | 186 | every parameter and the result |
| Host view, `PluginValue` in | 10 | primitives and the result; structured inputs are opaque by design |
| Generic in the API (`getViewState`, `getMarker`, …) | 25 | the non-generic parameters; not the result |
| By hand, with a reason | 31 | the hand type only, which nothing ties to the API: eight async file calls, `getEnv` and the two `scratch*` (stage 3); seven `defineConfig*` that answer the setting untyped; members the header leaves out (`runOnTarget`, `spawn*`, `openMachine`, `getConfig`); real divergences (below) |
| `unchecked`, with the first error | 16 | that the member exists and takes no more parameters than the API |

So "checked" means fully for about 70% of the members, and partly for
another 13%. Three more limits:

- **Optional parameters.** A parameter that becomes optional in the API is
  not caught: inty accepts `(a, b) => b.length` for `(a: Number, b?:
  String)`.
- **Hidden drift is made visible, not checked.** For the 57 members not
  checked as the API declares them (`PluginValue` in, unchecked, by hand),
  `editor_api.d.js` ends with the API's own signature of each, as
  comments. An API change to one of them changes the generated file, so
  CI's "is it current" check fails and the change reaches a reviewer.
  That is true even though the type check can't see it. A change inside
  a named record (a field added to `WidgetPanelOptions`) shows in
  `fresh.d.js`, not there.
- **The members list is strict.** A duplicate, a mode combined with a hand
  type, or a hand or unchecked line with no `// why` is an error.

**Drift and bugs it surfaced**, beyond stage 1's:

- `authorityPath`/`localPath` answer the bare path on the web, not the
  API's tagged `{kind, value}`. A plugin that reads `.value` would break
  in the browser.
- `off` answers a boolean on the web and nothing in the editor.
  `spawnHostProcess` takes no `stderrTo` on the web.
- `getBufferSavedDiff`'s annotation said `Number[][]`; it now says the
  API's pairs, built where the pair type is known. The answer itself was
  already pairs at runtime.
- `scratchCreate`/`scratchDiscard` are async on the web and immediate in
  the editor: by-hand lines, with the file calls in stage 3.
- `saveSetting`'s defensive `typeof path !== "string"` is now "always
  false" to inty (a warning), because the host view keeps primitives
  typed. It still guards against untyped plugins at runtime.
- `createTerminal()` with no options would throw on the web: it reads
  `opts.windowId` unguarded, while the API makes `opts` optional. It is
  `unchecked`, because inty rejects the fix (below). It is still to be
  fixed.

**inty limitations met here** (worth reporting upstream with the
reproductions):

- `{}` is not accepted as a record whose fields are all optional (`/**
  const o: {a?: Number} */ const o = {}` fails with a misleading
  "function that may be called without this argument").
- An arrow parameter can't be made optional, by a default value or
  otherwise, to match an API's `opts?`.
- A union of *named* records with optional fields can still trip the
  union bug of §7. The generator rewrites only records written inside a
  union, and none of the named kind are in the API today.
- Union fields don't widen through a generic callback (stage 1) or an
  untyped RPC answer: `(await rpcIn(...)).text` unifies with the
  `catch` branch's `null` and becomes `Null`. Binding the value with an
  annotation first fixes it.

**How the list was made.** A script ran inty, found the member at the
first error, and moved it from host view to `exact` to `unchecked`, about
70 runs at 2.5 s each. The cases a mode couldn't fix were fixed by hand,
either in the client code or with a reasoned line. A member's line should
only ever move toward checked: from `unchecked` or by-hand to host view or
`exact`, as the client's code is fixed.

## 9. Stage 3: async file calls (done: async variants, sync deprecated)

The terminal's `readFile`, `readFileBase64`, `fileExists`, `fileStat`,
`readDir`, `writeFile`, `replaceFile`, `replaceFileBase64`, `createDir`,
`getEnv`, `scratchCreate` and `scratchDiscard` answer at once. The web's
answer later, because the files are the server's. Three ways out were
weighed: make the existing calls async (breaks user plugins that don't
`await`), add async variants and deprecate the sync ones, or leave the
divergence. The maintainer chose the second.

What changed:

- **The API.** Each call has an `…Async` form (`readFileAsync`, …)
  declared in `fresh.d.ts`. The terminal's runtime makes them from the
  sync calls (`ASYNC_FILE_CALLS` in `quickjs_backend.rs`): the same work,
  answered as a resolved promise, with a throw turned into a rejection.
  The sync forms are `@deprecated` in their docs, which editors show
  struck through, and keep working.
- **A contract bug the async forms don't inherit.** The terminal's sync
  calls answer "none" as `undefined` (rquickjs's `Option::None`), though
  `fresh.d.ts` declares `null` and the web answers `null`. The async forms
  answer `null`. The sync forms are left as they are: they are deprecated,
  and a user plugin may test for `undefined`.
- **`fileStatAsync` is typed.** The sync `fileStat` is declared
  `unknown`; its async form declares the documented `{isFile, isDir,
  size, readonly} | null`.
- **The built-in plugins.** Every call site that already awaited a sync
  call (85), plus the fire-and-forget `scratchDiscard`s and the bug below,
  now calls the async form: 95 calls in 22 files, with the same behaviour.
  The other 73 are in terminal-only plugins, or are statements whose answer
  is unused. They stay on the deprecated forms until each plugin is
  touched, because moving them means making their functions async.
- **The web client.** It implements the twelve `…Async` members, checked
  with the API's exact types (`exact` in `editor_api.members`). The
  deprecated sync names stay as by-hand lines.
  `app/test/plugin_sources.test.mjs` now requires the `…Async` form
  wherever a plugin it runs uses the answer, and covers all twelve calls
  where it had covered six. Widening it found a real web bug:
  `orchestrator/ssh.ts` took `scratchCreate`'s answer without awaiting it,
  which on the web is a promise, not a token. It now awaits
  `scratchCreateAsync`.

## 10. Stage 4 spike: the widget runtime in WebAssembly

The question: can `fresh-editor-core`'s widgets (16k lines, all 23
kinds) be built for `wasm32-unknown-unknown` and loaded by the web client,
as `fresh-highlight-wasm` is?

Findings:

1. **A browser build was planned before, but it has decayed.**
   `fresh-editor-core` and `fresh-editor` both have a `wasm` feature
   ("crossterm event types are pure Rust data structures"). Neither
   builds now: `cargo check -p fresh-editor-core --no-default-features
   --features wasm --target wasm32-unknown-unknown` fails in crossterm.
   Nothing in CI builds it.
2. **crossterm 0.29 does not compile for `wasm32-unknown-unknown`** at
   all: not with default features, not with none, not with only
   `events` (tried in a scratch crate). Its terminal and cursor modules
   have no wasm `sys`.
3. **The widgets' dependence on crossterm is small.** There are 14
   references in 10 kind files, all `KeyCode`/`KeyModifiers`/`KeyEvent`,
   plus `keys/mod.rs` (the core `Key` type wraps crossterm's `KeyCode`
   and `KeyModifiers`).
4. **Rendering is already portable.** The widgets draw through ratatui's
   core (`ratatui::style`, buffers), with no terminal backend, which
   builds for wasm.
5. **Other blockers** are modules the widgets reach that are gated on
   `runtime`: `counters`, `markdown`, `primitives::{text_key,
   visual_layout, grammar}` and `recovery_types`. The
   `--no-default-features` build also fails natively (it needs `libc`
   too), so that configuration is unmaintained.

The path, in order:

- **(i) A key-types shim** in `fresh-editor-core::keys`: crossterm's
  `KeyCode`/`KeyModifiers`/`KeyEvent` re-exported on native targets, and
  the same enums and bitflags defined on `wasm32`. Native code is
  unchanged.
- **(ii) Re-gate** the modules above on `any(runtime, wasm)` where they
  are pure, and add `cargo check --target wasm32-unknown-unknown -p
  fresh-editor-core --no-default-features --features wasm` to CI so it
  stays building.
- **(iii) Export a widget surface** from a `fresh-widgets-wasm` crate:
  `mount(spec)`, `key(event)`, `mouse(event)`, `layout(width) → cells`,
  `take_events()`. Use the same JSON spec the plugins send, and the
  cell output the stage-4a server-laid-out panels already draw.
  `wasm.js`'s raw u32 ABI becomes JSON in and out for this module.
- **(iv) Measure** the module's size against `fresh_highlight_wasm.wasm`
  before switching any kind over. Then move the refused kinds first
  (`number`, `dualList`, `popup`; these let Export mount) and retire
  `widget_runtime.js` kind by kind.

Estimate: (i)–(ii) are a few hundred lines of mechanical change, all in
`fresh-editor-core`; (iii) is the real work.

**Superseded.** This path would make the web draw the terminal's cells
and follow its keyboard and focus model, which runs against the goal at
the top of this doc. Stage 4 now shares the widget contract instead
(§11). The findings stand: if any pure widget rule is shared through
WASM later, the key-types shim (i) is still the way past crossterm.

## 11. Stage 4, revised: share the widget contract, not the runtime

A widget does three jobs:

1. **What a plugin asks for**: the widget spec ("a list with these items,
   this one selected").
2. **What happens when the user acts, as the plugin sees it**: the events
   and values that come back ("item 3 chosen", "the text is now …").
3. **How it looks and how it is operated**: in the terminal, a grid of
   character cells, keyboard first, with focus moving between fields.

Plugins depend on 1 and 2 only. Sharing the runtime (c2) would share 3 as
well, and so tie the web to the terminal. So the web shares 1 and 2, as
a checked contract, and owns 3:

- **Step 1 (done): the spec's types are generated, and the web's reader
  is checked against them.**
  - `plugins/lib/fresh.d.js` now declares the widget contract: `WidgetSpec`
    (25 kinds), `WidgetMutation` and `WidgetPanelOptions`. They are
    generated from the Rust types (`CONTRACT_TYPES` in `inty_header.rs`),
    although the API takes a spec as `unknown`.
  - `web-client/app/test/widget_contract.test.mjs` holds the web's reader
    (`widget_spec.js` `specOf`) to them. Every kind is read or listed in
    `REFUSED_KINDS` with a reason. Every field of a kind read is read or
    listed in `NOT_READ` with a reason. And nothing is read that the
    contract doesn't have.
  - Planted changes fail it as they should: a field the editor adds, a
    reader typo (`typeahead`), and a reason removed.
  - The web's own `WSpec` stays: it is the client's normalised form, now
    checked at the reading step rather than copied.
- **What step 1 found.** Six kinds are refused (`number`, `dualList` and
  `popup`, which the Export dialog needs, plus `image`, `component` and
  `windowEmbed`). Fifteen fields of read kinds are not read, and they sort
  into three kinds of reason:
  - **own**, a choice the web makes for itself: `focused` (5 kinds), a
    dropdown's `open` and `scrollOffset`;
  - **layout**, a terminal hint the web lays out its own way: a text
    field's `blockCaret`, `maxVisibleChars`, `completionsVisibleRows` and
    `elide`, and a tree's `wheelStep`;
  - **not yet**, something a plugin means that the web doesn't do: a text
    field's selection (`selStart`/`selEnd`) and a toggle's `mnemonic`.
- **Step 2 (done): meaning is separated from layout hints in the
  contract.** The wire format doesn't change, so no plugin, user plugins
  included, has to. The contract says which fields are hints instead:
  - 27 fields of the Rust `WidgetSpec` carry `@layoutHint` in their docs
    ("a hint in the terminal's terms: a client may lay it out its own
    way"). The tag reaches `fresh.d.ts` and the plugin API reference, so
    plugin authors see it too.
  - The tagged fields are sizes and spacing in cells or rows
    (`labelWidth` on six kinds, `fieldWidth`, `visibleRows` on three
    kinds, `itemHeight`, `indentCols`, `minRows`/`maxRows`,
    `maxVisibleChars`, `completionsVisibleRows`, `widthCols`/`widthPct`,
    the `rows` of an image or an embedded window), and terminal paint
    choices (`blockCaret`, `cardBorders`, a divider's glyph `ch`, how a line
    too long is marked, `elide`, and the wheel's step).
  - The generator emits them as a type, `WidgetLayoutHint`
    (`"text.fieldWidth" | …`).
  - The contract test now takes a hint as needing no reason to go unread.
    It also refuses a "layout" reason for a field the contract doesn't
    mark, so the web can't quietly ignore meaning by calling it layout.
    The web's `NOT_READ` shrank from 15 entries to 10: what remains is its
    own choices (focus, a menu's open state) and real gaps.
  - **Meaning and size mixed in one field.** A text field's `rows` is a
    size, but `1` also means single-line (Enter submits) and `2` or more
    multi-line. So it is not marked a hint. Splitting it (a `multiline`
    flag, with `rows` a hint) would change the wire format, so it is left
    for a deliberate API change.
  - **"own" fields.** `focused` and a dropdown's `open`/`scrollOffset` are
    state a plugin sets or reads back, not intent. They may belong in
    events rather than in the spec; that is also an API change, for later.
- **Step 3 (done): a conformance suite.** 27 fixtures in
  `crates/fresh-editor/tests/widget_conformance/*.json`. Each holds a spec,
  steps as a plugin sends them, and the `widget_event`s the plugin must
  hear. A step is a `widgetMutate` mutation, or a `widgetCommand` action:
  `activate`, `selectMove`, `focusAdvance`, `textInputChar`,
  `textInputKey`, or `key`. Each client routes `key` to the focused control
  and then the panel's own key handling, not to the mode's bindings.
  - **Both clients run the same files.** The terminal
    (`tests/e2e/plugins/widget_conformance.rs`, with
    `tests/plugins/test_widget_conformance.ts`) mounts each spec as a
    plugin would, applies the steps through the plugin API, and records
    what the plugin hears; a fixture that throws is named in the results.
    The web (`web-client/app/test/widget_conformance.test.mjs`) does the
    same against its widget runtime on the tree library's memory backend,
    calling `mutate`/`command` as its `widgetMutate`/`widgetCommand` do.
  - **The terminal is the reference.** `FRESH_CONFORMANCE_RECORD=1`
    records its events into the fixtures, for review. The steps are
    plugin-level, so each client stays free in how a user produces them
    (a click, a tap, a key). A fixture whose steps should do nothing also
    has a step that does something, so "nothing" is not a broken run.
  - **What the first runs found and fixed on the web:**
    - Ten of the first eleven agreed at once.
    - The web ignored editing keys a plugin sends to a text field. It
      leaves those to the browser's own field, and no browser event
      carries a plugin's key. Now the web makes the edit itself, one
      Unicode scalar at a time as the terminal does: Backspace, Delete,
      Space, caret moves (Left/Right, and Home/End of the line) reported
      as a `change`, and Enter in a multi-line field. A markdown document
      takes none of them, as in the terminal.
    - The web threw on the plugin-facing `textInputKey` action. Fixed.
    - The web didn't recognise `Escape` from a plugin: the page calls it
      `Esc`. Fixed.
  - **Five divergences were tracked** at first, in the web test's
    `DIVERGES`, which fails if one starts to agree or throws. Two were
    API questions, settled in §12: the web now clamps focus off a
    disabled control as the terminal does. Three remain, not done yet:
    plugin-sent selection (`S-Home`), word delete (`C-Backspace`) and
    undo (`C-z`). The web's plugin-key path needs a selection model and
    an undo history of its own for them.
  - **API findings, from writing the fixtures**, all settled in §12: the
    `key` action's key names differed between the clients; the terminal
    required fields the web defaulted; and three behaviours (radios
    wrap, `selectMove` is list-only, `setFocusKey` sends no `focus`
    event) needed a decision whether to keep them.
- **Step 4 (done, §13): the refused kinds drawn natively.** `number`,
  `dualList`, `popup`, `image` and `component` are drawn by the web in its
  own terms, with the suite keeping them honest; Export now opens in the
  browser. Only `windowEmbed` is still refused.

## 12. API decisions from the conformance suite

The suite (§11, step 3) found five places where the two clients answered
a plugin differently, or where the API's behaviour was an accident rather
than a choice. Each is settled without a breaking change: no plugin,
user plugins included, has to change. Each decision is pinned by a
fixture both clients pass.

1. **Focus can't rest on a control that doesn't take it.** `setFocusKey`
   naming a disabled control, or a key no control has, clamps focus to
   the first control that takes it, whatever had focus before (to none,
   on a panel that doesn't focus its first control on mount; the clients
   agree there too). That was
   the terminal's rule (`rerender_widget_panel`); the web kept the key
   and ignored the next activation. The web now clamps the same way,
   through its existing `refocus`. Fixtures: `button_disabled`,
   `toggle_disabled`, `focus_clamp_disabled` (focus starts elsewhere, so
   "first" is told apart from "previous"), `focus_unknown_key`.
2. **Key names: both forms, on both clients.** The `key` action reads
   `Shift+Tab`, `Ctrl+z`, `Alt+x` and the editor's own `S-Tab`, `C-z`,
   `M-x`, in any case and order (`Ctrl+Shift+Left`, `shift+ctrl+left`);
   `+` is a key too (`Ctrl++`), and a capital letter is shifted
   (`Ctrl+Z` is `C-S-z`). The terminal's parser (`fresh-editor-core`
   `Key::parse`) read only the dash forms (`Shift+Tab` worked only because
   it is also a key name), and dropped the rest without a word, although
   its docs and `widgets.ts` showed the plus form. The plus prefixes are
   now read as the dash ones, wherever the editor reads a key written as
   one string (`parse_key_seq`: a plugin mode's bindings and their
   labels, and a keybinding file's compact `chord` field, where
   `"Ctrl+s"` used to be refused with a warning and now binds). A keybinding's separate
   `key`/`modifiers` fields are unaffected. The web read only exact-case
   `Ctrl+`/`Alt+`/`Shift+` in that order; it now reads keys as the
   terminal does (`pageKeyOf`). Fixture: `key_plus_forms`; a parser unit test covers the rest.
3. **Required fields: the terminal's set, on both clients.** A spec field
   is required when it is content: a toggle's or button's `label`, a
   list's `items`, a tree's `nodes`, a dropdown's or radio's `options`, a
   container's `children`, and so on (`REQUIRED` in `widget_spec.js`).
   The web used to default them, so a spec that drew in the browser was
   refused in the terminal. Now it refuses them too, null or left out. Two fields the
   terminal required are state with an obvious empty value, and now have
   one there: a toggle's `checked` (unchecked) and a list's or tree's
   `itemKeys` (none). A list or tree with items still needs one key per
   item, no two alike (`item_keys_problem`); the web now checks that the
   same way (`keysFor`). Two gaps are left, both small: the web also
   checks a list nested in a list's `itemSpecs`, which the terminal
   doesn't, and it doesn't yet check the keys of a `setItems` or
   `appendTreeNodes` mutation, which the terminal does. And "left out"
   means the property is absent: a JS `itemKeys: undefined` reaches the
   terminal as null, which it refuses. `widgets.ts`'s `list()`/`tree()`
   still type `itemKeys` as required, so a TS plugin using them always
   sends it. Fixtures: `spec_requires_*`,
   `toggle_checked_default`, `list_item_keys_required`,
   `list_empty_without_item_keys`. (A `spec_requires_*` fixture pins that
   both refuse, not why; the reason is in each client's log.)
4. **An invalid spec is refused the same way.** In the terminal,
   `mountWidgetPanel`, `updateWidgetPanel`, `mountSidebarSection`,
   `mountFloatingWidget`, `updateFloatingWidget` and `setPromptToolbar`
   log the reason and return `false`. The web threw from them. It now
   logs and returns `false` too (`refusedSpec` in `editor_plugins.js`).
   A kind the web doesn't draw yet (§11) is still thrown: the spec is
   valid, and the terminal draws it. So is any other error. Both conformance drivers record a refused mount as the
   event `["", "refused", {}]`, so the fixtures above pin that both
   clients refuse, not only that neither crashes.
5. **Kept, and now documented:** radio groups wrap at their ends;
   `selectMove` moves a list's selection only (a tree has `key("Up")`);
   `setFocusKey` sends no `focus` event, because the plugin asked for
   the move, while `focusAdvance` and a user's move do. Changing any of
   these would break plugins that rely on them for no gain the suite
   showed.

## 13. Stage 4, step 4: the refused kinds drawn on the web

Five of the six kinds the web refused are now drawn, each as the page's
own control, and each held to the terminal by fixtures recorded there
first (the suite now has 60). The only built-in that used any of them was
Export (`number`, and an `image` for its preview); `dualList`, `popup` and
`component` are used by no built-in, but a user plugin may send them.

- **`number`**: the value between a − and a + that step it (disabled at a
  bound), in the browser's own field. Not being edited, the field shows
  the value; a press on it, Enter or a digit typed opens an edit, which
  Enter or Tab commits and Esc or leaving abandons. The rules the plugin
  hears are the editor's to the digit: how the value is shown and what an
  edit opens on (`0.25` as `25%`, edited as `25`), how a draft is read
  back (as Rust reads an `f64`, scaled and rounded half away from zero),
  and the clamping (`js/number_field.js`). Its unit test holds it to what
  rustc printed for 25 values, among them the ones where JavaScript's
  own formatting differs: an exact tie at the fourth place (Rust rounds
  to even, `toFixed` up), a negative zero, an integer past the i64 range
  (Rust saturates), 1e21 and up, infinities and NaN. What is typed or
  pasted keeps only a number's characters, as the editor types only
  those. A stepper is off where a step would move nothing. Eleven fixtures: stepping, clamping, the edit's
  keys, typing to begin one, Esc, Tab, integers, percents, `setNumber`.
- **`dualList`**: the two columns side by side, headed in the editor's
  words (`settings.dual_list_*`, fetched as the status bar's are), with
  buttons between them that move the cursor's item across and reorder the
  chosen ones; a press on a row puts the cursor there, a double press
  moves it. (The buttons and the double press are the page's own
  gestures, which the terminal has no counterpart for; each sends a
  `change` the keys could make.) The keys are the editor's (`dual_list::apply_op`, ported
  move for move). Seven fixtures.
- **`image`**: a program's picture by its handle (`captureProgramImage`'s,
  which the web already kept) as the page's image at its own size; with
  none, a blank that holds its rows where there is room and gives them up
  where there is not. A Tab stop when it asks, scrolled by the keys that
  scroll what holds it.
- **`popup`**: a layer over the panel, at its anchor (rows and columns
  read as the page's lines and characters), over the page when
  `screenSpace`. **`component`**: only what it holds.
- **`windowEmbed`** stays refused: another window inside a panel is a
  different piece of work (the web would need to draw a second editor
  window in place).

**What drawing them found:**

- **A component's focus trap did not hold in a dialog (fixed).** Its
  docs say Tab cycles inside a component, and the terminal's description
  does make it a focus scope. But the focus tree's `active_scope` gave
  the topmost modal layer (every plugin dialog is one) priority over any
  scope inside it, so in a dialog Tab went round the whole panel. Now the
  scope Tab goes round (`traversal_scope`, read by `focus_scope` and
  `move_focus` only) is the innermost scope inside the modal. Confinement
  itself (autofocus, the marks a scope keeps, focus's fallback) stays the
  modal's. A first try changed `active_scope` itself, and the suite caught
  it: a plugin's `setFocusKey` out of a component was then held inside
  it. A review then found the same hold left by a race: `setFocusKey`
  writes the panel's focus at once and the tree's follows on the next
  frame, so a Tab sent before that frame walked from the old focus, in
  the component. A move now starts from the panel's focus as the
  registry has it (`advance_panel_focus_in_tree`). The full e2e run
  failed only this fixture before that fix; afterwards it passed five
  runs in a row, two of them with every CPU kept busy. The component's
  own registration is now `skip_traversal`, so Tab never stops on the
  wrapper. On the web, `tabRing` confines Tab the same
  way. Fixtures: `component_tab_trap`, `component_focus_advance`,
  `component_from_outside`; a fresh-ui test covers a scope in a modal.
- **A dual list's seed was drawn but not used (fixed).** The terminal
  drew the cursor where the spec's `activeIncluded` and cursors say, but
  its keys started from `false, 0, 0` (`apply_op`, `pointer_focus_cell`
  and `set_included_state` each seeded so). All three now seed from the
  spec, and the web reads the seed too. `dual_list_seed` pins it, and so
  does a unit test in `dual_list.rs`.
- **A dialog sized in the editor's cells.** Export lays itself out in
  terminal cells (`getScreenSize`): its preview's blank was 32 rows, and
  the web's rows are taller than a cell (controls, gaps), so its buttons
  started below the dialog's edge. Rather than make the plugin know, the
  web lays out a dialog that fills its height (`"fill"`) its own way: the
  form and what is beside it share the room the buttons leave, each
  scrolling on its own. A Playwright test opens Export, checks the
  buttons are in view, and drives the font size by click, arrows and
  typing. The `rows` hints did what §11 meant them to: the web was free
  to read them its own way.

## 14. inty `d139d75`: the workarounds it removes

CI pinned inty at `6d0b393` through stage 4. Its main branch at `d139d75`
fixes most of what the generator and the web client worked around (each
checked with a minimal reproduction, and against Fresh's own code). CI now
pins a later main, `c08085b`, which also fixes an optional parameter in a
`const`'s function type, and on which Fresh passes as it does on
`d139d75` (an intermediate revision, `6b79a86`, added a temporal-dead-zone
check that flagged 269 callbacks stored for later; `c08085b` follows them
and flags none). The pin has since moved to `38d0424`, where a module's
type names are its own and those of what it imports: a type of a module it
doesn't import is named in a comment, `/** import type { Pane } from
"./view.js" */` (before, it was known if that module happened to be
checked earlier in the run). It is now `a328ef5`, which no longer drops
the checks that wait for a module's importers when that module is given
before them (as `js/*.js` gives them), and so found two places in
`api.js` that passed what the types don't take: `fresh.pick` gave
`Palette.open`, which picks strings, values of other types, and
`findInBuffer` left fields out of a `SearchOptions`. Neither failed at run
time.

- **Thenables.** A row with a `then` is awaitable. The generator writes
  `interface ProcessHandle<T> extends PromiseLike<T>` as a row with
  `then: <R>(ok: (value: T) => R, fail?: (error: Error) => R) =>
  Promise<R>`, so it awaits and chains as a promise does, and a
  `Promise<T> & {…}` intersection merges the same way. That brings
  `spawnProcess`, `spawnBackgroundProcess`, `spawnHostProcess`,
  `runOnTarget`, `httpFetch`, `openMachine`, `FreshMachine` and
  `searchBuffer` into the header. inty takes a generic function type only
  at a declaration's top, so a member whose result is such a record
  inline (`searchBuffer`'s) gets it named (`SearchBufferHandle`).
- **Optional fields in a union's members.** Fixed in inty, so the
  generator's rewrite of them to `x: T | Undefined` is deleted: a caller
  may leave such a field out again.
- **Rest parameters.** `t(key, ...args)` and `pathJoin(...parts)` are
  written as the API has them; their bounded overrides are gone. (`t`'s
  arguments are a type parameter, as the API's `unknown[]`: a map is
  passed, but inty no longer insists.) A rest parameter stays an array in
  a host's view, unchecked members included.
- **Memory.** An inty regression between the two revisions (over 13 GB
  checking the web client) is fixed at `d139d75`, which checks it in
  about 5 s.

What the stricter inty found on the web, all fixed:

- Optional arguments are now read as possibly missing (`T | Undefined`):
  the options of `mountWidgetPanel`, `mountSidebarSection` and
  `mountFloatingWidget`, `createBufferGroup`'s `inTabOf`, two markers'
  `endLine`, `createWindowWithTerminal`'s `adoptWindow`. None failed at
  run time; each is now typed.
- `createTerminal()` with no options threw (it read `opts.windowId`): a
  real bug, now fixed, and the member is checked `exact`.
- A rejection handed on as an `Error` without being one (`getHighlights`).
- With `ProcessHandle` declared, the web's process handles are checked:
  `runOnTarget` and `spawnHostProcess` threw on `processId`, which the API
  promises. Each handle now has an id, and the command is kept among the
  plugin's processes until it ends, so `isProcessRunning` and
  `killProcess` know it (each process says how it is killed and, when its
  input is piped, written to). The background handle's extra `catch` (not
  in the API) is gone. `spawnHostProcess` refuses a `stderrTo` it cannot
  honour rather than drop it. The web's own server-process type, which
  shared the name, is `HostProcess`.
- `pathJoin` and `t` are rest-parameter functions on the web too: before,
  `pathJoin` took at most eight parts and dropped the rest.
- Five members typed by hand for want of these forms are checked against
  the API: `pathJoin`, `openMachine`, `runOnTarget`,
  `spawnBackgroundProcess`, `spawnHostProcess`. `httpFetch` stays by
  hand: the web answers a promise of the result, not a handle.

Still open in inty (reported upstream): an explicit `undefined` for an
optional field; narrowing a field by a test on it (`s.min !== null`), now
met more often since optional values are typed as possibly missing;
`String[]` where a `Json` value is wanted; `BigInt` and `Object.is`; and
`class … extends`, by design.
