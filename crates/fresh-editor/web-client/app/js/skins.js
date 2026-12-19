// Skins: how the whole client looks — the frame around the editor, the
// chrome's layout and density, and (through an editor theme) the buffers.
//
// A skin is a folder of plain web files the server serves at
// `skins/<id>/` (a built-in one) or `workspaces/<ws>/skins/<id>/` (one from
// the workspace's host; `src/skins.rs`): a `skin.css` whose header names it, and
// optionally a `furniture.html` of decorative markup and a `theme.json`.
// The client never runs anything a skin brings. Applying one:
//
//   - `<html>` carries `skin-<id>` for the skin and each skin it extends,
//     and `frame-full` or `frame-bezel`;
//   - each skin's stylesheet is linked after the page's own, base first, so
//     its relative `url()`s resolve inside its folder;
//   - its furniture is rebuilt inside `#device` from inert elements;
//   - `--ui-scale` is its density, and the editor's cell is measured again;
//   - when the skin is picked (not on every load), its editor theme becomes
//     the editor's theme, through the theme picker's own command.
//
// The choice is per browser (store.js); `?skin=<id>` overrides it, to
// recover from a skin that hides the way back.

import { rpcIn, attemptIn, failure } from "./rpc.js";
import { $ } from "./dom.js";
import { listOf, found } from "./maybe.js";
import { read } from "./store.js";
import { firstSkin, skinId } from "./settings.js";
import { narrowWindow, onNarrowChange } from "./narrow.js";

// The storage key under which an older client kept the skin chosen in
// this browser (a JSON string), read once to move it to the configuration.
const KEY = "fresh-web:skin2";

// The skin an older client chose in this browser.
/** function browserSkin() => String | Null */
function browserSkin() { return read(KEY); }

// Whether the system prefers a dark page, and its changes.
/** function prefersDark() => Boolean */
function prefersDark() { return window.matchMedia(DARK).matches; }
const DARK = "(prefers-color-scheme: dark)";
// What furniture may be built from: decoration, nothing interactive.
const TAGS = new Set(["div", "span", "i", "b", "em", "strong", "small", "p"]);
// The live values furniture can show, and how often they are refreshed.
const VALUES = ["cpu", "mem", "memText", "load", "uptime", "errors", "warnings", "buffers", "time"];
const HOST_VALUES = new Set(["cpu", "mem", "memText", "load", "uptime"]);
const REFRESH_MS = 3000;

// The skin `id` among `all`, if listed.
/** function skinIn(all: SkinInfo[], id: String) => SkinInfo | Null */
function skinIn(all, id) { return all.find((s) => s.id === id) ?? null; }
// Skin `id` and what it extends, the base first (a loop, or a chain past
// eight, is cut).
/** function chainOf(all: SkinInfo[], id: String, depth: Number) => SkinInfo[] */
function chainOf(all, id, depth) {
  const s = skinIn(all, id);
  if (s === null || depth >= 8) return [];
  const base = s.extends;
  const below = base === null ? [] : chainOf(all, base, depth + 1);
  return below.some((x) => x.id === s.id) ? below : [...below, s];
}
// What a chain of skins comes to: the last to set each wins (`base(id)`:
// where skin `id`'s files are served).
/** type ResolvedSkin = {
 *   id: String,
 *   name: String,
 *   chain: String[],
 *   frame: String,
 *   scale: Number,
 *   furniture: String | Null,
 *   themes: SkinThemes | Null,
 * } */
/** function noShown() => ResolvedSkin[] */
function noShown() { return []; }
/** function resolvedSkin(
 *   id: String,
 *   chain: SkinInfo[],
 *   base: (String) => String,
 * ) => ResolvedSkin */
function resolvedSkin(id, chain, base) {
  const scales = chain.flatMap((s) => { const x = s.scale; return x === null ? [] : [x]; });
  const furniture = chain.flatMap((s) => { const x = s.furniture; return x === null ? [] : [`${base(s.id)}${x}`]; });
  // A light and dark pair, or one theme for both; the last skin to name
  // either wins.
  const themes = chain.flatMap((s) => {
    const pair = s.themes ?? null, one = s.theme;
    return pair !== null ? [pair] : one === null ? [] : [{ light: one, dark: one }];
  });
  return {
    id,
    name: chain.slice(-1).map((s) => s.name).at(0) ?? id,
    chain: chain.map((s) => s.id),
    frame: chain.slice(-1).flatMap((s) => listOf(s.frame)).at(0) ?? "full",
    scale: scales.at(-1) ?? 1,
    furniture: furniture.at(-1) ?? null,
    themes: themes.at(-1) ?? null,
  };
}
// Where skin `id`'s files are served: a built-in skin's beside the
// client's own files, a user skin's through workspace `ws`, whose host has
// it.
/** function skinBase(all: SkinInfo[], ws: WindowId, id: String) => String */
function skinBase(all, ws, id) {
  const s = skinIn(all, id);
  return s !== null && s.source === "user" ? `workspaces/${encodeURIComponent(ws)}/skins/${id}/` : `skins/${id}/`;
}

/** function noSkins() => SkinInfo[] */
function noSkins() { return []; }

// A bezel needs room: in a narrow window (narrow.js) the client fills it,
// so the frame on screen is `full` whatever the skin asks.
/** function frameShown(frame: String) => String */
function frameShown(frame) { return frame === "bezel" && narrowWindow() ? "full" : frame; }

export class Skins {
  // `editor`: what skins ask of the editor (js/main.js).
  /** method constructor(editor: SkinsEditor) => Undefined */
  constructor(editor) {
    const port /*: SkinsEditor */ = editor;
    this.editor = port;
    this.all = noSkins();
    this.current = noShown(); // the resolved skin on screen: a list of at most one
    this.timer = 0;
    this.applying = Promise.resolve(undefined); // the skins being put on, in order
    // The skin the page's address names (`?skin=`), until another is
    // chosen on it: none, or one.
    /** this.override: String[] */
    this.override = [];
  }

  // `<html>`'s `frame-*`: the frame on screen (a skin's `.frame-bezel`
  // rules hold only while its bezel shows).
  /** method showFrame(frame: String) => Undefined */
  showFrame(frame) {
    const html = document.documentElement;
    for (const c of [...html.classList]) if (c.startsWith("frame-")) html.classList.remove(c);
    html.classList.add(`frame-${frameShown(frame)}`);
  }

  // List the skins and put the chosen one on: before the first paint, so
  // the editor's cell is measured in the skin's font.
  async load() {
    // The window crossing the width a bezel needs changes the frame shown.
    onNarrowChange(() => { for (const sk of this.current) this.showFrame(sk.frame); });
    // The system turning light or dark repaints a skin with a pair.
    window.matchMedia(DARK).addEventListener("change", (_e) => { void this.editor.useTheme(this.theme()); });
    await this.reread();
    this.override = listOf(new URLSearchParams(location.search).get("skin")).map(skinId).filter((id) => skinIn(this.all, id) !== null);
    // A configuration that names no skin yet is given one, once: what an
    // older client kept in this browser, or Classic for a theme of the
    // user's own (settings.js).
    const configured = listOf(this.editor.savedSkin());
    const first = configured.length === 0 ? listOf(firstSkin(browserSkin(), this.editor.configTheme())).filter((id) => skinIn(this.all, id) !== null) : [];
    for (const id of first) this.editor.saveSkin(id);
    await this.apply(this.wanted([...configured, ...first]));
  }

  // The skin to show: the address's, else the first of `saved` known (an
  // old id as the skin it is now), else the default.
  /** method wanted(saved: String[]) => String */
  wanted(saved) {
    return [...this.override, ...saved.map(skinId)].find((id) => skinIn(this.all, id) !== null) ?? "default";
  }

  // The editor theme the page is painted in: the skin's dark or light one,
  // as the system prefers; for a skin that names none (Classic), the
  // configuration's `theme`.
  /** method theme() => String */
  theme() {
    const pair = this.current.flatMap((s) => listOf(s.themes)).at(0) ?? null;
    return pair === null ? this.editor.configTheme() : prefersDark() ? pair.dark : pair.light;
  }

  // The configuration changed (here or in another client): the skin it
  // names now goes on, and the theme follows (Classic's is the
  // configuration's).
  async follow() {
    const want = this.wanted(listOf(this.editor.savedSkin()));
    if (want !== this.current.map((s) => s.id).at(0)) await this.apply(want);
    else await this.editor.useTheme(this.theme());
  }

  // The skins as the server lists them now (on failure, as they were, and
  // why is reported).
  async reread() {
    // (The user's own from the window shown's host.)
    try { this.all = (await rpcIn(this.editor.workspace(), "skin.list", {})).skins; } catch (e) { this.editor.report(`Skins: ${failure(e)}`); }
  }

  byId(id) { return skinIn(this.all, id); }

  // The name of the skin on screen (the skin button's label; none yet: "").
  /** method label() => String */
  label() { return this.current.map((s) => s.name).at(0) ?? ""; }

  // Where a skin's files are served: a built-in skin's beside the client's
  // own files, a user skin's through the workspace whose host has it.
  base(id) { return skinBase(this.all, this.editor.workspace(), id); }

  // A skin with what it extends folded in: the chain base first; the last
  // skin to set a frame, scale, furniture or theme wins.
  resolve(id) {
    const all = this.all, ws = this.editor.workspace();
    return resolvedSkin(id, chainOf(all, id, 0), (x) => skinBase(all, ws, x));
  }

  // Put a skin on screen. One at a time, in order: a quick run through the
  // picker never ends with an earlier skin's furniture over a later one.
  apply(id) {
    this.applying = this.putAfter(this.applying, id);
    return this.applying;
  }
  async putAfter(before, id) {
    await before;
    await this.put(id);
  }

  async put(id) {
    const sk = this.resolve(id);
    const html = document.documentElement;
    for (const c of [...html.classList]) if (c.startsWith("skin-")) html.classList.remove(c);
    for (const c of sk.chain) html.classList.add(`skin-${c}`);
    this.showFrame(sk.frame);
    html.style.setProperty("--ui-scale", String(sk.scale));
    // The skin's stylesheets replace the last skin's once they have loaded,
    // so the page never shows between two skins.
    const old = [...document.querySelectorAll("link[data-skin]")];
    // Before the last skin's, so the new one wins once the old goes.
    const place = (l) => {
      for (const a of old.slice(0, 1)) { document.head.insertBefore(l, a); return; }
      document.head.appendChild(l);
    };
    await Promise.all(sk.chain.map((c) => new Promise((resolve) => {
      const l = document.createElement("link");
      l.setAttribute("rel", "stylesheet");
      l.setAttribute("href", `${this.base(c)}skin.css`);
      l.dataset.skin = c;
      l.addEventListener("load", (_e) => { resolve(undefined); });
      l.addEventListener("error", (_e) => { resolve(undefined); });
      place(l);
    })));
    for (const l of old) l.remove();
    await this.furnish(sk.furniture);
    this.current = [sk];
    this.editor.shown();
    // Its theme with it (none yet while the client starts: the theme
    // plugin puts the skin's on when it is ready).
    await this.editor.useTheme(this.theme());
    // Fonts the skin brings change the cell only once they are in.
    await document.fonts.ready;
    this.editor.remeasure();
    this.refresh();
  }

  // Build the furniture inside #device from inert elements: only TAGS,
  // their class, data-bind / data-bind-var, and text.
  async furnish(url) {
    const host = $("#device");
    host.textContent = "";
    for (const u of listOf(url)) await this.furnishFrom(host, u);
  }
  async furnishFrom(host, url) {
    let text = "";
    try { const r = await fetch(url); if (r.ok) text = await r.text(); } catch {}
    const doc = new DOMParser().parseFromString(`<body>${text}</body>`, "text/html");
    let budget = 400;
    const copy = (nodes, parent) => {
      for (const n of nodes) {
        if (budget-- <= 0) return;
        if (n.nodeType === Node.TEXT_NODE) {
          if (n.textContent.trim() !== "") parent.appendChild(document.createTextNode(n.textContent));
        } else if (n.nodeType === Node.ELEMENT_NODE && TAGS.has(n.tagName.toLowerCase())) {
          const e = document.createElement(n.tagName.toLowerCase());
          for (const cls of listOf(n.getAttribute("class"))) e.className = cls;
          for (const bind of listOf(n.getAttribute("data-bind"))) if (VALUES.includes(bind)) e.dataset.bind = bind;
          for (const m of listOf(/^(--[a-z0-9-]+):([A-Za-z]+)$/.exec(n.getAttribute("data-bind-var") ?? ""))) if (VALUES.includes(m[2])) e.dataset.bindVar = m[0];
          copy(n.childNodes, e);
          parent.appendChild(e);
        }
      }
    };
    copy(doc.body.childNodes, host);
  }

  // Live values for the furniture: the client's own counts, and the host's
  // load while some furniture shows it.
  async refresh() {
    clearTimeout(this.timer);
    const bound = [...document.querySelectorAll("#device [data-bind], #device [data-bind-var]")];
    if (bound.length === 0) return;
    // What each shows: a value (`data-bind`: its name), or a CSS variable
    // set to one (`data-bind-var`: "--variable:name").
    const names = bound.flatMap((e) => [...found(e.dataset.bind), ...found(e.dataset.bindVar).map((b) => b.split(":")[1])]);
    const v = this.localValues();
    if (names.some((n) => HOST_VALUES.has(n))) {
      // (The window shown's host's, as the refresh starts.)
      const o = await attemptIn(this.editor.workspace(), "host.stats", {});
      if (o.kind === "ok") for (const [k, x] of Object.entries(o.value)) v.set(k, String(x));
    }
    for (const e of bound) {
      for (const name of found(e.dataset.bind)) for (const x of found(v.get(name))) e.textContent = x;
      for (const bv of found(e.dataset.bindVar)) {
        const [prop, name] = bv.split(":");
        for (const x of found(v.get(name))) e.style.setProperty(prop, x);
      }
    }
    this.timer = setTimeout(() => { this.refresh(); }, REFRESH_MS);
  }

  localValues() {
    const c = this.editor.counts();
    const d = new Date();
    return new Map([
      ["buffers", String(c.files)],
      ["errors", String(c.errors)],
      ["warnings", String(c.warnings)],
      ["time", `${String(d.getHours()).padStart(2, "0")}:${String(d.getMinutes()).padStart(2, "0")}`],
    ]);
  }

  // Put a skin on (its editor theme comes with it) and keep it in the
  // editor's configuration.
  async choose(id) {
    if (this.byId(id) === null) return;
    this.override = [];
    this.editor.saveSkin(id);
    await this.apply(id);
    this.editor.say(`Skin: ${this.resolve(id).name}`);
  }

  // The picker: moving through the list tries each skin on; Escape puts
  // the one before back. The list is read again, so a skin just added to
  // the skins folder is there.
  async pick() {
    await this.reread();
    const before = this.current.map((s) => s.id).at(0) ?? "default";
    this.editor.pick({
      title: "Skin",
      value: "",
      items: this.all.map((s) => ({
        label: s.name,
        detail: [s.id === before ? "current" : "", s.description, s.source === "user" ? "skins folder" : ""].filter(Boolean).join(" · "),
        value: s.id,
      })),
      start: Math.max(0, this.all.findIndex((s) => s.id === before)),
      onChange: (it) => { this.apply(it.value); },
      onAccept: (it) => { this.choose(it.value); },
      onCancel: () => { this.apply(before); },
    });
  }

  // The next (or previous) skin in the list.
  cycle(dir) {
    if (!this.all.length) return;
    const i = this.all.findIndex((s) => s.id === this.current.at(0)?.id);
    this.choose(this.all[(i + dir + this.all.length) % this.all.length].id);
  }
}
