// What this browser keeps between visits, by key: values as JSON in its
// local storage (kept per browser) or its session storage (per tab). A
// storage the browser refuses (a private window, a full quota) keeps
// nothing, and a value that cannot be read is none.

import { some, none } from "./maybe.js";

/** type Area = "local" | "tab" */
/** function storage(area: Area) => Storage */
function storage(area) { return area === "local" ? localStorage : sessionStorage; }

/** function readIn<T>(area: Area, key: String) => T | Null */
function readIn(area, key) {
  try {
    const text = storage(area).getItem(key);
    return text === null ? none() : some(JSON.parse(text));
  } catch { return none(); }
}
/** function writeIn<T>(area: Area, key: String, value: T) => Undefined */
function writeIn(area, key, value) {
  try { storage(area).setItem(key, JSON.stringify(value)); } catch {}
}

// What this browser kept under `key` (none: nothing, or nothing readable).
/** function read<T>(key: String) => T | Null */
export function read(key) { return readIn("local", key); }
/** function write<T>(key: String, value: T) => Undefined */
export function write(key, value) { writeIn("local", key, value); }
// The same, kept for this tab only.
/** function readTab<T>(key: String) => T | Null */
export function readTab(key) { return readIn("tab", key); }
/** function writeTab<T>(key: String, value: T) => Undefined */
export function writeTab(key, value) { writeIn("tab", key, value); }

// The window (the workspace) this tab's page left for the one it loads:
// kept by the page that switches, taken once by the page that loads it,
// which tells its plugins (`active_window_changed`).
const WINDOW_LEFT = "fresh-web:window-left";
/** function leaveWindow(id: Number) => Undefined */
export function leaveWindow(id) { writeTab(WINDOW_LEFT, id); }
/** function windowLeft() => Number | Null */
export function windowLeft() {
  /** const id: Number | Null */
  const id = readTab(WINDOW_LEFT);
  writeTab(WINDOW_LEFT, null);
  return id;
}
