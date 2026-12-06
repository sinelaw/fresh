// What this browser keeps between visits, by key: values as JSON in its
// local storage (kept per browser). A storage the browser refuses (a
// private window, a full quota) keeps nothing, and a value that cannot be
// read is none.

import { some, none } from "./maybe.js";

// What this browser kept under `key` (none: nothing, or nothing readable).
/** function read<T>(key: String) => T | Null */
export function read(key) {
  try {
    const text = localStorage.getItem(key);
    return text === null ? none() : some(JSON.parse(text));
  } catch { return none(); }
}
/** function write<T>(key: String, value: T) => Undefined */
export function write(key, value) {
  try { localStorage.setItem(key, JSON.stringify(value)); } catch {}
}
