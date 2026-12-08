// The editor's plugins' side of the boundary (editor_plugins.js): plain
// JavaScript, not type-checked, as the plugins are not; its typed surface
// is plugin_scope.d.js. A plugin runs in a scope of its own (its
// `globalThis`), where its handlers are found by name.

// A plugin's scope: the page's globals, and its own over them.
export const newScope = () => Object.create(globalThis);

// The plugin API object, as the global `editor` of the scope.
export const setEditor = (scope, editor) => { scope.editor = editor; };

// Run a plugin's code in its scope, with the globals the editor's plugin
// runtime gives a plugin: `getEditor()` and `registerHandler(name, f)`.
export const runIn = (scope, js, getEditor) => {
  const registerHandler = (name, f) => { scope[name] = f; };
  new Function("getEditor", "registerHandler", "globalThis", js)(getEditor, registerHandler, scope);
};

// The scope's handler `name` (none: it has no function of that name).
export const handlerOf = (scope, name) => (typeof scope[name] === "function" ? [scope[name]] : []);

// What a handler returned, as a promise of nothing: one that rejects when
// it threw asynchronously.
const settled = (r) => (r instanceof Promise ? r.then(() => undefined) : Promise.resolve(undefined));

// Run a hook's handler with what the hook gives.
export const callHook = (f, e) => settled(f(e.args));

// Run a handler with nothing (a command, a timer, a mode's key).
export const callBare = (f) => settled(f(undefined));

// The names a plugin's hooks are kept under: a handler given as a function
// (not by name) is kept in the scope under a name of its own, made once.
export const newHandlerNames = () => ({ anon: new WeakMap(), count: 0 });

// The name handler `h` (a name, or a function) is kept under.
export const nameHandler = (scope, names, h) => {
  if (typeof h !== "function") return String(h);
  const known = names.anon.get(h);
  if (known !== undefined) return known;
  const name = `__anon_on_${++names.count}`;
  names.anon.set(h, name);
  scope[name] = h;
  return name;
};

// The name handler `h` was kept under, if it was (none: a function never
// given).
export const handlerNamed = (names, h) => {
  if (typeof h !== "function") return [String(h)];
  const known = names.anon.get(h);
  return known === undefined ? [] : [known];
};

// A value a plugin gave, as what it is: nothing (null or undefined), a
// boolean, a number, a string, a list or an object of more such values,
// or something else (a function).
export const viewOf = (v) => {
  if (v === null || v === undefined) return { kind: "none" };
  if (typeof v === "boolean") return { kind: "boolean", value: v };
  if (typeof v === "number") return { kind: "number", value: v };
  if (typeof v === "string") return { kind: "string", value: v };
  if (Array.isArray(v)) return { kind: "list", items: v };
  if (typeof v === "object") return { kind: "object", fields: v };
  return { kind: "other" };
};

// JSON a plugin gave as a string, read.
export const parsed = (text) => JSON.parse(text);

// A JSON value (the editor's configuration, as the server gives it), as a
// value handed to a plugin: it is one as it is.
export const fromJson = (v) => v;

// An API the page itself offers the plugins (`getPluginApi`), as a value
// handed to them: an object of functions, as a plugin's own export is.
export const hostApi = (api) => api;
