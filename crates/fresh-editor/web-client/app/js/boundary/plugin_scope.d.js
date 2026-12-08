// The typed surface of ./plugin_scope.js: what crosses into and out of the
// editor's plugins' own code (types/fresh.d.js: PluginScope,
// PluginFunction, HandlerRef, HandlerNames, HookEvent).

/** const newScope: () => PluginScope */
export const newScope;
/** const setEditor: <E>(PluginScope, E) => Undefined */
export const setEditor;
/** const runIn: <E>(PluginScope, String, () => E) => Undefined */
export const runIn;
/** const handlerOf: (PluginScope, String) => PluginFunction[] */
export const handlerOf;
/** const callHook: (PluginFunction, HookEvent) => Promise<Undefined> */
export const callHook;
/** const callBare: (PluginFunction) => Promise<Undefined> */
export const callBare;
/** const newHandlerNames: () => HandlerNames */
export const newHandlerNames;
/** const nameHandler: (PluginScope, HandlerNames, HandlerRef) => String */
export const nameHandler;
/** const handlerNamed: (HandlerNames, HandlerRef) => String[] */
export const handlerNamed;
/** const viewOf: (PluginValue) => PluginValueView */
export const viewOf;
/** const parsed: (String) => PluginValue */
export const parsed;
/** const fromJson: (Json) => PluginValue */
export const fromJson;
/** const hostApi: <E>(E) => PluginValue */
export const hostApi;
