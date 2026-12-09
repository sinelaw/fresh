// A window too narrow for the desktop's layout: a phone's. There the frame
// is `full` whatever a skin asks (skins.js), the side columns are drawers
// over the editor rather than columns beside it (chrome.js), and the editor
// shows one split at a time (app.js). `<html>` carries `layout-narrow`
// while it is, for the stylesheets.

const NARROW = "(max-width: 720px)";

// Whether the window is narrow now.
/** function narrowWindow() => Boolean */
export function narrowWindow() { return window.matchMedia(NARROW).matches; }

// `then` runs each time the window crosses that width, either way.
/** function onNarrowChange(then: () => Undefined) => Undefined */
export function onNarrowChange(then) { window.matchMedia(NARROW).addEventListener("change", (_e) => { then(); }); }
