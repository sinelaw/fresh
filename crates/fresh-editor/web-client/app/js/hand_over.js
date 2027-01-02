// A file of the workspace handed to the browser: what "open in the system's
// app" is for a page (the editor's `openInSystemApp`). The browser is the
// app this computer has for it: a PDF or a picture is opened in a tab of
// its own, where the browser shows it; when the browser refuses the tab (a
// pop-up blocker), or for any other file, the file is downloaded, as a link
// to it would be. A page (HTML, SVG) is downloaded too, never opened: a
// tab made from the page's own bytes would run what is in it as this page,
// with its token, and a downloaded file opens as a file, on its own.

// The types a browser shows in a tab, by extension.
/** const SHOWN: Map<String, String> */
const SHOWN = new Map([
  ["pdf", "application/pdf"], ["txt", "text/plain"],
  ["png", "image/png"], ["jpg", "image/jpeg"], ["jpeg", "image/jpeg"], ["gif", "image/gif"],
  ["webp", "image/webp"], ["avif", "image/avif"], ["bmp", "image/bmp"],
]);

// How long an object URL handed over is kept (ms): the tab or the
// download has read it by then.
const KEEP_MS = 60000;

// The type the browser shows file `path` as ("" for one it doesn't show:
// it is downloaded).
/** function shownType(path: String) => String */
export function shownType(path) {
  const m = /\.([^./\\]+)$/.exec(path);
  return (m === null ? "" : SHOWN.get(m[1].toLowerCase())) ?? "";
}

// The file's name, from its path.
/** function fileName(path: String) => String */
export function fileName(path) {
  return path.split(/[\\/]/).filter((x) => x !== "").at(-1) ?? "file";
}

// File `path`'s bytes handed to the browser: opened in a tab when it shows
// its type and lets one open; else downloaded. "opened" or "downloaded".
/** function handOver(path: String, bytes: Uint8Array) => String */
export function handOver(path, bytes) {
  const type = shownType(path);
  const url = URL.createObjectURL(new Blob([bytes], { type: type === "" ? "application/octet-stream" : type }));
  window.setTimeout(() => { URL.revokeObjectURL(url); }, KEEP_MS);
  // (Not "noopener": with it, a tab opened reads as one refused.)
  if (type !== "" && window.open(url, "_blank", "") !== null) return "opened";
  const a = document.createElement("a");
  a.setAttribute("href", url);
  a.setAttribute("download", fileName(path));
  document.body.appendChild(a);
  a.click();
  a.remove();
  return "downloaded";
}
