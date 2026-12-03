// Words as the UI writes them.

// `n` and `word`, plural unless there is one: "1 file", "3 files".
/** function plural(n: Number, word: String) => String */
export function plural(n, word) { return `${n} ${word}${n === 1 ? "" : "s"}`; }

// `%{name}` parts of a string, each its argument (left as it is when there
// is none), as the editor fills them (fresh-i18n `interpolate`).
/** function interpolate(template: String, args: Dict<String>) => String */
export function interpolate(template, args) {
  const own = Object.keys(args);
  let out = "";
  let at = 0;
  for (;;) {
    const open = template.indexOf("%{", at);
    const close = open < 0 ? -1 : template.indexOf("}", open + 2);
    if (close < 0) return out + template.slice(at);
    const name = template.slice(open + 2, close);
    const value = own.includes(name) ? args[name] : undefined;
    out = out + template.slice(at, open) + (value === undefined ? template.slice(open, close + 1) : value);
    at = close + 1;
  }
}
