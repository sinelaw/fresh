// Words as the UI writes them.

// `n` and `word`, plural unless there is one: "1 file", "3 files".
/** function plural(n: Number, word: String) => String */
export function plural(n, word) { return `${n} ${word}${n === 1 ? "" : "s"}`; }

// `%{name}` parts of a string, each its argument (left as it is when there
// is none), as the editor fills them (fresh-i18n `interpolate`).
/** function interpolate(template: String, args: Dict<String>) => String */
export function interpolate(template, args) {
  return template.replace(/%\{([^}]*)\}/g, (whole, name) => (Object.hasOwn(args, name) ? String(args[name]) : whole));
}
