/**
 * ABC notation, translated to LilyPond, for the compose plugin's `abc` tool
 * (`translate: "abc"`).
 */

import type { TextRange } from "./types.ts";

// ABC notation (abcnotation.com) writes a tune as letters: `C D E F | G2 G2 |`.
// The `abc` tool draws it with the same kept-running LilyPond as `lilypond`
// blocks, given the block translated here. abc2ly, which comes with
// LilyPond, isn't used: it gets chords, octave marks in chords and voices
// wrong, and this translation also records which ABC text each note came
// from, so the picture can show what the source pane's cursors are on.
//
// Translated: the header fields K (key, with clef= and octave=), M, L, Q
// and V (a voice, with clef= and octave=), also as inline [K:…] fields;
// notes with accidentals, octave marks and lengths, the key signature and
// accidentals that last to the bar line; rests (z, x, Z); chords; ties;
// slurs; tuplets ((3abc); broken rhythm (a>b); beams as written (notes with
// no space between them); bar lines and repeat signs; dynamics, hairpins
// and the common decorations; text annotations and chord symbols; lyrics
// (`w:` lines); and `%%score` (`{(RH1 RH2) | LH}`: braces a piano staff,
// parentheses the voices sharing a staff). Grace notes and volta numbers
// are skipped; other fields are ignored.

type Frac = [number, number];

function fracGcd(a: number, b: number): number {
  return b === 0 ? Math.abs(a) : fracGcd(b, a % b);
}
function frac(n: number, d: number): Frac {
  const g = fracGcd(n, d) || 1;
  return [n / g, d / g];
}
function fracMul(a: Frac, b: Frac): Frac {
  return frac(a[0] * b[0], a[1] * b[1]);
}
function fracAdd(a: Frac, b: Frac): Frac {
  return frac(a[0] * b[1] + b[0] * a[1], a[1] * b[1]);
}
function fracCmp(a: Frac, b: Frac): number {
  return a[0] * b[1] - b[0] * a[1];
}

/** LilyPond's note lengths, longest first: a breve to a 128th, with up to
 * two dots. */
const LY_LENGTHS: Array<[string, Frac]> = (() => {
  const all: Array<[string, Frac]> = [];
  for (const [name, base] of [["\\breve", frac(2, 1)], ...[1, 2, 4, 8, 16, 32, 64, 128].map(
    (d) => [String(d), frac(1, d)] as [string, Frac],
  )] as Array<[string, Frac]>) {
    all.push([name, base], [name + ".", fracMul(base, [3, 2])], [name + "..", fracMul(base, [7, 4])]);
  }
  return all.sort((a, b) => fracCmp(b[1], a[1]));
})();

/** The LilyPond lengths that make `f` whole notes: one, or several to tie
 * when no note (with up to two dots) lasts that long. */
function lyLengths(f: Frac): string[] {
  const out: string[] = [];
  let left = f;
  while (left[0] > 0 && out.length < 8) {
    const fit = LY_LENGTHS.find(([, v]) => fracCmp(v, left) <= 0);
    if (!fit) break;
    out.push(fit[0]);
    left = fracAdd(left, [-fit[1][0], fit[1][1]]);
  }
  return out.length > 0 ? out : ["128"];
}

const ABC_TONIC_FIFTHS: Record<string, number> = { C: 0, G: 1, D: 2, A: 3, E: 4, B: 5, F: -1 };
const ABC_MODES: Array<[string, number, string]> = [
  ["maj", 0, "major"], ["ion", 0, "ionian"], ["min", -3, "minor"], ["aeo", -3, "aeolian"],
  ["dor", -2, "dorian"], ["phr", -4, "phrygian"], ["lyd", 1, "lydian"], ["mix", -1, "mixolydian"],
  ["loc", -5, "locrian"],
];

function lyPitchName(letter: string, alter: number): string {
  return letter.toLowerCase() + (["eses", "es", "", "is", "isis"][alter + 2] ?? "");
}

/** Decorations, `!name!` (or `+name+`) and their one-character forms, as
 * what LilyPond writes after the note. */
const ABC_DECORATIONS: Record<string, string> = {
  ..."p pp ppp pppp f ff fff ffff mp mf sf sfz fp rfz".split(" ").reduce(
    (o, d) => ({ ...o, [d]: `\\${d}` }), {} as Record<string, string>),
  "crescendo(": "\\<", "<(": "\\<", "crescendo)": "\\!", "<)": "\\!",
  "diminuendo(": "\\>", ">(": "\\>", "diminuendo)": "\\!", ">)": "\\!",
  fermata: "\\fermata", trill: "\\trill", accent: "->", ">": "->", emphasis: "->", staccato: "-.",
  tenuto: "--", marcato: "-^", "^": "-^", mordent: "\\mordent", lowermordent: "\\mordent",
  uppermordent: "\\prall", pralltriller: "\\prall", turn: "\\turn", roll: "\\turn", upbow: "\\upbow",
  downbow: "\\downbow", segno: "\\segno", coda: "\\coda", open: "\\open", thumb: "\\thumb",
  "0": "-0", "1": "-1", "2": "-2", "3": "-3", "4": "-4", "5": "-5",
};
const ABC_SHORT_DECORATIONS: Record<string, string> = {
  ".": "staccato", "~": "roll", H: "fermata", L: "accent", M: "lowermordent", O: "coda",
  P: "uppermordent", S: "segno", T: "trill", u: "upbow", v: "downbow",
};

/** Where in the block a stretch of ABC is: its line, and its first and
 * past-the-end characters. */
type AbcAt = [number, number, number];

interface AbcNote {
  kind: "note";
  /** The pitches as LilyPond writes them, each with where it is written in
   * the ABC (for a chord's notes); empty for a rest. */
  pitches: Array<{ ly: string; at: AbcAt | null }>;
  chord: boolean;
  /** `r` a rest, `s` an invisible one, `R` whole bars of rest. */
  rest: "" | "r" | "s" | "R";
  bars: number;
  len: Frac;
  ratio: Frac;
  tie: boolean;
  slurOpen: number;
  slurClose: number;
  beamOpen: boolean;
  beamClose: boolean;
  post: string[];
  tupletOpen: string;
  tupletClose: boolean;
  /** The ABC it was written as (a chord's brackets with what comes before
   * and after them; its notes are in `pitches`). */
  at: AbcAt[];
}
type AbcItem = AbcNote | { kind: "text"; text: string } | { kind: "line" };

interface AbcVoice {
  id: string;
  clef: string;
  octave: number | null;
  items: AbcItem[];
  started: boolean;
  key: Record<string, number>;
  keyLy: string;
  meter: Frac | null;
  meterLy: string;
  unit: Frac | null;
  barAccidentals: Map<string, number>;
  /** Decorations, annotations and slurs written before the next note, and
   * where they start. */
  pending: { post: string[]; slurs: number; from: number | null };
  broken: Frac | null;
  tuplet: { p: number; q: number; left: number; total: number } | null;
  group: AbcNote[];
  last: AbcNote | null;
  /** The length of the music before the first bar line: an upbeat when it
   * is less than a bar. */
  upbeat: Frac | null;
  lastLine: number;
  /** Lyrics, a verse per `w:` line under a line of music: each syllable,
   * whether a hyphen joins it to the next, and where it is written. */
  verses: Array<Array<{ text: string; hyphen: boolean; at: AbcAt | null }>>;
  /** The `w:` lines read since the voice's last line of music. */
  lyricLines: number;
  /** The notes a syllable is sung to so far (a chord is one, a note tied
   * from the one before none), and how many came before the voice's last
   * line of music: the first that line's `w:` lines are sung to. */
  lyricNotes: number;
  lineNotes: number;
  /** Made for music written before any voice was named, not by a `V:`. */
  implicit: boolean;
}

/** LilyPond for a block of ABC, and which of its text each stretch of the
 * ABC became: `[abc, ly]` with `ly` in the LilyPond's lines and characters. */
export interface AbcTranslation {
  text: string;
  map: Array<{ abc: AbcAt; ly: TextRange }>;
}

function parseAbcKey(value: string): { key: Record<string, number>; ly: string } | null {
  const m = /^\s*(none|[A-G][#b]?)\s*([A-Za-z]*)/.exec(value);
  if (!m || m[1] === "") return null;
  if (m[1] === "none") return { key: {}, ly: "\\key c \\major" };
  const word = m[2].toLowerCase();
  const mode = word === "m" ? ABC_MODES[2] : ABC_MODES.find(([p]) => word.startsWith(p)) ?? ABC_MODES[0];
  const tonicAlter = m[1][1] === "#" ? 1 : m[1][1] === "b" ? -1 : 0;
  const fifths = ABC_TONIC_FIFTHS[m[1][0]] + 7 * tonicAlter + mode[1];
  const key: Record<string, number> = {};
  if (fifths > 0) for (const l of "FCGDAEB".slice(0, Math.min(7, fifths))) key[l] = 1;
  if (fifths < 0) for (const l of "BEADGCF".slice(0, Math.min(7, -fifths))) key[l] = -1;
  return { key, ly: `\\key ${lyPitchName(m[1][0], tonicAlter)} \\${mode[2]}` };
}

function parseAbcMeter(value: string): { meter: Frac | null; ly: string } {
  const v = value.trim();
  if (v === "C") return { meter: [4, 4], ly: "\\defaultTimeSignature \\time 4/4" };
  if (v === "C|") return { meter: [2, 2], ly: "\\defaultTimeSignature \\time 2/2" };
  const m = /^(\d+(?:\+\d+)*)\/(\d+)/.exec(v);
  if (!m) return { meter: null, ly: "" };
  const n = m[1].split("+").reduce((s, x) => s + Number(x), 0);
  const d = Number(m[2]);
  return { meter: [n, d], ly: `\\numericTimeSignature \\time ${n}/${d}` };
}

/** The clef and octave a K: or V: field sets, when it does. */
function parseAbcClef(value: string): { clef?: string; octave?: number } {
  const out: { clef?: string; octave?: number } = {};
  const clefs: Record<string, string> = { treble: "treble", bass: "bass", alto: "alto", tenor: "tenor", perc: "percussion" };
  for (const word of value.trim().split(/\s+/)) {
    const [name, val] = word.includes("=") ? word.split("=", 2) : ["clef", word];
    if (name === "clef" || name === "cl") {
      const m = /^(treble|bass|alto|tenor|perc)\d?([+-]8)?$/.exec(val);
      if (m) out.clef = clefs[m[1]] + (m[2] ? (m[2][0] === "-" ? "_8" : "^8") : "");
    } else if (name === "octave" && /^[+-]?\d$/.test(val)) {
      out.octave = Number(val);
    }
  }
  return out;
}

function lyString(text: string): string {
  return `"${text.replace(/[\\"]/g, (c) => "\\" + c)}"`;
}

function parseAbcTempo(value: string): string {
  const text = /"([^"]*)"/.exec(value)?.[1];
  const beat = /(\d+)\/(\d+)\s*=\s*(\d+)/.exec(value);
  const parts = [
    ...(text !== undefined ? [lyString(text)] : []),
    ...(beat ? [`${lyLengths(frac(Number(beat[1]), Number(beat[2])))[0]} = ${beat[3]}`] : []),
  ];
  return parts.length > 0 ? `\\tempo ${parts.join(" ")}` : "";
}

type AbcStaff = { voices: string[] };
type AbcScoreElement = AbcStaff | { group: "PianoStaff" | "StaffGroup"; staves: AbcStaff[] };

/** `%%score` (or `%%staves`): `{…}` a piano staff, `[…]` a group of
 * staves, `(…)` voices on one staff, a lone voice a staff of its own. */
function parseAbcScore(value: string): AbcScoreElement[] {
  const tokens = value.match(/[{}[\]()]|[^\s{}[\]()|]+/g) ?? [];
  const out: AbcScoreElement[] = [];
  let group: { group: "PianoStaff" | "StaffGroup"; staves: AbcStaff[] } | null = null;
  let staff: AbcStaff | null = null;
  const add = (s: AbcStaff) => (group ? group.staves.push(s) : out.push(s));
  for (const t of tokens) {
    if (t === "{" || t === "[") {
      group = { group: t === "{" ? "PianoStaff" : "StaffGroup", staves: [] };
      out.push(group);
    } else if (t === "}" || t === "]") group = null;
    else if (t === "(") staff = { voices: [] };
    else if (t === ")") {
      if (staff && staff.voices.length > 0) add(staff);
      staff = null;
    } else if (staff) staff.voices.push(t);
    else add({ voices: [t] });
  }
  return out;
}

const abcTranslations = new Map<string, AbcTranslation>();

/** `abcToLilypond`, remembered: it is asked again for each redraw. */
export function abcTranslation(source: string): AbcTranslation {
  let t = abcTranslations.get(source);
  if (t === undefined) {
    t = abcToLilypond(source);
    if (abcTranslations.size >= 32) abcTranslations.delete(abcTranslations.keys().next().value!);
    abcTranslations.set(source, t);
  }
  return t;
}

/** `marks`, in a block of ABC, as where what they are on is in its
 * LilyPond: each note, rest or chord written where a mark is. */
export function abcMarks(t: AbcTranslation, marks: TextRange[]): TextRange[] {
  const before = (l1: number, c1: number, l2: number, c2: number) => l1 < l2 || (l1 === l2 && c1 < c2);
  return t.map
    .filter(({ abc: [line, s, e] }) =>
      marks.some((m) => before(line, s, m.endLine, m.endChar) && before(m.startLine, m.startChar, line, e)))
    .map(({ ly }) => ly);
}

export function abcToLilypond(source: string): AbcTranslation {
  const voices = new Map<string, AbcVoice>();
  const global = {
    key: {} as Record<string, number>, keyLy: "\\key c \\major", meter: null as Frac | null, meterLy: "",
    unit: null as Frac | null, tempo: "", octave: 0, clef: "",
  };
  let score: AbcScoreElement[] | null = null;
  let current: AbcVoice | null = null;
  // The header ends at its `K:`; a `V:` there declares a voice, one after it
  // is where the music that follows goes.
  let inBody = false;

  const voice = (id: string): AbcVoice => {
    let v = voices.get(id);
    if (!v) {
      v = {
        id, clef: "", octave: null, items: [], started: false, key: {}, keyLy: "", meter: null, meterLy: "",
        unit: null, barAccidentals: new Map(), pending: { post: [], slurs: 0, from: null }, broken: null,
        tuplet: null, group: [], last: null, upbeat: null, lastLine: -1, verses: [],
        lyricLines: 0, lyricNotes: 0, lineNotes: 0, implicit: false,
      };
      voices.set(id, v);
    }
    return v;
  };
  const currentVoice = (): AbcVoice => {
    if (current) return current;
    const first = voices.keys().next().value;
    current = voice(first ?? "1");
    if (first === undefined) current.implicit = true;
    return current;
  };
  // ABC's unit length when no `L:` gives one: from the tune's meter, once.
  const defaultUnit = (meter: Frac | null): Frac => (meter && fracCmp(meter, [3, 4]) < 0 ? [1, 16] : [1, 8]);
  // A voice takes the tune's key, meter and unit length when its music
  // starts; a field after that changes the voice it is in.
  const start = (v: AbcVoice) => {
    if (v.started) return;
    v.started = true;
    v.key = { ...global.key };
    v.keyLy = global.keyLy;
    v.meter = global.meter;
    v.meterLy = global.meterLy;
    global.unit ??= defaultUnit(global.meter);
    v.unit ??= global.unit;
    v.clef ||= global.clef;
    v.octave ??= global.octave;
  };
  const unitOf = (v: AbcVoice): Frac => v.unit ?? global.unit ?? defaultUnit(v.meter);
  // A voice's music going on to a new line of the block.
  const enterLine = (v: AbcVoice, line: number) => {
    if (v.lastLine === line) return;
    if (v.lastLine >= 0) v.items.push({ kind: "line" });
    v.lastLine = line;
    v.lyricLines = 0;
    v.lineNotes = v.lyricNotes;
    // A decoration left from the line before has its place there: the
    // note it marks is where it shows.
    v.pending.from = null;
  };

  // Beams: a run of notes shorter than a quarter, written with no space
  // between them.
  const closeBeams = (v: AbcVoice) => {
    let run: AbcNote[] = [];
    const end = () => {
      if (run.length >= 2) {
        run[0].beamOpen = true;
        run[run.length - 1].beamClose = true;
      }
      run = [];
    };
    for (const n of v.group) {
      if (n.rest === "" && fracCmp(n.len, [1, 4]) < 0) run.push(n);
      else end();
    }
    end();
    v.group = [];
  };

  const field = (name: string, value: string) => {
    const inMusic = current !== null && current.started;
    if (name === "V") {
      const id = value.trim().split(/\s+/)[0] ?? "";
      if (id === "") return;
      const v = voice(id);
      if (inBody) {
        if (current) closeBeams(current);
        current = v;
      }
      const c = parseAbcClef(value.trim().slice(id.length));
      if (c.clef !== undefined) {
        if (v.started) v.items.push({ kind: "text", text: `\\clef "${c.clef}"` });
        v.clef = c.clef;
      }
      if (c.octave !== undefined) v.octave = c.octave;
    } else if (name === "K") {
      const k = parseAbcKey(value);
      const c = parseAbcClef(value.replace(/^\s*(none|[A-G][#b]?)\s*[A-Za-z]*(?![=\w])/, ""));
      const targets = inMusic ? [current!] : [];
      if (k) {
        global.key = k.key;
        global.keyLy = k.ly;
        for (const v of targets) {
          v.key = k.key;
          v.items.push({ kind: "text", text: k.ly });
        }
      }
      if (c.clef !== undefined) {
        if (!inMusic) global.clef = c.clef;
        for (const v of targets) v.items.push({ kind: "text", text: `\\clef "${c.clef}"` });
      }
      if (c.octave !== undefined) {
        if (inMusic) current!.octave = c.octave;
        else global.octave = c.octave;
      }
      inBody = true;
    } else if (name === "M") {
      const m = parseAbcMeter(value);
      global.meter = m.meter;
      global.meterLy = m.ly;
      if (inMusic && m.ly) {
        current!.meter = m.meter;
        current!.items.push({ kind: "text", text: m.ly });
      }
    } else if (name === "L") {
      const m = /^\s*(\d+)\/(\d+)/.exec(value);
      if (!m) return;
      const unit = frac(Number(m[1]), Number(m[2]));
      if (inMusic) current!.unit = unit;
      else global.unit = unit;
    } else if (name === "Q") {
      const t = parseAbcTempo(value);
      if (inMusic && t) current!.items.push({ kind: "text", text: t });
      else global.tempo = t;
    }
  };

  // A pitch at `i`: accidental, letter and octave marks.
  const pitchAt = (c: string[], i: number, v: AbcVoice): { ly: string; end: number } | null => {
    let j = i;
    let acc: number | null = null;
    if (c[j] === "^") acc = c[j + 1] === "^" ? 2 : 1;
    else if (c[j] === "_") acc = c[j + 1] === "_" ? -2 : -1;
    else if (c[j] === "=") acc = 0;
    if (acc !== null) j += Math.abs(acc) === 2 ? 2 : 1;
    const letter = c[j];
    if (letter === undefined || !/[A-Ga-g]/.test(letter)) return null;
    j++;
    let octave = letter === letter.toLowerCase() ? 1 : 0;
    while (c[j] === "'" || c[j] === ",") octave += c[j++] === "'" ? 1 : -1;
    const name = letter.toUpperCase();
    const barKey = `${name}${octave}`;
    if (acc !== null) v.barAccidentals.set(barKey, acc);
    const alter = acc ?? v.barAccidentals.get(barKey) ?? v.key[name] ?? 0;
    const marks = 1 + octave + (v.octave ?? 0);
    return { ly: lyPitchName(name, alter) + (marks > 0 ? "'".repeat(marks) : ",".repeat(-marks)), end: j };
  };
  // A length at `i`: `3`, `/`, `//`, `3/2`, `/4`.
  const lengthAt = (c: string[], i: number): { len: Frac; end: number } => {
    let j = i;
    let num = "";
    while (/\d/.test(c[j] ?? "")) num += c[j++];
    let den = 1;
    if (c[j] === "/") {
      let slashes = 0;
      while (c[j] === "/") {
        slashes++;
        j++;
      }
      let d = "";
      while (/\d/.test(c[j] ?? "")) d += c[j++];
      den = d !== "" ? Number(d) : 2 ** slashes;
    }
    return { len: frac(num === "" ? 1 : Number(num), den), end: j };
  };

  const addNote = (v: AbcVoice, n: AbcNote, line: number, from: number, to: number) => {
    if (v.broken) {
      n.len = fracMul(n.len, v.broken);
      v.broken = null;
    }
    if (v.tuplet) {
      if (v.tuplet.left === v.tuplet.total) n.tupletOpen = `${v.tuplet.p}/${v.tuplet.q}`;
      n.ratio = frac(v.tuplet.q, v.tuplet.p);
      if (--v.tuplet.left === 0) {
        n.tupletClose = true;
        v.tuplet = null;
      }
    }
    // A note takes a syllable unless it is a rest or tied from the one
    // before.
    if (n.rest === "" && !v.last?.tie) v.lyricNotes++;
    n.post.push(...v.pending.post);
    n.slurOpen = v.pending.slurs;
    n.at.unshift([line, v.pending.from ?? from, to]);
    v.pending = { post: [], slurs: 0, from: null };
    v.items.push(n);
    v.last = n;
    if (n.rest === "") v.group.push(n);
    else closeBeams(v);
  };
  const newNote = (): AbcNote => ({
    kind: "note", pitches: [], chord: false, rest: "", bars: 1, len: [1, 4], ratio: [1, 1], tie: false,
    slurOpen: 0, slurClose: 0, beamOpen: false, beamClose: false, post: [], tupletOpen: "",
    tupletClose: false, at: [],
  });
  // Ties and slur ends written right after a note are part of it.
  const noteEnd = (c: string[], j: number, n: AbcNote): number => {
    while (c[j] === "-" || c[j] === ")") {
      if (c[j] === "-") n.tie = true;
      else n.slurClose++;
      j++;
    }
    return j;
  };
  const bar = (v: AbcVoice, kind: string) => {
    closeBeams(v);
    v.barAccidentals.clear();
    if (v.upbeat === null) {
      v.upbeat = v.items.reduce<Frac>(
        (s, it) => (it.kind === "note" && it.rest !== "R" ? fracAdd(s, fracMul(it.len, it.ratio)) : s), [0, 1]);
    }
    const lyBar: Record<string, string> = {
      // A bar line where ABC writes one, not a bar check: an excerpt can
      // end part way through a bar.
      "|": "\\bar \"|\"", "||": "\\bar \"||\"", "|]": "\\bar \"|.\"", "[|": "\\bar \".|\"", "|:": "\\bar \".|:\"",
      ":|": "\\bar \":|.\"", ":|:": "\\bar \":..:\"", "::": "\\bar \":..:\"",
    };
    v.items.push({ kind: "text", text: lyBar[kind] ?? "|" });
  };

  const music = (c: string[], line: number) => {
    inBody = true;
    let v = currentVoice();
    start(v);
    enterLine(v, line);
    let i = 0;
    while (i < c.length) {
      const ch = c[i];
      if (ch === "%") break;
      if (ch === " " || ch === "\t") {
        closeBeams(v);
        i++;
        continue;
      }
      if (ch === "\"") {
        const close = c.indexOf("\"", i + 1);
        if (close < 0) break;
        const text = c.slice(i + 1, close).join("");
        const where = text[0] === "_" ? "_" : "^";
        v.pending.post.push(where + lyString(/^[_^<>@]/.test(text) ? text.slice(1) : text));
        v.pending.from ??= i;
        i = close + 1;
        continue;
      }
      if (ch === "!" || ch === "+") {
        const close = c.indexOf(ch, i + 1);
        if (close < 0) {
          i++;
          continue;
        }
        const name = c.slice(i + 1, close).join("");
        if (Object.prototype.hasOwnProperty.call(ABC_DECORATIONS, name)) v.pending.post.push(ABC_DECORATIONS[name]);
        v.pending.from ??= i;
        i = close + 1;
        continue;
      }
      if (ch === "[" && /[A-Za-z]/.test(c[i + 1] ?? "") && c[i + 2] === ":") {
        let close = c.indexOf("]", i);
        if (close < 0) close = c.length;
        field(c[i + 1], c.slice(i + 3, close).join(""));
        v = currentVoice();
        start(v);
        enterLine(v, line);
        i = close + 1;
        continue;
      }
      const barMatch = /^(\|\]|\|\||\[\||\|:|:\|:|:\||::|\|)/.exec(c.slice(i, i + 3).join(""));
      if (barMatch) {
        bar(v, barMatch[1]);
        i += barMatch[1].length;
        while (/[\d,-]/.test(c[i] ?? "")) i++;
        continue;
      }
      if (ch === "[" && /\d/.test(c[i + 1] ?? "")) {
        i++;
        while (/[\d,-]/.test(c[i] ?? "")) i++;
        continue;
      }
      if (ch === "(" && /[2-9]/.test(c[i + 1] ?? "")) {
        const m = /^\((\d)(?::(\d*))?(?::(\d*))?/.exec(c.slice(i, i + 8).join(""))!;
        const p = Number(m[1]);
        const compound = v.meter !== null && v.meter[0] % 3 === 0 && v.meter[0] > 3;
        const q = m[2] ? Number(m[2]) : ({ 2: 3, 3: 2, 4: 3, 6: 2, 8: 3 } as Record<number, number>)[p] ?? (compound ? 3 : 2);
        const r = m[3] ? Number(m[3]) : p;
        v.tuplet = { p, q, left: r, total: r };
        i += m[0].length;
        continue;
      }
      if (ch === "(") {
        v.pending.slurs++;
        v.pending.from ??= i;
        i++;
        continue;
      }
      if (ch === ")" || ch === "-") {
        if (v.last) {
          if (ch === ")") v.last.slurClose++;
          else v.last.tie = true;
        }
        i++;
        continue;
      }
      if (ch === ">" || ch === "<") {
        let n = 0;
        while (c[i + n] === ch) n++;
        const long = frac(2 ** (n + 1) - 1, 2 ** n);
        const short = frac(1, 2 ** n);
        if (v.last) v.last.len = fracMul(v.last.len, ch === ">" ? long : short);
        v.broken = ch === ">" ? short : long;
        i += n;
        continue;
      }
      if (ch === "{") {
        const close = c.indexOf("}", i);
        i = close < 0 ? c.length : close + 1;
        continue;
      }
      if (Object.prototype.hasOwnProperty.call(ABC_SHORT_DECORATIONS, ch)) {
        v.pending.post.push(ABC_DECORATIONS[ABC_SHORT_DECORATIONS[ch]]);
        v.pending.from ??= i;
        i++;
        continue;
      }
      if (ch === "[") {
        const n = newNote();
        n.chord = true;
        let j = i + 1;
        let inner: Frac | null = null;
        while (j < c.length && c[j] !== "]") {
          const p = pitchAt(c, j, v);
          if (!p) {
            j++;
            continue;
          }
          const l = lengthAt(c, p.end);
          inner ??= l.len;
          let k = l.end;
          while (c[k] === "-") {
            n.tie = true;
            k++;
          }
          n.pitches.push({ ly: p.ly, at: [line, j, l.end] });
          j = k;
        }
        const l = lengthAt(c, j + 1);
        n.len = fracMul(fracMul(unitOf(v), inner ?? [1, 1]), l.len);
        const end = noteEnd(c, l.end, n);
        if (n.pitches.length > 0) {
          n.at.push([line, j, end]);
          addNote(v, n, line, i, i + 1);
        }
        i = end;
        continue;
      }
      const p = pitchAt(c, i, v);
      if (p) {
        const n = newNote();
        const l = lengthAt(c, p.end);
        n.pitches.push({ ly: p.ly, at: null });
        n.len = fracMul(unitOf(v), l.len);
        const end = noteEnd(c, l.end, n);
        addNote(v, n, line, i, end);
        i = end;
        continue;
      }
      if (/[zxZX]/.test(ch)) {
        const n = newNote();
        const l = lengthAt(c, i + 1);
        if (ch === "Z" || ch === "X") {
          n.rest = "R";
          n.bars = l.len[0];
        } else {
          n.rest = ch === "z" ? "r" : "s";
          n.len = fracMul(unitOf(v), l.len);
        }
        const end = noteEnd(c, l.end, n);
        addNote(v, n, line, i, end);
        i = end;
        continue;
      }
      i++;
    }
  };

  // A `w:` line: the syllables sung to the notes of the music line above
  // it, in order, rests left out. A space or `-` ends a syllable (`-`
  // joining it to the next), `_` holds the last one over a note, `*`
  // leaves a note without one; `~` is a space within a syllable.
  const lyrics = (c: string[], line: number, from: number) => {
    const v = currentVoice();
    const verse = (v.verses[v.lyricLines++] ??= []);
    // Sung to the line above: notes before it with no words get none.
    while (verse.length < v.lineNotes) verse.push({ text: "\"\"", hyphen: false, at: null });
    let i = from;
    while (i < c.length) {
      const ch = c[i];
      if (ch === "%") break;
      if (ch === "_" || ch === "*") {
        verse.push({ text: ch === "_" ? "_" : "\"\"", hyphen: false, at: null });
        i++;
        continue;
      }
      if (/\s/.test(ch) || ch === "-" || ch === "|") {
        i++;
        continue;
      }
      let j = i;
      let text = "";
      while (j < c.length && !/[\s\-_*|%]/.test(c[j])) {
        if (c[j] === "\\" && c[j + 1] === "-") {
          text += "-";
          j += 2;
          continue;
        }
        text += c[j] === "~" ? " " : c[j];
        j++;
      }
      verse.push({ text, hyphen: c[j] === "-", at: [line, i, j] });
      i = j;
    }
  };

  const lines = source.split("\n");
  lines.forEach((raw, line) => {
    const text = raw.replace(/\r$/, "");
    const directive = /^%%(score|staves)\s+(.*)$/.exec(text);
    if (directive) score = parseAbcScore(directive[2]);
    if (/^\s*(%|$)/.test(text)) return;
    const f = /^([A-Za-z]):(.*)$/.exec(text);
    if (f?.[1] === "w") {
      lyrics([...text], line, 2);
      return;
    }
    if (f) {
      field(f[1], f[2].replace(/%.*$/, ""));
      return;
    }
    music([...text], line);
  });
  for (const v of voices.values()) closeBeams(v);

  // The LilyPond: each staff of the score, each voice in it.
  const out: string[] = [""];
  const pos = (): [number, number] => [out.length - 1, [...out[out.length - 1]].length];
  const write = (s: string) => {
    const parts = s.split("\n");
    out[out.length - 1] += parts[0];
    out.push(...parts.slice(1));
  };
  const map: AbcTranslation["map"] = [];
  const range = (a: [number, number], b: [number, number]): TextRange =>
    ({ startLine: a[0], startChar: a[1], endLine: b[0], endChar: b[1] });

  const writeNote = (v: AbcVoice, n: AbcNote) => {
    if (n.tupletOpen) write(`\\tuplet ${n.tupletOpen} { `);
    const from = pos();
    const pitchAt: TextRange[][] = n.pitches.map(() => []);
    const meter = v.meter ?? [4, 4];
    const lengths = n.rest === "R" ? [`1*${meter[0] * n.bars}/${meter[1]}`] : lyLengths(n.len);
    lengths.forEach((len, k) => {
      const first = k === 0;
      const last = k === lengths.length - 1;
      if (!first) write(" ");
      if (n.rest !== "") write(n.rest);
      else if (n.chord) {
        write("<");
        n.pitches.forEach((p, j) => {
          if (j > 0) write(" ");
          const a = pos();
          write(p.ly);
          pitchAt[j].push(range(a, pos()));
        });
        write(">");
      } else write(n.pitches[0].ly);
      write(len);
      if (n.rest === "" && (!last || n.tie)) write("~");
      if (last) write(")".repeat(n.slurClose) + (n.beamClose ? "]" : ""));
      if (first) write("(".repeat(n.slurOpen) + (n.beamOpen ? "[" : "") + n.post.join(""));
    });
    const whole = range(from, pos());
    for (const at of n.at) map.push({ abc: at, ly: whole });
    n.pitches.forEach((p, j) => {
      if (p.at) for (const ly of pitchAt[j]) map.push({ abc: p.at, ly });
    });
    if (n.tupletClose) write(" }");
    write(" ");
  };

  let tempo = global.tempo;
  const names = new Map<AbcVoice, string>();
  const writeVoice = (v: AbcVoice, nth: number, of: number) => {
    start(v);
    names.set(v, `fresh-voice-${names.size}`);
    write(`\\new Voice = "${names.get(v)}" { `);
    if (of > 1) write(`\\voice${["One", "Two", "Three", "Four"][nth] ?? "Four"} `);
    write("\\autoBeamOff ");
    // A syllable to a note: slurs, which ABC writes over notes that each
    // have their own, don't hold one over the next note; a tie (also one
    // LilyPond makes of a length that needs two notes) does.
    if (v.verses.length > 0) write("\\set melismaBusyProperties = #'(melismaBusy tieMelismaBusy) ");
    if (v.clef) write(`\\clef "${v.clef}" `);
    write(v.keyLy + " ");
    if (v.meterLy) write(v.meterLy + " ");
    if (v.meter && v.upbeat && v.upbeat[0] > 0 && fracCmp(v.upbeat, v.meter) < 0) {
      write(`\\partial 1*${v.upbeat[0]}/${v.upbeat[1]} `);
    }
    if (tempo) {
      write(tempo + " ");
      tempo = "";
    }
    write("\n    ");
    for (const it of v.items) {
      if (it.kind === "note") writeNote(v, it);
      else if (it.kind === "text") write(it.text + " ");
      else write("\n    ");
    }
    write("}\n");
  };
  const writeStaff = (s: AbcStaff) => {
    const vs = s.voices.map((id) => voice(id));
    write("\\new Staff << ");
    vs.forEach((v, k) => writeVoice(v, k, vs.length));
    write(">>\n");
    // Each verse under its staff.
    for (const v of vs) {
      for (const verse of v.verses) {
        write(`\\new Lyrics \\with { \\override LyricHyphen.minimum-distance = #1.2 ` +
          `\\override LyricSpace.minimum-distance = #1.6 } ` +
          `\\lyricsto "${names.get(v)}" { `);
        for (const syl of verse) {
          const a = pos();
          write(syl.at ? lyString(syl.text) : syl.text);
          if (syl.at) map.push({ abc: syl.at, ly: range(a, pos()) });
          write(syl.hyphen ? " -- " : " ");
        }
        write("}\n");
      }
    }
  };
  // A staff for each voice, but not for one made for music before the first
  // `[V:…]` when there was none.
  const elements: AbcScoreElement[] = score ?? [...voices.values()]
    .filter((v) => !v.implicit || v.items.some((it) => it.kind === "note"))
    .map((v) => ({ voices: [v.id] }));
  if (elements.length === 0) elements.push({ voices: [currentVoice().id] });
  write("<<\n");
  for (const e of elements) {
    if ("group" in e) {
      write(`\\new ${e.group} <<\n`);
      e.staves.forEach(writeStaff);
      write(">>\n");
    } else writeStaff(e);
  }
  write(">>\n");
  return { text: out.join("\n"), map };
}
