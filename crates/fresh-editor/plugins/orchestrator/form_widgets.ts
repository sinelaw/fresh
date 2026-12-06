/// <reference path="../lib/fresh.d.ts" />

// The pieces every dialog is built from: labelled fields, notes, toggles,
// buttons, section headers and the footer rule, laid out on one grid.

import { type WidgetSpec, button, divider, label, row, spacer, text, toggle } from "../lib/widgets.ts";
import { type Field } from "./types.ts";
import { hostCursor, utf8Len } from "./util.ts";

const editor = getEditor();

export function applyTextChange(slot: Field, payload: unknown): void {
  const p = (payload ?? {}) as Record<string, unknown>;
  if (typeof p.value === "string") slot.value = p.value;
  if (typeof p.cursorByte === "number") slot.cursor = hostCursor(p.cursorByte);
}

export function fieldOf(value: string): Field {
  return { value, cursor: utf8Len(value) };
}

// === The form grid ==========================================================
//
// One rule does most of the work: every control shares `FORM_LABEL_W` and the
// panel is mounted `labelAlign: "right"`, so every `[` opens on one column and
// a control without a label of its own indents into it. No boxes — the
// alignment does the grouping.

// The label column, in cells. Wide enough for the longest English label
// ("New branch name"); a longer translation is trimmed to the column with `…`.
export const FORM_LABEL_W = 16;

// The form's size, as a percentage of the screen: wide enough that an
// accepted Project Path completion fits with its cursor. Both are the
// panel's mount options and nothing else may restate them — the fit test
// below reads `FORM_HEIGHT_PCT` rather than approximating it.
export const FORM_WIDTH_PCT = 75;

export const FORM_HEIGHT_PCT = 90;

// Drop the trailing colon some labels carry — the control adds its own.
export function formLabel(key: string): string {
  return editor.t(key).replace(/[:：]\s*$/, "");
}

// Several labels spell a hint in a trailing parenthetical — `Host  ([user@]
// host[:port])`, `Target  (.fresh/k8s.json — optional)` — in every locale.
// The grid has no room for it beside the label, so split it: the word goes
// in the label column and the hint under the field (design §3.7).
export function splitLabel(key: string): { label: string; hint: string } {
  const s = editor.t(key);
  const m = /^(.*?)\s*[(（](.*)[)）]\s*$/.exec(s);
  return m ? { label: m[1].trim(), hint: m[2].trim() } : { label: s.trim(), hint: "" };
}

// A hint's text as a note: the `↳` / `ⓘ` some strings already lead with is
// the note's own glyph, so it is not doubled.
export function noteText(s: string): string {
  return s.replace(/^\s*[↳ⓘ]\s*/, "").replace(/\s+·\s+/g, " · ");
}

// A placeholder that carries an instruction in a trailing parenthetical —
// `pod name (kubectl get pods)`, `HEAD  (no origin configured)` — splits the
// same way a label does: the example stays in the value slot, the
// instruction goes under the field. A value slot shows a value (design §3.7).
export function splitPlaceholder(s: string): { placeholder: string; note: string } {
  const m = /^(.*?)\s*[(（](.*)[)）]\s*$/.exec(s);
  return m ? { placeholder: m[1].trim(), note: m[2].trim() } : { placeholder: s.trim(), note: "" };
}

export const NOTE_STYLE = { fg: "ui.menu_disabled_fg", italic: true } as const;

// A button and its accelerator (a key), as one unit: a nested row is never
// split by a wrapping row, so a narrow footer never strands an `Esc` on a
// line of its own.
export function withAccel(b: WidgetSpec, k: string): WidgetSpec {
  return row(b, label(k, { role: "key" }));
}

// One row under a field, in the field column: `↳ hint`.
export function fieldNote(text: string, style: Partial<OverlayOptions> = NOTE_STYLE): WidgetSpec {
  return label(`↳ ${noteText(text)}`, { labelWidth: FORM_LABEL_W, style });
}

// One row of the grid: `<label>: [ value ]`, plus an optional note under it.
export function field(
  lbl: string,
  slot: Field,
  o: { key?: string; placeholder?: string; note?: string | undefined; combo?: boolean },
): WidgetSpec[] {
  const out: WidgetSpec[] = [
    text({
      value: slot.value,
      cursorByte: slot.cursor,
      label: lbl,
      placeholder: o.placeholder,
      fullWidth: true,
      labelWidth: FORM_LABEL_W,
      combo: o.combo,
      key: o.key,
    }),
  ];
  if (o.note) out.push(fieldNote(o.note));
  return out;
}

// A value shown on the form's grid, not edited: `Label: value`, the label in
// the label column and the value where a field's starts.
export function readout(
  caption: string,
  value: string | StyledSegment[],
  o: { style?: Partial<OverlayOptions>; wrap?: boolean } = {},
): WidgetSpec {
  return label(value, { labelWidth: FORM_LABEL_W, caption, ...o });
}

// A form toggle: chip-first, indented into the field column.
export function formToggle(checked: boolean, lbl: string, key: string): WidgetSpec {
  return toggle(checked, lbl, { key, labelWidth: FORM_LABEL_W });
}

export const WARN_STYLE = { fg: "diagnostic.warning_fg" } as const;

// Room for the blank rows between sections. A short terminal drops them first,
// then the prompt's third row; the sections themselves always show.
export function formRoomy(): boolean {
  const h = editor.getScreenSize().height;
  return h <= 0 || h >= 34;
}

// A blank row, only when there is room for one.
export function gap(): WidgetSpec[] {
  return formRoomy() ? [spacer(0)] : [];
}

const RULE_STYLE = { fg: "ui.menu_disabled_fg" } as const;

// The rule above a dialog's buttons: the host draws it across the panel.
export function footerRule(): WidgetSpec {
  return divider({ style: RULE_STYLE });
}

// A section's heading: its name, and a rule to the right edge
// (`PROMPT ─────…`), drawn by the host.
export function sectionRule(title: string): WidgetSpec {
  return divider({ title, style: RULE_STYLE });
}

export function sectionHeader(key: string): WidgetSpec {
  return sectionRule(editor.t(key));
}

// A row in the field column: controls indented to where values start. The
// empty label is the label column, left blank.
export function fieldColumnRow(...kids: WidgetSpec[]): WidgetSpec {
  return row(label("", { labelWidth: FORM_LABEL_W }), ...kids);
}

// A secondary action inside the form or the Repositories dialog: the
// standard framed button, so it looks, focuses and clicks like every other.
export function actionButton(text: string, key: string): WidgetSpec {
  return button(text, { key });
}

// Whether a list widget event names `key`: keyboard events carry the
// list's own key, a row click carries the row's key with the list's in
// `payload.list_key`.
export function isListEvent(
  e: { event_type: string; widget_key?: string; payload?: unknown },
  key: string,
): boolean {
  if (e.event_type !== "select" && e.event_type !== "activate") return false;
  if (e.widget_key === key) return true;
  const payload = (e.payload ?? {}) as Record<string, unknown>;
  return payload.list_key === key;
}
