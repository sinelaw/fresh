// A number widget's value rules (js/number_field.js) against the editor's
// (fresh-editor-core `format_number_value`, `draft_text`, and the parse
// a commit makes): the values its plugin hears.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { roundAway, clampNumber, formatNumber, draftText, parseDraft } from "../js/number_field.js";

test("a value is shown as the editor shows it", () => {
  assert.equal(formatNumber(3, false, false), "3");
  assert.equal(formatNumber(3.5, false, false), "3.5");
  assert.equal(formatNumber(3.7, true, false), "4");
  assert.equal(formatNumber(0.25, false, true), "25%");
  assert.equal(formatNumber(1 / 3, false, false), "0.3333");
  assert.equal(formatNumber(-2.5, true, false), "-3");
});

test("an edit opens in display units, a percent without its %", () => {
  assert.equal(draftText(0.25, false, true), "25");
  assert.equal(draftText(2.5, false, false), "2.5");
});

test("a draft is read as Rust reads an f64, scaled and rounded; else none", () => {
  assert.equal(parseDraft(" 12 ", false, false), 12);
  assert.equal(parseDraft("5.", false, false), 5);
  assert.equal(parseDraft(".5", false, false), 0.5);
  assert.equal(parseDraft("40", false, true), 0.4);
  assert.equal(parseDraft("4.5", true, false), 5);
  assert.equal(parseDraft("-4.5", true, false), -5);
  for (const t of ["", "-", ".", "1.2.3", "--1", "0x10"]) assert.equal(parseDraft(t, false, false), null, t);
});

test("bounds clamp, either absent", () => {
  assert.equal(clampNumber(50, 0, 10), 10);
  assert.equal(clampNumber(-1, 0, null), 0);
  assert.equal(clampNumber(99, null, null), 99);
  assert.equal(roundAway(2.5), 3);
});

// What rustc's `format_number_value` printed for each, as plain, integer
// and percent: exact ties to even, a negative zero, the i64 range held,
// infinities and NaN.
test("a value is shown as the editor's Rust prints it, edge cases included", () => {
  const cases = [
    [1.03125, "1.0312", "1", "103%"],
    [-1.03125, "-1.0312", "-1", "-103%"],
    [1.03135, "1.0313", "1", "103%"],
    [2.00005, "2", "2", "200%"],
    [0.00005, "0.0001", "0", "0%"],
    [-0, "-0", "0", "0%"],
    [0, "0", "0", "0%"],
    [-0.00001, "-0", "0", "0%"],
    [1e20, "100000000000000000000", "9223372036854775807", "9223372036854775807%"],
    [-1e20, "-100000000000000000000", "-9223372036854775808", "-9223372036854775808%"],
    [1e21, "1000000000000000000000", "9223372036854775807", "9223372036854775807%"],
    [1.5e22, "15000000000000000000000", "9223372036854775807", "9223372036854775807%"],
    [3, "3", "3", "300%"],
    [3.5, "3.5", "4", "350%"],
    [0.25, "0.25", "0", "25%"],
    [1 / 3, "0.3333", "0", "33%"],
    [-2.5, "-2.5", "-3", "-250%"],
    [0.1 + 0.2, "0.3", "0", "30%"],
    [123456.78905, "123456.7891", "123457", "12345679%"],
    [Infinity, "inf", "9223372036854775807", "9223372036854775807%"],
    [-Infinity, "-inf", "-9223372036854775808", "-9223372036854775808%"],
    [NaN, "NaN", "0", "0%"],
    [1234567890123456789, "1234567890123456768", "1234567890123456768", "9223372036854775807%"],
    [0.00015, "0.0001", "0", "0%"],
    [2.00015, "2.0002", "2", "200%"],
  ];
  for (const [v, plain, int, pct] of cases) {
    assert.equal(formatNumber(v, false, false), plain, `${v} plain`);
    assert.equal(formatNumber(v, true, false), int, `${v} integer`);
    assert.equal(formatNumber(v, false, true), pct, `${v} percent`);
  }
});
