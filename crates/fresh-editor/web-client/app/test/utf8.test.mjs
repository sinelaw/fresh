// Text measured as the server measures it, a document's stray bytes (part
// of no character) among it: each held as one unit and counted as the one
// byte it is, and carried to and from the server as itself.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { byteLen, charBytes, byteToIdx, codePoints, loneByte, loneByteAt, fromWire, toWire, forModule, holdsBytes } from "../js/utf8.js";
import { insOp, delOp, wireOp, loggedOp } from "../js/ot.js";

const FF = loneByte(0xff), E2 = loneByte(0xe2), B82 = loneByte(0x82);

test("a stray byte counts as one byte; every other count is as it was", () => {
  assert.equal(byteLen(`a${FF}b`), 3);
  assert.equal(byteLen(`${E2}${B82}`), 2);
  assert.equal(charBytes(`a${FF}`, 1), 1);
  assert.equal(byteToIdx(`é${FF}x`, 3), 2);
  assert.equal(codePoints(`${FF}${FF}x`, 3), 3);
  // A pair whose second half is in the range held bytes use is a pair.
  assert.equal(byteLen("\u{1F480}"), 4);
  assert.equal(loneByteAt("\u{1F480}", 1), -1);
  // Any other lone surrogate is U+FFFD's three bytes, as before.
  assert.equal(byteLen("\ud800"), 3);
  assert.equal(byteLen("\udc10"), 3);
  assert.equal(byteLen("é你\u{1F600}"), 2 + 3 + 4);
});

test("the server's parts come in and go out as the same bytes", () => {
  const parts = ["café ", 255, " and ", 226, 130, " cut\n", 128, "tail"];
  const held = fromWire(parts);
  assert.equal(held, `café ${FF} and ${E2}${B82} cut\n${loneByte(0x80)}tail`);
  assert.equal(byteLen(held), 6 + 1 + 5 + 2 + 5 + 1 + 4);
  assert.deepEqual(toWire(held), parts);
  assert.deepEqual(toWire(""), []);
  assert.deepEqual(toWire("plain"), ["plain"]);
  assert.deepEqual(toWire(FF), [255]);
  // A lone surrogate that holds no byte goes as U+FFFD, as it was counted.
  assert.deepEqual(toWire(`a\ud800b${FF}`), ["a�b", 255]);
});

test("an edit's text carries a stray byte back to the server as itself", () => {
  // Undoing the deletion of a stray byte puts the byte back.
  assert.deepEqual(wireOp(insOp(7, `x${FF}`)), { t: "ins", pos: 7, text: ["x", 255] });
  assert.deepEqual(wireOp(delOp(7, 1)), { t: "del", pos: 7, len: 1 });
  assert.deepEqual(loggedOp({ t: "ins", pos: 3, text: [226, 130, "!"], nl: 0 }), { t: "ins", pos: 3, text: `${E2}${B82}!`, nl: 0 });
});

test("the module reads a stray byte as one byte", () => {
  const s = `ab${FF}cd`;
  assert.equal(forModule(s), "ab\x1acd");
  assert.equal(new TextEncoder().encode(forModule(s)).length, byteLen(s));
  assert.equal(holdsBytes(s), true);
  assert.equal(holdsBytes("\u{1F480}é"), false);
});
