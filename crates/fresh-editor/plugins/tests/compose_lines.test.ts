/** Reading a document's lines for compose (`markdown_compose/lines.ts`). */
import { fenceLanguages } from "../markdown_compose/lines.ts";

let failures = 0;
function eq(actual: unknown, expected: unknown, name: string): void {
  const a = JSON.stringify(actual);
  const e = JSON.stringify(expected);
  if (a !== e) {
    console.log(`FAIL ${name}\n  got      ${a}\n  expected ${e}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

const MARKDOWN_FENCE = /^\s*(?:`{3,}|~{3,})/;
eq(fenceLanguages("# T\n\n```mermaid\na\n```\n\n~~~lean\nb\n~~~\n", MARKDOWN_FENCE), ["mermaid", "lean"], "each block's language");
eq(fenceLanguages("```mermaid\na\n```\n```mermaid\nb\n```\n", MARKDOWN_FENCE), ["mermaid"], "each language once");
eq(fenceLanguages("~~~md\n```mermaid\n~~~\n", MARKDOWN_FENCE), ["md"], "a fence inside another block is its text");
eq(fenceLanguages("```\nplain\n```\nprose\n", MARKDOWN_FENCE), [], "a block with no language");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
