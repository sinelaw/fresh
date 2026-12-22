// Word counting: node --experimental-strip-types tests/word_count.test.ts
import { countWords } from "../word_count/count.ts";

let failed = 0;
function eq(got: unknown, want: unknown, name: string): void {
  if (JSON.stringify(got) === JSON.stringify(want)) console.log(`ok   ${name}`);
  else { failed++; console.log(`FAIL ${name}\n  got      ${JSON.stringify(got)}\n  expected ${JSON.stringify(want)}`); }
}

eq(countWords("The streets were empty by six."), 6, "plain words");
eq(countWords("don't stop — it's well-known, 2.1 and snake_case."), 7, "joined words are one");
eq(countWords(""), 0, "nothing");
eq(countWords("# Title\n\n**Bold** and *italic*, `code`.\n\n> - quoted item\n\n| a | b |\n|---|---|\n", "markdown"), 9,
  "markup is no word");
eq(countWords("---\ntitle: A Long Title Here\nauthor: Me\n---\n\nTwo words.\n", "markdown"), 2, "front matter is left out");
eq(countWords("See [the docs](https://example.com/a/b/c) and <span class=\"x\">this</span>.\n\n[ref]: https://example.com/x\n", "markdown"), 5,
  "a link's address and an HTML tag are left out");
eq(countWords("---\ntitle: x\n---\n", "text"), 2, "a text file has no front matter: its words count");
eq(countWords("שלום רב לצוות של Northwind Readers"), 6, "Hebrew and English words");
eq(countWords("我爱北京"), 4, "Chinese: each character a word");
eq(countWords("東京でFreshを使う"), 7, "Japanese with a Latin name in it");
eq(countWords("Ünïcödé façade naïve"), 3, "accented letters");
eq(countWords("ההסכם עם צה״ל ועם צה\"ל"), 6, "a geresh joins a Hebrew word, typed either way");
eq(countWords("Run it:\n\n```sh\necho hi\n```\n", "markdown"), 4, "a code fence's language is no word; its code is read");

if (failed > 0) { console.log(`${failed} failed`); throw new Error(`${failed} failed`); }
