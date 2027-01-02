/** A formula as text, when no program draws it (`markdown_compose/math_text.ts`). */
import { formulaHtml, formulaPieces, formulaUnicode } from "../markdown_compose/math_text.ts";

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
const esc = (s: string) => s.replace(/&/g, "&amp;").replace(/</g, "&lt;").replace(/>/g, "&gt;");

eq(formulaUnicode("E = mc^2"), "E = mc²", "a script in Unicode's script characters");
eq(formulaUnicode("x^{n+1}"), "xⁿ⁺¹", "a script in braces");
eq(formulaUnicode("V^4_3"), "V⁴₃", "a superscript and a subscript");
eq(formulaUnicode("a+b=c"), "a + b = c", "operators spaced between operands");
eq(formulaUnicode("-x"), "−x", "a sign is not spaced, and is a minus");
eq(formulaUnicode("\\alpha \\leq \\beta"), "α ≤ β", "Greek letters and relations");
eq(formulaUnicode("\\bar{x} = \\frac{1}{n}\\sum_{i=1}^{n} x_i"), "x̄ = 1/n\u2009∑ᵢ₌₁ⁿ\u2009xᵢ", "an accent, a fraction, a big operator's limits");
eq(formulaUnicode("\\sqrt{x+1}"), "√(x + 1)", "a root over more than one thing, in brackets");
eq(formulaUnicode("\\frac{a+b}{2}"), "(a + b)/2", "a fraction on one line");
eq(formulaUnicode("\\frac{x_1 - x_2}{s_p}"), "(x₁ − x₂)/sₚ", "a letter with its scripts needs no brackets");
eq(formulaUnicode("\\frac{1}{ab}"), "1/(ab)", "two letters do");
eq(formulaUnicode("\\frac{m}{2} c^2"), "m/2\u2009c²", "what follows a fraction is set apart, not read as its denominator");
eq(formulaUnicode("(\\frac{a}{b})"), "(a/b)", "but not a closing bracket");
eq(formulaUnicode("\\frac{a}{b} + 1"), "a/b + 1", "nor an operator");
eq(formulaUnicode("\\frac{a}{b}\\quad x"), "a/b\u2003x", "nor where a space is already");
eq(formulaUnicode("\\frac{1}{a_1 b}"), "1/(a₁b)", "and so does a scripted letter followed by another");
eq(formulaUnicode("\\sin x \\cdot \\text{rate}"), "sin\u2009x · rate", "functions and text upright");
eq(formulaUnicode("x \\in \\mathbb{R}"), "x ∈ ℝ", "blackboard bold");
eq(formulaUnicode("x^q"), null, "a script Unicode has no character for: not in a terminal");
eq(formulaUnicode("\\begin{aligned} a \\end{aligned}"), null, "an environment: as written");
eq(formulaUnicode("a & b"), null, "an alignment: as written");
eq(formulaUnicode("\\unknowncommand x"), null, "a command not known: as written");
eq(formulaUnicode("{x"), null, "an open brace: as written");
eq(formulaPieces("x^q"), [{ text: "x", italic: true, script: 0 }, { text: "q", italic: true, script: 1 }],
  "pieces: a variable in italic, its script raised");
eq(formulaHtml("s_p^2 < 0.05", esc), "<i>s</i><sub><i>p</i></sub><sup>2</sup> &lt; 0.05", "as HTML");
eq(formulaHtml("\\sum_{i=1}^n", esc), "∑<sub><i>i</i>=1</sub><sup><i>n</i></sup>", "a script's pieces in one tag");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
