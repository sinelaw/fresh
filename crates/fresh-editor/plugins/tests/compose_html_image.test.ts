/** Reading the images of raw HTML (`markdown_compose/html_image.ts`). */
import { htmlContent, htmlImageSources, loneImages, rawHtmlEnd, withImageUrls } from "../markdown_compose/html_image.ts";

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

const image = (html: string) => loneImages(html)[0]?.image ?? null;
const plain = (src: string) => ({ src, alt: "", title: "" });

eq(image('<img src="./a.png" alt="A > b &amp; c" title=\'T\' />'), { src: "./a.png", alt: "A > b & c", title: "T" }, "attributes, quoted and decoded");
eq(image("<IMG SRC=a.png>"), plain("a.png"), "capitals and no quotes");
eq(image("<img\n  src = \"a b.png\"\n>"), plain("a b.png"), "a tag over several lines");
eq(image('<img src="a.png" width="50%" height="20px">'),
  { ...plain("a.png"), width: { n: 50, unit: "%" }, height: { n: 20, unit: "px" } }, "a width and a height");
eq(image('<img src="a.png" width="auto" height="0">'), plain("a.png"), "lengths that are none");
const two = '<div class="x">\n  <img src="a.png">\n</div>\n<img src="b.png">\n';
eq(loneImages(two).map((f) => [f.start, f.at, f.end]), [[0, 18, 42], [43, 43, 60]], "two in a row, and where they are");
eq(image('<figure><picture><source srcset="b.png"><img src="a.png"></picture></figure>'), plain("a.png"), "nested wrappers");
eq([
  "<img alt='no source'>", "<div><img src=a.png>", "<img src=a.png></div>", "<div><img src=a.png></p></div>",
  "<div><img src=a.png> text</div>", "<span><img src=a.png></span>", "<img src=a.png><img src=b.png>",
  "<!-- <img src=a.png> -->", "<!-- x --><img src=a.png>", '<img src="a.png', "<imgs src=a.png>", "text",
  "<img src=a.png>\n<p>text</p>", "<!DOCTYPE x>\n<img src=a.png>",
  '<source srcset="b.png"><img src="a.png">',
].filter((html) => image(html) !== null), [], "HTML that is not one image alone");

eq(htmlContent("<p>a <b>b</b></p><img src=a.png><script>x < y</script><!-- c -->"),
  [{ t: "break" }, { t: "text", v: "a " }, { t: "text", v: "b" }, { t: "break" }, { t: "image", image: plain("a.png") }],
  "what HTML shows");

eq(htmlContent("<!DOCTYPE html><?php x ?><![CDATA[y]]>a < b"), [{ t: "text", v: "a < b" }], "declarations show nothing");

// Each unclosed tag used to be read to the end of the text.
const hostile = "<img src=a>" + "<a ".repeat(200000);
eq([loneImages(hostile).length, htmlImageSources(hostile, true)], [0, ["a"]], "a great many tags never closed");

eq(["<!-- a", "<!-- a -->", "<pre>", "<PRE class=x>x</PRE>", "<div>", "<present>"].map((l) => rawHtmlEnd(l) !== null),
  [true, false, true, false, false, false], "raw HTML that blank lines are part of");

const set = '<picture><source srcset="b.png 2x, c.png"><img src="a&amp;b.png" srcset="d.png 100w"></picture><!-- <img src=no.png> -->';
eq(htmlImageSources(set, false), ["a&b.png"], "the images' files");
eq(htmlImageSources(set, true), ["b.png", "c.png", "a&b.png", "d.png"], "and those of their sets");
const urls = new Map([["a&b.png", "data:a"], ["c.png", "data:c"]]);
eq(withImageUrls(set, urls),
  '<picture><source srcset="b.png 2x, data:c"><img src="data:a" srcset="d.png 100w"></picture><!-- <img src=no.png> -->',
  "files as URLs, the rest as written");
eq(withImageUrls('<img src=x.png srcset="c.png 1x,a&amp;b.png 2x, d.png">', urls),
  '<img src=x.png srcset="data:c 1x, data:a 2x, d.png">', "a set with no space after its commas");
eq(withImageUrls("<IMG alt=x SRC=c.png>", urls), '<IMG alt=x SRC="data:c">', "an unquoted source is quoted");

if (failures > 0) {
  console.log(`${failures} failed`);
  process.exit(1);
}
