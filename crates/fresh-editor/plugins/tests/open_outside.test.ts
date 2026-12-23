/** Which links may go to the system's opener (`lib/open_outside.ts`). */
import { isWebUrl } from "../lib/open_outside.ts";

let failures = 0;
function check(ok: boolean, name: string): void {
  if (!ok) {
    console.log(`FAIL ${name}`);
    failures++;
  } else {
    console.log(`ok   ${name}`);
  }
}

for (const url of [
  "https://github.com/sinelaw/fresh",
  "http://example.com/a?b=c&d=e#f",
  "HTTPS://GITHUB.COM/x/y",
]) {
  check(isWebUrl(url), `a web page opens: ${url}`);
}

// A project's `.git/config` names its remote: none of these is a page, and
// the opener would open, or run, each.
for (const url of [
  "file:///etc/passwd",
  "/srv/git/repo.git",
  "../evil.desktop",
  "ext::sh -c touch% /tmp/x",
  "ms-msdt:/id PCWDiagnostic",
  "search-ms:query=x",
  "-aCalculator",
  "https://example.com/ -a Calculator",
  "https://example.com/\u0007",
  "https:evil",
  "",
]) {
  check(!isWebUrl(url), `not opened: ${JSON.stringify(url)}`);
}

if (failures > 0) {
  console.log(`${failures} failure(s)`);
  process.exit(1);
}
