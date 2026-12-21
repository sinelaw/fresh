/// <reference path="../lib/fresh.d.ts" />

// SSH: parsing ~/.ssh/config and ssh targets, and the host-key checks
// behind trust on first use.

import { raw, text } from "../lib/widgets.ts";
import { homeDir } from "./util.ts";

const editor = getEditor();

// `[user@]host[:port]` (or a pasted `ssh://…`) → the part ssh takes as the
// destination and the port for `-p`.
//
// **An IPv6 literal is all colons, so the port cannot be "after the colon".**
// A greedy `(.+):(\d+)$` reads `::1` as host `:` port `1`, and `2001:db8::1`
// as host `2001:db8:` port `1` — then reports "could not resolve hostname :",
// which points the user at the wrong field. A port therefore only counts when
// what precedes it is bracketed, or contains no colon at all.
export function parseSshTarget(t: string): { dest: string; port: string | null } {
  const raw = t.trim().replace(/^ssh:\/\//, "").replace(/\/.*$/, "");
  const at = raw.lastIndexOf("@");
  const user = at >= 0 ? raw.slice(0, at + 1) : "";
  const host = at >= 0 ? raw.slice(at + 1) : raw;

  const bracketed = /^\[([^\]]*)\](?::(\d+))?$/.exec(host);
  if (bracketed) {
    return { dest: `${user}[${bracketed[1]}]`, port: bracketed[2] ?? null };
  }
  const m = /^([^:]*):(\d+)$/.exec(host);
  return m ? { dest: user + m[1], port: m[2] } : { dest: raw, port: null };
}

// === Host-key trust (trust on first use) ====================================
//
// ssh refuses a host key it has never seen, and every ssh call the
// orchestrator makes runs under `BatchMode=yes` — a carrier with piped stdio
// and a probe behind a dialog both have nowhere to put an interactive prompt.
// So a host the user has never connected to fails with a bare
// `Host key verification failed.` and no way forward inside the editor: the
// remedy is a shell, which is exactly what a workspace dialog exists to save
// the user. Every other ssh client answers this with a yes/no prompt showing
// the key's fingerprint. This is that prompt.
//
// **Accepting re-runs ssh rather than writing `known_hosts` here.** Which file
// the line belongs in is the user's config to decide (`UserKnownHostsFile`,
// possibly several, possibly hashed by `HashKnownHosts`), and reimplementing
// that lookup would be a second answer to a question ssh already answers.
// `StrictHostKeyChecking=accept-new` on one throwaway connection makes ssh
// record it, in the right file, in the right form.

// A scan is a direct TCP dial; it should not outlive the form's own probe.
const HOSTKEY_SCAN_TIMEOUT_S = 6;

// True when `err` is ssh refusing to continue because it does not trust the
// host key. Deliberately the one error the trust flow triggers on: a broad
// `Err(_)` retry would re-run creates that failed for reasons a fingerprint
// dialog cannot fix.
export function isHostKeyFailure(err: string): boolean {
  return /host key verification failed/i.test(err);
}

// What ssh itself resolves for a destination (`ssh -G`), lowercased keyword →
// value. Read instead of re-parsing `~/.ssh/config` because the file's real
// grammar — `Match`, `Include`, canonicalisation, system-wide defaults, the
// first-value-wins rule across all of them — is ssh's to interpret; the
// plugin's own parser reads only enough to list aliases.
async function sshEffectiveConfig(argv: string[]): Promise<Map<string, string>> {
  const out = new Map<string, string>();
  const r = await editor.spawnHostProcess("ssh", ["-G", ...argv]);
  if (r.exit_code !== 0) return out;
  for (const line of (r.stdout || "").split(/\r?\n/)) {
    const i = line.indexOf(" ");
    if (i <= 0) continue;
    const key = line.slice(0, i).toLowerCase();
    if (!out.has(key)) out.set(key, line.slice(i + 1).trim());
  }
  return out;
}

// The fingerprints of the keys a host presents, as `ssh-keygen -l` renders
// them (`256 SHA256:… (ED25519)`).
//
// Empty is a legitimate answer, not a failure: `ssh-keyscan` dials the address
// directly, so a host reached through `ProxyJump` / `ProxyCommand` has no
// fingerprint to show from here. The dialog says so rather than inventing one.
async function scanHostKeyFingerprints(host: string, port: string): Promise<string[]> {
  if (!host) return [];
  const scan = await editor.spawnHostProcess("ssh-keyscan", [
    "-T", String(HOSTKEY_SCAN_TIMEOUT_S),
    ...(port ? ["-p", port] : []),
    "--", host,
  ]);
  const keys = (scan.stdout || "")
    .split(/\r?\n/)
    .map((l) => l.trim())
    .filter((l) => l && !l.startsWith("#"));
  if (keys.length === 0) return [];
  // `ssh-keygen -l` reads a *file*, and `spawnHostProcess` execs rather than
  // running a shell, so there is no pipe to hand it — the scan goes through a
  // staging directory the editor hands out and takes back.
  const token = await editor.scratchCreateAsync("hostkey");
  if (!token) return [];
  const dir = editor.scratchPath(token);
  if (!dir) return [];
  const tmp = editor.pathJoin(dir, "keys");
  if (!(await editor.writeFileAsync(editor.localPath(tmp), `${keys.join("\n")}\n`))) {
    void editor.scratchDiscardAsync(token);
    return [];
  }
  const fp = await editor.spawnHostProcess("ssh-keygen", ["-l", "-f", tmp]);
  void editor.scratchDiscardAsync(token);
  if (fp.exit_code !== 0) return [];
  return (fp.stdout || "")
    .split(/\r?\n/)
    .map((l) => l.trim())
    .filter(Boolean)
    .map(trimFingerprintComment);
}

// `ssh-keygen -l` prints `<bits> <fingerprint> <comment> (<TYPE>)`, and for a
// scanned key the comment is the address — which the dialog already states on
// its own line. Drop it so the line the user has to *compare* is the
// fingerprint and nothing else. Anything that does not match the shape is
// left exactly as ssh-keygen wrote it.
function trimFingerprintComment(line: string): string {
  const m = /^(\S+\s+\S+)\s+.*\s(\([^()]*\))$/.exec(line);
  return m ? `${m[1]} ${m[2]}` : line;
}

// Everything the trust dialog states about the host being trusted.
export interface HostKeyOffer {
  // The destination as the user named it (an alias, or `user@host`).
  target: string;
  // Where ssh will actually connect, from `ssh -G`.
  where: string;
  // `ssh-keygen -l` lines; empty when the key could not be read from here.
  fingerprints: string[];
  // The `known_hosts` the accept will write to, for the consequence line.
  knownHosts: string;
}

// Gather what the dialog needs to show. Two cheap host processes, run only on
// the failure path — nothing here happens on a host that is already trusted.
export async function hostKeyOffer(argv: string[], target: string): Promise<HostKeyOffer> {
  const cfg = await sshEffectiveConfig(argv);
  const host = cfg.get("hostname") ?? "";
  const port = cfg.get("port") ?? "";
  // `UserKnownHostsFile` may name several files; ssh writes the first.
  const knownHosts = (cfg.get("userknownhostsfile") ?? "").split(/\s+/)[0] ?? "";
  return {
    target,
    where: host ? (port && port !== "22" ? `${host} port ${port}` : host) : target,
    fingerprints: await scanHostKeyFingerprints(host, port),
    knownHosts,
  };
}

// Why an ssh test failed, said beside the field that caused it.
export function sshFailureHint(err: string): string {
  if (/permission denied/i.test(err)) return editor.t("machine.hint_denied");
  if (/could not resolve|name or service not known|nodename nor servname/i.test(err)) {
    return editor.t("machine.hint_resolve");
  }
  if (/connection refused|timed out|no route to host|network is unreachable/i.test(err)) {
    return editor.t("machine.hint_unreachable");
  }
  if (/host key verification failed/i.test(err)) return editor.t("machine.hint_hostkey");
  return "";
}

// === `~/.ssh/config` ========================================================
//
// Reading it is the whole of Fresh's involvement with the file: it populates
// the Host picker and is never written to (design §4.4, §5.3). A host saved
// with Fresh is a Fresh machine; a host here is an ssh host.

export interface SshConfigHost {
  alias: string;
  hostName?: string;
  user?: string;
  port?: string;
}

// Whether `p` is a folder on this computer (`fileExists` is true for a file
// too). A workspace's terminal can only start in one of these.
export async function isLocalDir(p: string): Promise<boolean> {
  if (!p) return false;
  const st = (await editor.fileStatAsync(editor.localPath(p))) as { isDir?: boolean } | null;
  return !!st?.isDir;
}

// Expand a leading `~` and resolve a relative path against `~/.ssh`, which
// is what ssh does for `Include` and identity files.
function sshPath(p: string): string {
  const home = homeDir();
  if (p.startsWith("~/")) return `${home}/${p.slice(2)}`;
  if (p.startsWith("/") || /^[A-Za-z]:[\\/]/.test(p)) return p;
  return `${home}/.ssh/${p}`;
}

// The files a (possibly globbed) `Include` names. One `*`/`?` glob in the
// last segment is what managed setups use (`config.d/*`); anything fancier
// is matched as a literal.
async function sshIncludeFiles(pattern: string): Promise<string[]> {
  const full = sshPath(pattern);
  const slash = full.lastIndexOf("/");
  const dir = slash >= 0 ? full.slice(0, slash) : ".";
  const leaf = slash >= 0 ? full.slice(slash + 1) : full;
  if (!/[*?]/.test(leaf)) return (await editor.fileExistsAsync(editor.localPath(full))) ? [full] : [];
  const re = new RegExp("^" + leaf.replace(/[.+^${}()|[\]\\]/g, "\\$&").replace(/\*/g, ".*").replace(/\?/g, ".") + "$");
  try {
    return (await editor.readDirAsync(editor.localPath(dir)))
      .filter((e) => !e.is_dir && re.test(e.name))
      .map((e) => `${dir}/${e.name}`)
      .sort();
  } catch {
    return [];
  }
}

// Parse one ssh config file into `hosts`, following `Include`. A `Host`
// line carries several aliases and every one of them gets the block's
// settings; patterns (`*`, `?`, `!`) are defaults, not hosts, and are
// dropped; ssh's first-obtained-value-wins rule is kept per alias.
// `seen` is every config path already parsed on this walk. The depth cap
// alone bounds recursion but not work: `Include config.d/*` in a file that
// the glob itself matches re-reads the whole directory at every level, so a
// user with twenty files there pays twenty to the eighth. Visiting each file
// once also makes a diamond include (two files including a third) parse it
// once, which is what OpenSSH's first-value-wins semantics assume anyway.
async function parseSshConfig(
  path: string,
  hosts: SshConfigHost[],
  depth: number,
  seen: Set<string>,
): Promise<void> {
  if (depth > 8 || seen.has(path)) return;
  seen.add(path);
  // The config lives on this machine even when the active window is a
  // remote one, hence `localPath`. A missing file reads back as null:
  // nothing to parse.
  const text = await editor.readFileAsync(editor.localPath(path));
  if (!text) return;
  let block: SshConfigHost[] = [];
  for (const raw of text.split(/\r?\n/)) {
    const line = raw.trim();
    if (line === "" || line.startsWith("#")) continue;
    const m = /^(\S+?)(?:\s*=\s*|\s+)(.*)$/.exec(line);
    if (!m) continue;
    const key = m[1].toLowerCase();
    const value = m[2].trim().replace(/^"(.*)"$/, "$1");
    if (key === "host") {
      block = [];
      for (const alias of value.split(/\s+/)) {
        if (!alias || /[*?!]/.test(alias)) continue;
        let h = hosts.find((x) => x.alias === alias);
        if (!h) {
          h = { alias };
          hosts.push(h);
        }
        block.push(h);
      }
      continue;
    }
    if (key === "match") {
      block = [];
      continue;
    }
    if (key === "include") {
      for (const pat of value.split(/\s+/)) {
        for (const file of await sshIncludeFiles(pat)) await parseSshConfig(file, hosts, depth + 1, seen);
      }
      continue;
    }
    for (const h of block) {
      if (key === "hostname" && h.hostName === undefined) h.hostName = value;
      else if (key === "user" && h.user === undefined) h.user = value;
      else if (key === "port" && h.port === undefined) h.port = value;
    }
  }
}

// Every named host `~/.ssh/config` configures, in file order. Empty when
// there is no config, so the form falls back to a plain Host field.
export async function sshConfigHosts(): Promise<SshConfigHost[]> {
  const hosts: SshConfigHost[] = [];
  const home = homeDir();
  if (home) await parseSshConfig(`${home}/.ssh/config`, hosts, 0, new Set());
  return hosts;
}

// What ssh will connect to for a picked host, for the note under the
// picker: `user@hostname:port`, with the alias standing in for a `HostName`
// that carries a `%h`-style token ssh expands and we cannot.
export function sshResolvedTarget(h: SshConfigHost): string {
  const raw = h.hostName && !h.hostName.includes("%") ? h.hostName : h.alias;
  // An IPv6 literal is bracketed, so the `:port` this appends is still the
  // port — `::1` and `22` joined bare reads as a host of `::1:22`, which
  // `parseSshTarget` can only take whole, losing the port.
  const host = raw.includes(":") && !raw.startsWith("[") ? `[${raw}]` : raw;
  return (h.user ? `${h.user}@` : "") + host + (h.port ? `:${h.port}` : "");
}
