// A terminal's tab title, named as the editor names its terminal tabs
// (`ShellPlace::tab_title`): a shell in a container or on an SSH host is
// named for its place, never for the client on the host that reaches it.
//
// Run: node --test crates/fresh-editor/web-client/app/test/

import { test } from "node:test";
import assert from "node:assert/strict";
import { tabTitle, programName } from "../js/term_title.js";

const container = { place: "Container: 0123456789ab", client: "docker" };

test("a local shell's tab is the title its program set", () => {
  assert.equal(tabTitle(null, "root@host: ~/proj"), "root@host: ~/proj");
  assert.equal(tabTitle(null, ""), "");
  // A local Windows shell's console title is what runs: kept.
  assert.equal(tabTitle(null, "C:\\Windows\\system32\\cmd.exe"), "C:\\Windows\\system32\\cmd.exe");
});

test("a relayed shell is named for its place, then its title", () => {
  assert.equal(tabTitle(container, ""), "Container: 0123456789ab");
  assert.equal(tabTitle(container, "vscode@28581b0e6b44: /bin/bash"), "Container: 0123456789ab \u2014 vscode@28581b0e6b44: /bin/bash");
  // A title that names the place already is not prefixed with it.
  assert.equal(tabTitle(container, "in Container: 0123456789ab"), "in Container: 0123456789ab");
});

test("the client's console title is not a relayed shell's title", () => {
  for (const t of ["C:\\Program Files\\Docker\\Docker\\resources\\bin\\docker.exe", "c:\\program files\\docker\\DOCKER.EXE", "/usr/bin/docker", "docker"]) {
    assert.equal(tabTitle(container, t), "Container: 0123456789ab", t);
  }
  assert.equal(tabTitle(container, "C:\\Windows\\system32\\bash.exe"), "Container: 0123456789ab \u2014 C:\\Windows\\system32\\bash.exe");
  const ssh = { place: "me@box", client: "C:\\Windows\\System32\\OpenSSH\\ssh.exe" };
  assert.equal(tabTitle(ssh, "C:\\WINDOWS\\System32\\OpenSSH\\ssh.exe"), "me@box");
});

test("a program is named by its file, less .exe", () => {
  assert.equal(programName("C:\\a b\\docker.exe"), "docker");
  assert.equal(programName("/usr/bin/docker"), "docker");
  assert.equal(programName("docker"), "docker");
});
