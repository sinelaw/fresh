/// <reference path="../lib/fresh.d.ts" />

// Create specs: everything a workspace create needs, captured up front as
// plain values (CreateSpec) for a local, SSH or Kubernetes target, so the
// create itself never reads the form.

import { splitAgentCmd } from "../lib/agent_launch.ts";
import { label } from "../lib/widgets.ts";
import { agentEntryForCmd, resolveAgentLaunch } from "./agents.ts";
import { parseSshTarget } from "./ssh.ts";
import { type CreateSpec, type RemoteWorktreePlan } from "./types.ts";

const editor = getEditor();

// =============================================================================
// Non-blocking workspace creation
//
// Submitting the New-Workspace form no longer blocks the editor behind a
// modal "Creating…/Connecting…" view. Instead the form's inputs are captured
// into a self-contained `CreateSpec`, the form closes, and a synthetic
// placeholder row appears in the dock — "Creating…" for a local worktree,
// "Connecting…" for a remote host that may not even be reachable yet. The
// real work runs in the background; the user is free to switch to any other
// workspace meanwhile. On success the placeholder is dropped and the real
// live window takes its place; on failure the row flips to an error state
// offering retry / dismiss.
//
// Remote attaches are *serialised*: the host's `cancelRemoteAgent()` cancels
// EVERY in-flight connect, so two concurrent background attaches could not be
// cancelled independently. Remote placeholders therefore run one at a time
// through `remoteCreateQueue` / `remoteInFlightId`. Local creates have no such
// constraint and run immediately, in parallel.
//
// Still-creating specs are persisted (`savePendingSpecs`) so a quit + restart
// re-surfaces them as resumable ("paused") rows via `recoverPendingWorkspaces`
// on the `ready` hook.
// =============================================================================

export type CaptureResult = { ok: true; spec: CreateSpec } | { ok: false; error: string };

// ---------------------------------------------------------------------
// Spec builders — plain values in, a `CreateSpec` out.
//
// These are the single construction path for a workspace create. The
// dialog reaches them through `captureCreateSpec` (which does nothing but
// read its fields), and the plugin API's `newWorkspace` reaches them
// directly with the caller's options. Neither side builds a spec of its
// own, so a new agent flag or a changed default lands in both at once —
// the API used to assemble the local spec inline and had already drifted
// into being a second, near-copy of the local branch below.
// ---------------------------------------------------------------------

/// Per-agent launch options, gated on what the resolved agent supports.
/// Shared by every backend so a bare terminal (or a command that isn't a
/// known agent) never gets stray flags or a prompt appended.
export interface AgentOptionInputs {
  auto: boolean;
  prompt: string;
  teach: boolean;
}

export function gateAgentOptions(
  cmd: string,
  o: AgentOptionInputs,
): { auto: boolean; startPrompt: string; teachFreshCli: boolean } {
  const entry = agentEntryForCmd(cmd);
  return {
    auto: !!entry?.auto && o.auto,
    startPrompt: entry?.prompt ? o.prompt : "",
    teachFreshCli: !!entry?.systemPrompt && o.teach,
  };
}

// The argv a remote transport runs: the agent command with its auto-mode
// flag and start prompt folded in (the same resolution the local launch
// does), for an agent the registry knows; anything else passes through. No
// session id is pinned: a remote agent's restart re-runs this argv, and the
// agent refuses an id that is already in use.
export function remoteAgentArgv(cmd: string, o: AgentOptionInputs): string[] {
  const argv = splitAgentCmd(cmd);
  const gated = gateAgentOptions(cmd, o);
  return resolveAgentLaunch(argv, { auto: gated.auto, prompt: gated.startPrompt, pinSession: false }).launch;
}

export interface LocalSpecInputs extends AgentOptionInputs {
  projectPath: string;
  /// Explicit workspace name; "" ⇒ auto-generated at create time.
  name: string;
  cmd: string;
  branch: string;
  newBranch: string;
  createWorktree: boolean;
  /// Row label to show while the create runs. "" ⇒ derived from the name /
  /// the project's basename, which is what the dialog's placeholder shows.
  displayLabel?: string;
}

export function buildLocalSpec(o: LocalSpecInputs): CreateSpec {
  return {
    backend: "local",
    projectPath: o.projectPath,
    name: o.name,
    cmd: o.cmd,
    ...gateAgentOptions(o.cmd, o),
    branch: o.branch,
    newBranch: o.newBranch,
    createWorktree: o.createWorktree,
    displayLabel: o.displayLabel ||
      o.name ||
      editor.pathBasename(o.projectPath) ||
      editor.t("dock.pending_default_name"),
    displayProject: o.projectPath,
  };
}

export interface SshSpecInputs extends AgentOptionInputs {
  /// `[user@]host[:port]`, or a pasted `ssh://…`.
  host: string;
  name: string;
  cmd: string;
  /// Remote directory to root the session at.
  remotePath: string;
  /// Identity file passed to ssh.
  identity: string;
  /// Extra ssh arguments, already split into argv.
  extraArgs: string[];
  /// When set, the create makes this worktree on the remote first and roots
  /// the session there. See `RemoteWorktreePlan`.
  worktree?: RemoteWorktreePlan;
}

export function buildSshSpec(o: SshSpecInputs): CaptureResult {
  // `[user@]host[:port]` (also tolerating a pasted `ssh://…`), through the
  // one parser that gets this right. The second copy here read the port as
  // whatever followed the last colon, which for `2001:db8::1` is a host of
  // `2001:db8:` on port 1 — a destination the user never typed, reported
  // against a field they cannot fix. The user is optional: a bare `host`
  // lets ssh resolve it from its own config.
  const { dest, port: portText } = parseSshTarget(o.host);
  const port = portText ? parseInt(portText, 10) : null;
  const at = dest.lastIndexOf("@");
  const user = at > 0 ? dest.slice(0, at) : undefined;
  // `parseSshTarget` brackets an IPv6 literal because that is the form `ssh`
  // takes on a command line; the transport carries the port in a field of its
  // own, so what it wants here is the bare address.
  const host = (at >= 0 ? dest.slice(at + 1) : dest).replace(/^\[(.*)\]$/, "$1");
  if (!host) return { ok: false, error: editor.t("err.ssh_host_required") };
  const agentArgv = remoteAgentArgv(o.cmd, o);
  const target = user ? `${user}@${host}` : host;
  // **The workspace name, not the machine twice.** A remote row renders the
  // label and then the backend target beside it, so a blank name read
  // `ssh:testbox  testbox` — naming the machine twice and the workspace never,
  // leaving two sessions on one host indistinguishable. The fix is upstream of
  // here: the form now hands over its generated default when the field is left
  // empty, so `o.name` is populated and the label is the workspace name, with
  // the machine appearing exactly once, in the row's target segment.
  //
  // The label deliberately does *not* also carry the target. Spelling it
  // `<name> · ssh:<target>` reads well in isolation but puts the machine back
  // in twice, and the dock is one narrow line: the extra width pushed the
  // pending status off the end, so a workspace being created showed its name
  // and host but never what it was doing. `remoteDetailSegs` guards the
  // duplication; keeping the label short is what leaves room for the status.
  const label = o.name || `ssh:${target}`;
  const spec: RemoteAgentSpec = {
    transport: {
      kind: "ssh",
      ...(user ? { user } : {}),
      host,
      port,
      identity_file: o.identity || null,
      remote_path: o.remotePath || null,
      ...(o.extraArgs.length > 0 ? { extra_args: o.extraArgs } : {}),
    },
    base_env: [],
    window: true,
    label,
    command: agentArgv.length > 0 ? agentArgv : undefined,
  };
  return {
    ok: true,
    spec: {
      backend: "ssh",
      spec,
      facet: { kind: "ssh", detail: target, state: "starting" },
      displayLabel: label,
      displayProject: target,
      persistCmd: o.cmd,
      ...(o.worktree ? { remoteWorktree: o.worktree } : {}),
    },
  };
}

export interface K8sSpecInputs extends AgentOptionInputs {
  /// Named target from `.fresh/k8s.json`; when set, `pod` is still required.
  target: string;
  context: string;
  namespace: string;
  pod: string;
  workspace: string;
  name: string;
  cmd: string;
}

export function buildK8sSpec(o: K8sSpecInputs): CaptureResult {
  if (o.target && !o.pod) return { ok: false, error: editor.t("err.k8s_named_target") };
  if (!o.namespace || !o.pod) {
    return { ok: false, error: editor.t("err.k8s_ns_pod_required") };
  }
  const agentArgv = remoteAgentArgv(o.cmd, o);
  const detail = `${o.namespace}/${o.pod}`;
  const label = o.name || `k8s:${detail}`;
  const spec: RemoteAgentSpec = {
    transport: {
      kind: "kubectl-exec",
      context: o.context || null,
      namespace: o.namespace,
      pod: o.pod,
      container: null,
      workspace: o.workspace || null,
    },
    base_env: [],
    // Born-attached: a new window beside the local ones (not a global
    // restart). Core records nothing about us — the orchestrator tracks the
    // session via the `window_created` hook once the connect succeeds.
    window: true,
    label,
    command: agentArgv.length > 0 ? agentArgv : undefined,
  };
  return {
    ok: true,
    spec: {
      backend: "kubernetes",
      spec,
      facet: { kind: "kubernetes", detail, state: "starting" },
      displayLabel: label,
      displayProject: detail,
      persistCmd: "",
    },
  };
}
