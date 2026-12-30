/// <reference path="./lib/fresh.d.ts" />
import { ENV_DUMP, parseEnvDump } from "./lib/env_dump.ts";
import { LOCAL_AUTHORITY } from "./lib/open_outside.ts";
const editor = getEditor();

/**
 * Dev Container Plugin
 *
 * Detects .devcontainer/devcontainer.json configurations and provides:
 * - Status bar summary of the container environment
 * - Info panel showing image, features, ports, env vars, lifecycle commands
 * - Lifecycle command runner via command palette
 * - Quick open for the devcontainer.json config file
 */

// =============================================================================
// Types
// =============================================================================

interface DevContainerConfig {
  name?: string;
  image?: string;
  build?: {
    dockerfile?: string;
    context?: string;
    args?: Record<string, string>;
    target?: string;
    cacheFrom?: string | string[];
  };
  dockerComposeFile?: string | string[];
  service?: string;
  features?: Record<string, string | boolean | Record<string, unknown>>;
  forwardPorts?: (number | string)[];
  portsAttributes?: Record<string, PortAttributes>;
  appPort?: number | string | (number | string)[];
  containerEnv?: Record<string, string>;
  remoteEnv?: Record<string, string>;
  userEnvProbe?: "none" | "loginShell" | "loginInteractiveShell" | "interactiveShell";
  containerUser?: string;
  remoteUser?: string;
  mounts?: (string | MountConfig)[];
  initializeCommand?: LifecycleCommand;
  onCreateCommand?: LifecycleCommand;
  updateContentCommand?: LifecycleCommand;
  postCreateCommand?: LifecycleCommand;
  postStartCommand?: LifecycleCommand;
  postAttachCommand?: LifecycleCommand;
  customizations?: Record<string, unknown>;
  runArgs?: string[];
  workspaceFolder?: string;
  workspaceMount?: string;
  shutdownAction?: string;
  overrideCommand?: boolean;
  init?: boolean;
  privileged?: boolean;
  capAdd?: string[];
  securityOpt?: string[];
  hostRequirements?: {
    cpus?: number;
    memory?: string;
    storage?: string;
    gpu?: boolean | string | { cores?: number; memory?: string };
  };
}

type LifecycleCommand = string | string[] | Record<string, string | string[]>;

interface PortAttributes {
  label?: string;
  protocol?: string;
  onAutoForward?: string;
  requireLocalPort?: boolean;
  elevateIfNeeded?: boolean;
}

interface MountConfig {
  type?: string;
  source?: string;
  target?: string;
}

// =============================================================================
// State
// =============================================================================

let config: DevContainerConfig | null = null;
let configPath: string | null = null;
let infoPanelBufferId: number | null = null;
let infoPanelSplitId: number | null = null;
let infoPanelOpen = false;
let cachedContent = "";

/// Single shared panel slot for every devcontainer-owned panel
/// (Show Info / Show Container Logs / Show Build Logs / Show
/// Forwarded Ports / lifecycle command output / build-log
/// streaming / failed-attach error). Without this, each `Show *`
/// invocation used to call `createVirtualBufferInSplit` directly,
/// which always creates a new horizontal split — so by the third
/// invocation the right column was several stacked panes ~5 rows
/// each, the layout became uninhabitable, and several downstream
/// L-rows in the usability bug table collapsed into "the layout
/// strategy is wrong."
///
/// Policy (matches the user's spec for fix #6 on retest):
///   - If `panelSplitId` is set AND that split still exists in
///     `editor.listSplits()`, REUSE it: focus + swap content.
///   - Otherwise, use the currently focused split — *don't*
///     spawn a new one. The first Show command therefore
///     replaces whatever is in the focused split (the user's
///     editor pane is gone if they didn't manually split first;
///     this is the explicit tradeoff the user picked over the
///     unbounded-stacking alternative).
let panelSplitId: number | null = null;
const panelBufferIds = new Set<number>();

// The in-flight `devcontainer up` handle (set before we await, cleared
// on exit). `devcontainer_cancel_attach` forwards `.kill()` to this.
// null when no attach is running.
let attachInFlight: ProcessHandle<SpawnResult> | null = null;

// Set by `devcontainer_cancel_attach` right before it kills the
// in-flight handle; read by `runDevcontainerUp` so the non-zero exit
// coming out of the kill doesn't also trigger a FailedAttach — the
// cancel already set the indicator back to Local.
let attachCancelled = false;

// Focus state for info panel buttons (Tab navigation like pkg.ts)
type InfoFocusTarget = { type: "button"; index: number };

interface InfoButton {
  id: string;
  label: string;
  command: string;
}

const infoButtons: InfoButton[] = [
  { id: "run", label: "Run Lifecycle", command: "devcontainer_run_lifecycle" },
  { id: "open", label: "Open Config", command: "devcontainer_open_config" },
  { id: "rebuild", label: "Rebuild", command: "devcontainer_rebuild" },
  { id: "close", label: "Close", command: "devcontainer_close_info" },
];

let infoFocus: InfoFocusTarget = { type: "button", index: 0 };

// =============================================================================
// Colors
// =============================================================================

const colors = {
  heading: [255, 200, 100] as [number, number, number],
  key: [100, 200, 255] as [number, number, number],
  value: [200, 200, 200] as [number, number, number],
  feature: [150, 255, 150] as [number, number, number],
  port: [255, 180, 100] as [number, number, number],
  footer: [120, 120, 120] as [number, number, number],
  button: [180, 180, 190] as [number, number, number],
  buttonFocused: [255, 255, 255] as [number, number, number],
  buttonFocusedBg: [60, 110, 180] as [number, number, number],
};

// =============================================================================
// Config Discovery
// =============================================================================

/// Last parse failure observed by `findConfig` — surfaced via
/// `setStatus` and an action popup at init / on file save so the
/// user notices broken JSON instead of silently losing every
/// `Dev Container:` command.
let lastParseError: { path: string; message: string } | null = null;

/// Why a parsed config cannot be used, or null when it can. Checks the
/// fields whose value decides how a command runs, so the rest of the plugin
/// never meets a value outside its type.
function configProblem(parsed: unknown): string | null {
  if (!parsed || typeof parsed !== "object" || Array.isArray(parsed)) {
    return "devcontainer.json must be a JSON object";
  }
  const probe = (parsed as Record<string, unknown>).userEnvProbe;
  if (
    probe !== undefined &&
    probe !== "none" &&
    probe !== "loginShell" &&
    probe !== "interactiveShell" &&
    probe !== "loginInteractiveShell"
  ) {
    return `userEnvProbe must be "none", "loginShell", "interactiveShell" or "loginInteractiveShell", not ${JSON.stringify(probe)}`;
  }
  return null;
}

function tryParse(path: string, content: string): boolean {
  try {
    const parsed = editor.parseJsonc(content) as unknown;
    const problem = configProblem(parsed);
    if (problem !== null) throw new Error(problem);
    config = parsed as DevContainerConfig;
    configPath = path;
    lastParseError = null;
    return true;
  } catch (e) {
    const message = e instanceof Error ? e.message : String(e);
    lastParseError = { path, message };
    // Set `configPath` to the broken file so the recovery
    // command set's `Open Config` can route the user there.
    // `config` stays null so callers that depend on parsed
    // fields (rebuild, attach) don't crash.
    configPath = path;
    editor.debug(`devcontainer: failed to parse ${path}: ${message}`);
    return false;
  }
}

function findConfig(): boolean {
  const cwd = editor.getCwd();
  lastParseError = null;

  // Priority 1: .devcontainer/devcontainer.json
  const primary = editor.pathJoin(cwd, ".devcontainer", "devcontainer.json");
  const primaryContent = editor.readFile(editor.authorityPath(primary));
  if (primaryContent != null) {
    if (tryParse(primary, primaryContent)) return true;
  }

  // Priority 2: .devcontainer.json
  const secondary = editor.pathJoin(cwd, ".devcontainer.json");
  const secondaryContent = editor.readFile(editor.authorityPath(secondary));
  if (secondaryContent != null) {
    if (tryParse(secondary, secondaryContent)) return true;
  }

  // Priority 3: .devcontainer/<subfolder>/devcontainer.json
  const dcDir = editor.pathJoin(cwd, ".devcontainer");
  if (editor.fileExists(editor.authorityPath(dcDir))) {
    const entries = editor.readDir(editor.authorityPath(dcDir));
    for (const entry of entries) {
      if (entry.is_dir) {
        const subConfig = editor.pathJoin(dcDir, entry.name, "devcontainer.json");
        const subContent = editor.readFile(editor.authorityPath(subConfig));
        if (subContent != null) {
          if (tryParse(subConfig, subContent)) return true;
        }
      }
    }
  }

  return false;
}

/// Surface the last parse error (if any) to the user via the status
/// bar. Idempotent — safe to call repeatedly. Bug #2 (silent JSON
/// syntax errors): without this, a broken `devcontainer.json`
/// causes `findConfig` to return false, no commands register,
/// and the user has no clue why the feature stopped working.
function showParseErrorIfAny(): void {
  if (!lastParseError) return;
  editor.setStatus(
    editor.t("status.parse_failed", {
      path: lastParseError.path,
      message: lastParseError.message,
    }),
  );
}

// =============================================================================
// Formatting Helpers
// =============================================================================

function formatLifecycleCommand(cmd: LifecycleCommand): string {
  if (typeof cmd === "string") return cmd;
  if (Array.isArray(cmd)) return cmd.join(" ");
  return Object.entries(cmd)
    .map(([k, v]) => `${k}: ${Array.isArray(v) ? v.join(" ") : v}`)
    .join("; ");
}

function formatMount(mount: string | MountConfig): string {
  if (typeof mount === "string") return mount;
  const parts: string[] = [];
  if (mount.source) parts.push(mount.source);
  parts.push("->");
  if (mount.target) parts.push(mount.target);
  if (mount.type) parts.push(`(${mount.type})`);
  return parts.join(" ");
}

function getImageSummary(): string {
  if (!config) return "unknown";
  if (config.image) return config.image;
  if (config.build?.dockerfile) return "Dockerfile: " + config.build.dockerfile;
  if (config.dockerComposeFile) return "Compose";
  return "unknown";
}

// =============================================================================
// Info Panel
// =============================================================================

function buildInfoEntries(): TextPropertyEntry[] {
  if (!config) return [];

  const entries: TextPropertyEntry[] = [];

  // Header
  const name = config.name ?? "unnamed";
  entries.push({
    text: editor.t("panel.header", { name }) + "\n",
    properties: { type: "heading" },
  });
  entries.push({ text: "\n", properties: { type: "blank" } });

  // Image / Build / Compose
  if (config.image) {
    entries.push({ text: editor.t("panel.section_image") + "\n", properties: { type: "heading" } });
    entries.push({ text: "  " + config.image + "\n", properties: { type: "value" } });
    entries.push({ text: "\n", properties: { type: "blank" } });
  } else if (config.build?.dockerfile) {
    entries.push({ text: editor.t("panel.section_build") + "\n", properties: { type: "heading" } });
    entries.push({ text: "  dockerfile: " + config.build.dockerfile + "\n", properties: { type: "value" } });
    if (config.build.context) {
      entries.push({ text: "  context: " + config.build.context + "\n", properties: { type: "value" } });
    }
    if (config.build.target) {
      entries.push({ text: "  target: " + config.build.target + "\n", properties: { type: "value" } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  } else if (config.dockerComposeFile) {
    entries.push({ text: editor.t("panel.section_compose") + "\n", properties: { type: "heading" } });
    const files = Array.isArray(config.dockerComposeFile)
      ? config.dockerComposeFile.join(", ")
      : config.dockerComposeFile;
    entries.push({ text: "  files: " + files + "\n", properties: { type: "value" } });
    if (config.service) {
      entries.push({ text: "  service: " + config.service + "\n", properties: { type: "value" } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Features
  if (config.features && Object.keys(config.features).length > 0) {
    entries.push({ text: editor.t("panel.section_features") + "\n", properties: { type: "heading" } });
    for (const [id, opts] of Object.entries(config.features)) {
      entries.push({ text: "  + " + id + "\n", properties: { type: "feature", id } });
      if (typeof opts === "object" && opts !== null) {
        const optStr = Object.entries(opts as Record<string, unknown>)
          .map(([k, v]) => `${k} = ${JSON.stringify(v)}`)
          .join(", ");
        if (optStr) {
          entries.push({ text: "      " + optStr + "\n", properties: { type: "feature-opts" } });
        }
      }
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Ports
  if (config.forwardPorts && config.forwardPorts.length > 0) {
    entries.push({ text: editor.t("panel.section_ports") + "\n", properties: { type: "heading" } });
    for (const port of config.forwardPorts) {
      const attrs = config.portsAttributes?.[String(port)];
      const proto = attrs?.protocol ?? "tcp";
      let detail = `  ${port} -> ${proto}`;
      if (attrs?.label) detail += ` (${attrs.label})`;
      if (attrs?.onAutoForward) detail += ` [${attrs.onAutoForward}]`;
      entries.push({ text: detail + "\n", properties: { type: "port", port: String(port) } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Environment
  const allEnv: Record<string, string> = {};
  if (config.containerEnv) Object.assign(allEnv, config.containerEnv);
  if (config.remoteEnv) Object.assign(allEnv, config.remoteEnv);
  const envKeys = Object.keys(allEnv);
  if (envKeys.length > 0) {
    entries.push({ text: editor.t("panel.section_env") + "\n", properties: { type: "heading" } });
    for (const k of envKeys) {
      entries.push({ text: `  ${k} = ${allEnv[k]}\n`, properties: { type: "env" } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Mounts
  if (config.mounts && config.mounts.length > 0) {
    entries.push({ text: editor.t("panel.section_mounts") + "\n", properties: { type: "heading" } });
    for (const mount of config.mounts) {
      entries.push({ text: "  " + formatMount(mount) + "\n", properties: { type: "mount" } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Users
  if (config.containerUser || config.remoteUser) {
    entries.push({ text: editor.t("panel.section_users") + "\n", properties: { type: "heading" } });
    if (config.containerUser) {
      entries.push({ text: "  containerUser: " + config.containerUser + "\n", properties: { type: "value" } });
    }
    if (config.remoteUser) {
      entries.push({ text: "  remoteUser: " + config.remoteUser + "\n", properties: { type: "value" } });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Lifecycle Commands
  const lifecycle: [string, LifecycleCommand | undefined][] = [
    ["initializeCommand", config.initializeCommand],
    ["onCreateCommand", config.onCreateCommand],
    ["updateContentCommand", config.updateContentCommand],
    ["postCreateCommand", config.postCreateCommand],
    ["postStartCommand", config.postStartCommand],
    ["postAttachCommand", config.postAttachCommand],
  ];
  const defined = lifecycle.filter(([, v]) => v !== undefined);
  if (defined.length > 0) {
    entries.push({ text: editor.t("panel.section_lifecycle") + "\n", properties: { type: "heading" } });
    for (const [cmdName, cmd] of defined) {
      entries.push({
        text: `  ${cmdName}: ${formatLifecycleCommand(cmd!)}\n`,
        properties: { type: "lifecycle", command: cmdName },
      });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Host Requirements
  if (config.hostRequirements) {
    const hr = config.hostRequirements;
    entries.push({ text: editor.t("panel.section_host_req") + "\n", properties: { type: "heading" } });
    if (hr.cpus) entries.push({ text: `  cpus: ${hr.cpus}\n`, properties: { type: "value" } });
    if (hr.memory) entries.push({ text: `  memory: ${hr.memory}\n`, properties: { type: "value" } });
    if (hr.storage) entries.push({ text: `  storage: ${hr.storage}\n`, properties: { type: "value" } });
    if (hr.gpu) entries.push({ text: `  gpu: ${JSON.stringify(hr.gpu)}\n`, properties: { type: "value" } });
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  // Separator before buttons
  entries.push({
    text: "─".repeat(40) + "\n",
    properties: { type: "separator" },
  });

  // Action buttons row (Tab-navigable, like pkg.ts)
  entries.push({ text: " ", properties: { type: "spacer" } });
  for (let i = 0; i < infoButtons.length; i++) {
    const btn = infoButtons[i];
    const focused = infoFocus.index === i;
    const leftBracket = focused ? "[" : " ";
    const rightBracket = focused ? "]" : " ";
    entries.push({
      text: `${leftBracket} ${btn.label} ${rightBracket}`,
      properties: { type: "button", focused, btnIndex: i },
    });
    if (i < infoButtons.length - 1) {
      entries.push({ text: " ", properties: { type: "spacer" } });
    }
  }
  entries.push({ text: "\n", properties: { type: "newline" } });

  // Help line
  entries.push({
    text: editor.t("panel.footer") + "\n",
    properties: { type: "footer" },
  });

  return entries;
}

function entriesToContent(entries: TextPropertyEntry[]): string {
  return entries.map((e) => e.text).join("");
}

function applyInfoHighlighting(): void {
  if (infoPanelBufferId === null) return;
  const bufferId = infoPanelBufferId;

  editor.clearNamespace(bufferId, "devcontainer");

  const content = cachedContent;
  if (!content) return;

  const lines = content.split("\n");
  let byteOffset = 0;

  for (let lineIdx = 0; lineIdx < lines.length; lineIdx++) {
    const line = lines[lineIdx];
    const lineStart = byteOffset;
    const lineByteLen = editor.utf8ByteLength(line);
    const lineEnd = lineStart + lineByteLen;

    // Heading lines (sections)
    if (
      line.startsWith("Dev Container:") ||
      line === editor.t("panel.section_image") ||
      line === editor.t("panel.section_build") ||
      line === editor.t("panel.section_compose") ||
      line === editor.t("panel.section_features") ||
      line === editor.t("panel.section_ports") ||
      line === editor.t("panel.section_env") ||
      line === editor.t("panel.section_mounts") ||
      line === editor.t("panel.section_users") ||
      line === editor.t("panel.section_lifecycle") ||
      line === editor.t("panel.section_host_req")
    ) {
      editor.addOverlay(bufferId, "devcontainer", lineStart, lineEnd, {
        fg: colors.heading,
        bold: true,
      });
    }
    // Feature lines
    else if (line.startsWith("  + ")) {
      editor.addOverlay(bufferId, "devcontainer", lineStart, lineEnd, {
        fg: colors.feature,
      });
    }
    // Port lines
    else if (line.match(/^\s+\d+\s*->/)) {
      editor.addOverlay(bufferId, "devcontainer", lineStart, lineEnd, {
        fg: colors.port,
      });
    }
    // Key = value lines (env vars)
    else if (line.match(/^\s+\w+\s*=/)) {
      const eqIdx = line.indexOf("=");
      if (eqIdx > 0) {
        const keyEnd = lineStart + editor.utf8ByteLength(line.substring(0, eqIdx));
        editor.addOverlay(bufferId, "devcontainer", lineStart, keyEnd, {
          fg: colors.key,
        });
      }
    }
    // Separator
    else if (line.match(/^─+$/)) {
      editor.addOverlay(bufferId, "devcontainer", lineStart, lineEnd, {
        fg: colors.footer,
      });
    }
    // Footer help line
    else if (line === editor.t("panel.footer")) {
      editor.addOverlay(bufferId, "devcontainer", lineStart, lineEnd, {
        fg: colors.footer,
        italic: true,
      });
    }

    byteOffset += lineByteLen + 1; // +1 for newline
  }

  // Apply button highlighting using entry-based scanning
  // We need to walk entries to find button text positions in the content
  applyButtonHighlighting();
}

function applyButtonHighlighting(): void {
  if (infoPanelBufferId === null) return;
  const bufferId = infoPanelBufferId;

  // Re-scan entries to find button positions
  const entries = buildInfoEntries();
  let byteOffset = 0;

  for (const entry of entries) {
    const props = entry.properties as Record<string, unknown>;
    const len = editor.utf8ByteLength(entry.text);

    if (props.type === "button") {
      const focused = props.focused as boolean;
      if (focused) {
        editor.addOverlay(bufferId, "devcontainer", byteOffset, byteOffset + len, {
          fg: colors.buttonFocused,
          bg: colors.buttonFocusedBg,
          bold: true,
        });
      } else {
        editor.addOverlay(bufferId, "devcontainer", byteOffset, byteOffset + len, {
          fg: colors.button,
        });
      }
    }

    byteOffset += len;
  }
}

function updateInfoPanel(): void {
  if (infoPanelBufferId === null) return;
  const entries = buildInfoEntries();
  cachedContent = entriesToContent(entries);
  editor.setVirtualBufferContent(infoPanelBufferId, entries);
  applyInfoHighlighting();
}

// =============================================================================
// Mode Definition
// =============================================================================

editor.defineMode(
  "devcontainer-info",
  [
    ["Tab", "devcontainer_next_button"],
    ["S-Tab", "devcontainer_prev_button"],
    ["Return", "devcontainer_activate_button"],
    ["M-r", "devcontainer_run_lifecycle"],
    ["M-o", "devcontainer_open_config"],
    ["M-b", "devcontainer_rebuild"],
    ["q", "devcontainer_close_info"],
    ["Escape", "devcontainer_close_info"],
  ],
  true, // read-only
  false, // allow_text_input
  true, // inherit Normal-context bindings so arrow keys / page nav still work
);

// =============================================================================
// Info Panel Button Navigation
// =============================================================================

// Plugin code runs inside an IIFE, so `function foo() {}` declarations don't
// land on globalThis on their own. Register each handler explicitly so it can
// be referenced by string name from defineMode bindings, registerCommand, and
// event handlers (see also pkg.ts).

function devcontainer_next_button(): void {
  if (!infoPanelOpen) return;
  infoFocus = { type: "button", index: (infoFocus.index + 1) % infoButtons.length };
  updateInfoPanel();
}
registerHandler("devcontainer_next_button", devcontainer_next_button);

function devcontainer_prev_button(): void {
  if (!infoPanelOpen) return;
  infoFocus = { type: "button", index: (infoFocus.index - 1 + infoButtons.length) % infoButtons.length };
  updateInfoPanel();
}
registerHandler("devcontainer_prev_button", devcontainer_prev_button);

function devcontainer_activate_button(): void {
  if (!infoPanelOpen) return;
  const btn = infoButtons[infoFocus.index];
  if (!btn) return;
  const handler = (globalThis as Record<string, unknown>)[btn.command];
  if (typeof handler === "function") {
    (handler as () => void)();
  }
}
registerHandler("devcontainer_activate_button", devcontainer_activate_button);

// =============================================================================
// Commands
// =============================================================================

async function devcontainer_show_info(): Promise<void> {
  if (!config) {
    editor.setStatus(editor.t("status.no_config"));
    return;
  }

  // Re-routed through the shared panel slot (Bug #6 retest):
  // dropping the previous flag-based dedupe because it kept the
  // info-panel buffer "open" in module state even when the user
  // had already closed it with `q`, leaving the next invocation
  // either refreshing a dead buffer or stacking a new split.
  // The slot helper handles existence-checking against the live
  // split list each call.
  infoFocus = { type: "button", index: 0 };
  const entries = buildInfoEntries();
  cachedContent = entriesToContent(entries);

  const result = await openVirtualInPanelSlot({
    name: "*Dev Container*",
    mode: "devcontainer-info",
    entries,
  });

  if (result !== null) {
    infoPanelOpen = true;
    infoPanelBufferId = result.bufferId;
    infoPanelSplitId = result.splitId;
    applyInfoHighlighting();
    editor.setStatus(editor.t("status.panel_opened"));
  }
}
registerHandler("devcontainer_show_info", devcontainer_show_info);

function devcontainer_close_info(): void {
  if (!infoPanelOpen) return;

  if (infoPanelSplitId !== null) {
    editor.closeSplit(infoPanelSplitId);
  }
  if (infoPanelBufferId !== null) {
    editor.closeBuffer(infoPanelBufferId);
  }

  infoPanelOpen = false;
  infoPanelBufferId = null;
  infoPanelSplitId = null;
  editor.setStatus(editor.t("status.panel_closed"));
}
registerHandler("devcontainer_close_info", devcontainer_close_info);

function devcontainer_open_config(): void {
  if (configPath) {
    editor.openFile(configPath, null, null);
  } else {
    editor.setStatus(editor.t("status.no_config"));
  }
}
registerHandler("devcontainer_open_config", devcontainer_open_config);

/// Offer the hooks that can run from this window: `initializeCommand` (on
/// the host) always, the container hooks only while attached to a container.
function devcontainer_run_lifecycle(): void {
  if (!config) {
    editor.setStatus(editor.t("status.no_config"));
    return;
  }
  const window = activeWindowRef();
  const cfg = config;
  const defined = LIFECYCLE_HOOKS.filter((hook) => cfg[hook] !== undefined);
  if (defined.length === 0) {
    editor.setStatus(editor.t("status.no_lifecycle"));
    return;
  }
  const runnable = defined.filter(
    (hook) => hookMachine(hook) === "host" || window.containerId !== null,
  );
  if (runnable.length === 0) {
    editor.setStatus(editor.t("status.lifecycle_requires_container"));
    return;
  }

  const suggestions: PromptSuggestion[] = runnable.map((hook) => ({
    id: hook,
    text: hook,
    description: formatLifecycleCommand(cfg[hook]!),
    value: hook,
  }));

  editor.startPrompt(editor.t("prompt.run_lifecycle"), "devcontainer-lifecycle");
  editor.setPromptSuggestions(suggestions);
}
registerHandler("devcontainer_run_lifecycle", devcontainer_run_lifecycle);



// =============================================================================
// Where commands run
// =============================================================================
//
// Every process this plugin starts runs on one of two machines. Each is a
// value that fixes everything about a run (the shell for a command string,
// the working directory, the environment), and a process can only be started
// through one, so none of those is ever left to a default:
//
//   - `Host`, this computer: `initializeCommand`, `devcontainer up` and
//     `docker`. Its shell is the one for the platform the local authority
//     reports, and every process runs in the window's folder.
//   - `Container`, the container a window is attached to: the other
//     lifecycle hooks. They run through the window's own authority, in the
//     container's `remoteWorkspaceFolder`, with the probed and configured
//     environment.
//
// Which machine a lifecycle hook runs on is fixed by its name, as the spec
// fixes it (`hookMachine`).
//
// Every command captures its window (`WindowRef`) when it starts and works
// from that, never from the active window, which can change while it awaits
// (the rule `search_replace.ts` follows too). What a command does to its
// window (status line, Remote Indicator, popups, splits, authority) acts on
// the active window, so it goes through `inWindow`.

/// A window, as a command found it when it started.
interface WindowRef {
  id: WindowId;
  /// Its folder, as the editor names it: buffer paths and state keys.
  root: string;
  /// The container it is attached to, from its authority label.
  containerId: string | null;
}

const CONTAINER_LABEL_PREFIX = "Container:";

/// The container id in an authority label, or null for any other authority.
function containerIdOfLabel(label: string): string | null {
  if (!label.startsWith(CONTAINER_LABEL_PREFIX)) return null;
  const id = label.slice(CONTAINER_LABEL_PREFIX.length);
  return id.length > 0 ? id : null;
}

/// The active window, for a command that is starting.
function activeWindowRef(): WindowRef {
  return {
    id: editor.activeWindow(),
    root: editor.getCwd(),
    containerId: containerIdOfLabel(editor.getAuthorityLabel()),
  };
}

/// Effects that came due while their window was in the background.
const deferredEffects = new Map<WindowId, Array<() => void>>();

/// Run `effect` while `window` is the active window: now if it is,
/// otherwise when the user returns to it.
function inWindow(window: WindowRef, effect: () => void): void {
  if (editor.activeWindow() === window.id) {
    effect();
    return;
  }
  const queued = deferredEffects.get(window.id);
  if (queued) queued.push(effect);
  else deferredEffects.set(window.id, [effect]);
}

function runDeferredEffects(windowId: WindowId): void {
  const queued = deferredEffects.get(windowId);
  if (!queued) return;
  deferredEffects.delete(windowId);
  for (const effect of queued) effect();
}

function setWindowStatus(window: WindowRef, message: string): void {
  inWindow(window, () => editor.setStatus(message));
}

/// A program and its arguments, started without a shell.
interface Invocation {
  program: string;
  args: string[];
}

/// How a machine runs a command string.
type Shell = "posix" | "cmd";

/// The shell of a machine that reports `platform`. The values are
/// `platform_label`'s: "linux", "macos" or "windows" for this computer,
/// "other" for the remaining (Unix-like) systems Fresh builds for, and
/// "linux" for anything reached over a transport, containers included.
function shellForPlatform(platform: string): Shell {
  switch (platform) {
    case "windows":
      return "cmd";
    case "linux":
    case "macos":
    case "other":
      return "posix";
    default:
      throw new Error(`devcontainer: unknown machine platform "${platform}"`);
  }
}

/// `cmd` run through `shell`. On Windows this is `cmd.exe /d /s /c`, which
/// is how the dev-container CLI runs a string command there (Node's
/// `shell: true`); the host spawn hands cmd a final `/c <command>` as its
/// raw command line, so quotes in it arrive as written. Everywhere else
/// `sh -c`.
function shellInvocation(shell: Shell, cmd: string): Invocation {
  return shell === "cmd"
    ? { program: "cmd", args: ["/d", "/s", "/c", cmd] }
    : { program: "sh", args: ["-c", cmd] };
}

/// `inv` with `env` set, through POSIX `env`. Empty `env` leaves it as is.
///
/// GNU `env` does not take `--` as the end of options (it dies with
/// `env: '--': No such file or directory`); it reads K=V words until the
/// first that is not one, so this is unambiguous as long as the program
/// name has no `=`.
function withEnv(env: Record<string, string>, inv: Invocation): Invocation {
  const keys = Object.keys(env);
  if (keys.length === 0) return inv;
  return {
    program: "env",
    args: [...keys.map((k) => `${k}=${env[k]}`), inv.program, ...inv.args],
  };
}

/// A Windows path without its verbatim `\\?\` prefix (`\\?\C:\x` is
/// `C:\x`, `\\?\UNC\server\share` is `\\server\share`).
function withoutVerbatimPrefix(path: string): string {
  if (path.startsWith("\\\\?\\UNC\\")) {
    return "\\\\" + path.slice("\\\\?\\UNC\\".length);
  }
  if (/^\\\\\?\\[A-Za-z]:\\/.test(path)) {
    return path.slice("\\\\?\\".length);
  }
  return path;
}

/// This computer. Made only by `openHost`.
interface Host {
  readonly shell: Shell;
  /// The window's folder as this computer's programs take it, and the
  /// working directory of every process `run` starts. On Windows the
  /// editor's verbatim `\\?\C:\...` form becomes `C:\...`: `cmd.exe`, which
  /// runs `.cmd` shims such as npm's `devcontainer.cmd`, cannot use a
  /// verbatim path as its working directory, and the dev-container CLI and
  /// Docker record a workspace as `C:\...`.
  readonly workspace: string;
  /// Runs `inv` in `workspace`. With `stderrTo`, its stderr goes into that
  /// file as it arrives (see `spawnHostProcess`).
  run(inv: Invocation, stderrTo?: string): ProcessHandle<SpawnResult>;
}

async function openHost(window: WindowRef): Promise<Host> {
  const machine = await editor.openMachine(LOCAL_AUTHORITY);
  const shell = shellForPlatform(machine.platform);
  await machine.close();
  const workspace = shell === "cmd" ? withoutVerbatimPrefix(window.root) : window.root;
  return {
    shell,
    workspace,
    run: (inv, stderrTo) => editor.spawnHostProcess(inv.program, inv.args, workspace, stderrTo),
  };
}

/// Whether two of this computer's paths name the same place, prefix-wise:
/// `path` lies under `dir`. On Windows the comparison ignores the
/// separator, the verbatim prefix and case: `pathJoin` gives
/// `//?/C:/proj/...` where a buffer's path may be `\\?\C:\proj\...` or
/// `C:\proj\...`.
function hostPathIsUnder(host: Host, path: string, dir: string): boolean {
  if (host.shell === "posix") return path.startsWith(dir);
  const key = (p: string): string =>
    withoutVerbatimPrefix(p.replace(/\//g, "\\")).toLowerCase();
  return key(path).startsWith(key(dir));
}

/// The container a window is attached to. Made only by `openContainer`.
interface Container {
  /// The id from the authority label, which `docker` accepts.
  readonly id: string;
  /// Its `remoteWorkspaceFolder`, recorded at attach: where its commands run.
  readonly workspace: string;
  /// The window's own authority, which runs commands in the container.
  /// The caller closes it.
  readonly machine: FreshMachine;
}

type ContainerLookup =
  | { kind: "attached"; container: Container }
  | { kind: "not_attached" }
  /// Attached, but its workspace folder was not recorded (an attach made
  /// by an older Fresh). Rebuilding records it.
  | { kind: "workspace_unknown" };

async function openContainer(window: WindowRef): Promise<ContainerLookup> {
  if (window.containerId === null) return { kind: "not_attached" };
  const workspace = readRemoteWorkspace(window.root);
  if (workspace === null) return { kind: "workspace_unknown" };
  const machine = await editor.openMachine({ kind: "window", window: window.id });
  return {
    kind: "attached",
    container: { id: window.containerId, workspace, machine },
  };
}

/// `docker <args>` on the host, or null when there is no `docker` to run.
/// Probes with `docker --version` rather than `which docker`: native
/// Windows has no `which` (same reasoning as `resolveDevcontainerBin`).
async function hostDocker(host: Host, args: string[]): Promise<SpawnResult | null> {
  const probe = await host.run({ program: "docker", args: ["--version"] });
  if (probe.exit_code !== 0) return null;
  return await host.run({ program: "docker", args });
}

// =============================================================================
// Lifecycle commands
// =============================================================================

type LifecycleHook =
  | "initializeCommand"
  | "onCreateCommand"
  | "updateContentCommand"
  | "postCreateCommand"
  | "postStartCommand"
  | "postAttachCommand";

/// Every hook, in the spec's order.
const LIFECYCLE_HOOKS: readonly LifecycleHook[] = [
  "initializeCommand",
  "onCreateCommand",
  "updateContentCommand",
  "postCreateCommand",
  "postStartCommand",
  "postAttachCommand",
];

/// Where a hook runs, per the spec: `initializeCommand` on the host, before
/// there is a container; the rest in the container.
function hookMachine(hook: LifecycleHook): "host" | "container" {
  return hook === "initializeCommand" ? "host" : "container";
}

function parseLifecycleHook(name: string): LifecycleHook | null {
  return (LIFECYCLE_HOOKS as readonly string[]).includes(name)
    ? (name as LifecycleHook)
    : null;
}

/// Somewhere lifecycle commands run. Made only by `hostRunner` and
/// `containerRunner`.
interface CommandRunner {
  readonly shell: Shell;
  run(inv: Invocation): PromiseLike<CommandResult>;
}

function hostRunner(host: Host): CommandRunner {
  return {
    shell: host.shell,
    run: async (inv) => {
      const r = await host.run(inv);
      return { code: r.exit_code, stdout: r.stdout, stderr: r.stderr };
    },
  };
}

/// Runs in `container`, in its workspace folder, with `env` set.
function containerRunner(container: Container, env: Record<string, string>): CommandRunner {
  const shell = shellForPlatform(container.machine.platform);
  if (shell !== "posix") {
    // A container reports "linux" (`platform_label`), and `withEnv` is POSIX.
    throw new Error(`devcontainer: container reports platform "${container.machine.platform}"`);
  }
  return {
    shell,
    run: (inv) => {
      const wrapped = withEnv(env, inv);
      return container.machine.run(wrapped.program, wrapped.args, container.workspace);
    },
  };
}

/// One command a lifecycle hook ran.
interface LifecycleRun {
  /// The entry's name in an object-form hook; null for a string or array.
  label: string | null;
  cmdline: string;
  result: CommandResult;
}

/// Run a hook's command as the spec says: a string through the machine's
/// shell, an array as a program and its arguments, an object's entries all
/// at once (the stage succeeds only if every one does).
async function runLifecycleCommand(
  runner: CommandRunner,
  cmd: LifecycleCommand,
): Promise<LifecycleRun[]> {
  const entries: Array<[string | null, string | string[]]> =
    typeof cmd === "string" || Array.isArray(cmd) ? [[null, cmd]] : Object.entries(cmd);
  return Promise.all(
    entries.map(async ([label, entry]): Promise<LifecycleRun> => {
      if (typeof entry === "string") {
        return { label, cmdline: entry, result: await runner.run(shellInvocation(runner.shell, entry)) };
      }
      const [program, ...args] = entry;
      const cmdline = entry.join(" ");
      if (program === undefined) {
        return { label, cmdline, result: { code: -1, stdout: "", stderr: "empty command array\n" } };
      }
      return { label, cmdline, result: await runner.run({ program, args }) };
    }),
  );
}

/// The status line for a hook's runs: done, or the first failure.
function lifecycleStatus(hook: LifecycleHook, runs: LifecycleRun[]): string {
  const failed = runs.find((r) => r.result.code !== 0);
  if (!failed) return editor.t("status.completed", { name: hook });
  return failed.label !== null
    ? editor.t("status.failed_sub", { name: hook, label: failed.label, code: String(failed.result.code) })
    : editor.t("status.failed", { name: hook, code: String(failed.result.code) });
}

/// Show a hook's runs: the status line, and every command's output in the
/// panel slot (failures first), even on success, so the user can see what
/// it did.
function surfaceLifecycleRuns(window: WindowRef, hook: LifecycleHook, runs: LifecycleRun[]): void {
  const sorted = [...runs].sort(
    (a, b) => Number(a.result.code === 0) - Number(b.result.code === 0),
  );
  const sections = sorted.map(({ label, cmdline, result: r }) => {
    const header = label !== null
      ? `--- ${hook} (${label}) — exit ${r.code} ---\n`
      : `--- ${hook} — exit ${r.code} ---\n`;
    const stderrBlock = r.stderr.length > 0
      ? (r.stdout.length > 0 ? "\n--- stderr ---\n" : "") + r.stderr
      : "";
    const body = r.stdout + stderrBlock;
    return header + `$ ${cmdline}\n` + (body.length > 0 ? body : "(no output)\n");
  });
  const status = lifecycleStatus(hook, runs);
  inWindow(window, () => {
    editor.setStatus(status);
    void openVirtualInPanelSlot({
      name: "*Dev Container Lifecycle*",
      mode: "devcontainer-info",
      entries: [{ text: sections.join("\n"), properties: { type: "log" } }],
    });
  });
}

/// Whether the user trusts `window`'s project, whose configuration decides
/// what is built, mounted and run (`initializeCommand` on this computer). If
/// not, the editor asks them, naming `program`, which they just asked for.
function trusted(window: WindowRef, program: string): boolean {
  if (editor.workspaceTrustLevel(window.root) === "trusted") return true;
  editor.requestWorkspaceTrust(program, window.root);
  return false;
}

/// Run `hook` from the palette, on the machine the spec puts it on.
async function runLifecycleHook(
  window: WindowRef,
  cfg: DevContainerConfig,
  hook: LifecycleHook,
  cmd: LifecycleCommand,
): Promise<void> {
  if (hookMachine(hook) === "host" && !trusted(window, hook)) return;
  setWindowStatus(window, editor.t("status.running", { name: hook }));
  if (hookMachine(hook) === "host") {
    const host = await openHost(window);
    surfaceLifecycleRuns(window, hook, await runLifecycleCommand(hostRunner(host), cmd));
    return;
  }
  const lookup = await openContainer(window);
  switch (lookup.kind) {
    case "not_attached":
      setWindowStatus(window, editor.t("status.lifecycle_requires_container"));
      return;
    case "workspace_unknown":
      setWindowStatus(window, editor.t("status.container_workspace_unknown"));
      return;
    case "attached": {
      const { container } = lookup;
      try {
        const env = await effectiveLifecycleEnv(window, cfg, container);
        const runs = await runLifecycleCommand(containerRunner(container, env), cmd);
        surfaceLifecycleRuns(window, hook, runs);
      } finally {
        await container.machine.close();
      }
      return;
    }
  }
}

/// `remoteWorkspaceFolder` as `devcontainer up` reported it, per window
/// folder, recorded at attach. Plugin global state, because the plugin
/// instance that runs lifecycle commands later is not the one that attached.
function remoteWorkspaceKey(root: string): string {
  return "remote-workspace:" + root;
}

function writeRemoteWorkspace(root: string, value: string): void {
  editor.setGlobalState(remoteWorkspaceKey(root), value);
}

function readRemoteWorkspace(root: string): string | null {
  const raw = editor.getGlobalState(remoteWorkspaceKey(root)) as unknown;
  return typeof raw === "string" && raw.length > 0 ? raw : null;
}

/// The `bash` flags for the configured `userEnvProbe`, or null for "none".
/// Unset is `loginInteractiveShell`, the spec's default. `tryParse` rejects
/// any other value, so the switch is exhaustive.
function userEnvProbeFlags(cfg: DevContainerConfig): string[] | null {
  const probe = cfg.userEnvProbe ?? "loginInteractiveShell";
  switch (probe) {
    case "none":
      return null;
    case "loginShell":
      return ["-l"];
    case "interactiveShell":
      return ["-i"];
    case "loginInteractiveShell":
      return ["-l", "-i"];
  }
}

/// The `userEnvProbe` result, per window folder. The spec has the tool run
/// the probe once at attach and apply it to every later process; global
/// state keeps it for the plugin instance after the attach.
function userEnvProbeKey(root: string): string {
  return "user-env-probe:" + root;
}

function readCachedProbedEnv(root: string): Record<string, string> | null {
  const raw = editor.getGlobalState(userEnvProbeKey(root)) as unknown;
  if (raw && typeof raw === "object" && !Array.isArray(raw)) {
    const out: Record<string, string> = {};
    for (const [k, v] of Object.entries(raw as Record<string, unknown>)) {
      if (typeof v === "string") out[k] = v;
    }
    return out;
  }
  return null;
}

function writeCachedProbedEnv(root: string, env: Record<string, string>): void {
  editor.setGlobalState(userEnvProbeKey(root), env as unknown);
}

/// The env the configured probe shell has in `container`, computed once
/// per window folder. Empty when the probe is "none" or fails.
async function getOrComputeProbedEnv(
  window: WindowRef,
  cfg: DevContainerConfig,
  container: Container,
): Promise<Record<string, string>> {
  const cached = readCachedProbedEnv(window.root);
  if (cached !== null) return cached;

  const flags = userEnvProbeFlags(cfg);
  if (flags === null) {
    writeCachedProbedEnv(window.root, {});
    return {};
  }
  // The probe shell gets `remoteEnv` too, so BASH_ENV / ENV / NODE_OPTIONS
  // and the like set there reach the shell's startup files.
  const probe = withEnv(cfg.remoteEnv ?? {}, { program: "bash", args: [...flags, "-c", ENV_DUMP] });
  const result = await container.machine.run(probe.program, probe.args, container.workspace);
  if (result.code !== 0) {
    editor.debug(`devcontainer: userEnvProbe failed: ${result.stderr.trim()}`);
    writeCachedProbedEnv(window.root, {});
    return {};
  }
  const env: Record<string, string> = {};
  for (const [key, value] of parseEnvDump(result.stdout)) {
    env[key] = value;
  }
  writeCachedProbedEnv(window.root, env);
  return env;
}

/// The env of a container lifecycle command, per spec: the probed env with
/// `remoteEnv` over it.
async function effectiveLifecycleEnv(
  window: WindowRef,
  cfg: DevContainerConfig,
  container: Container,
): Promise<Record<string, string>> {
  const probed = await getOrComputeProbedEnv(window, cfg, container);
  return { ...probed, ...(cfg.remoteEnv ?? {}) };
}

/// Probe the just-started container's user-shell env, for the docker
/// authority's spawner to apply to every `docker exec` (the LSP
/// `command_exists` probe and the LSP server included).
///
/// Before the install, because the spawner is built from the payload and an
/// installed authority cannot be amended. `bash` with the configured
/// `userEnvProbe` flags matches what an attached terminal sees, `PATH`
/// additions from `~/.profile` and `~/.bashrc` included.
///
/// The container's authority does not exist yet, so this addresses the
/// container through the host's `docker`. A failed probe gives `[]`: the
/// container's default env, as before this probe existed.
async function captureContainerLoginEnv(
  cfg: DevContainerConfig,
  host: Host,
  up: UpSuccess,
): Promise<Array<[string, string]>> {
  const flags = userEnvProbeFlags(cfg);
  if (flags === null) return [];

  const dockerArgs: string[] = ["exec", "-i"];
  if (up.remoteUser !== null) {
    dockerArgs.push("-u", up.remoteUser);
  }
  dockerArgs.push("-w", up.remoteWorkspaceFolder);
  dockerArgs.push(up.containerId, "bash", ...flags, "-c", ENV_DUMP);

  const probeResult = await host.run({ program: "docker", args: dockerArgs });
  if (probeResult.exit_code !== 0) {
    editor.debug(
      `devcontainer: container userEnvProbe failed exit=${probeResult.exit_code}: ${probeResult.stderr.trim()}`,
    );
    return [];
  }

  // A small allowlist: the whole dump would shadow useful container
  // defaults (`HOSTNAME`, `_`, …) and balloon the `docker exec` arguments.
  const wanted = new Set(["PATH", "HOME", "LANG", "LC_ALL", "SHELL", "USER", "LOGNAME"]);
  const out: Array<[string, string]> = [];
  for (const [key, value] of parseEnvDump(probeResult.stdout)) {
    if (wanted.has(key)) out.push([key, value]);
  }
  return out;
}

function devcontainer_show_features(): void {
  if (!config || !config.features || Object.keys(config.features).length === 0) {
    editor.setStatus(editor.t("status.no_features"));
    return;
  }

  const suggestions: PromptSuggestion[] = Object.entries(config.features).map(([id, opts]) => {
    let desc = "";
    if (typeof opts === "object" && opts !== null) {
      desc = Object.entries(opts as Record<string, unknown>)
        .map(([k, v]) => `${k}=${JSON.stringify(v)}`)
        .join(", ");
    } else if (typeof opts === "string") {
      desc = opts;
    }
    return { id, text: id, description: desc || "(default options)" };
  });

  editor.startPrompt(editor.t("prompt.features"), "devcontainer-features");
  editor.setPromptSuggestions(suggestions);
}
registerHandler("devcontainer_show_features", devcontainer_show_features);

/// Parse `docker port <id>` output into a map from
/// "<container-port>/<proto>" to "<host>:<host-port>".
///
/// Each output line looks like `8080/tcp -> 0.0.0.0:49153`. Malformed
/// lines are skipped — we prefer a partial merge over bailing on
/// unknown formats from future Docker versions.
function parseDockerPortOutput(stdout: string): Record<string, string> {
  const map: Record<string, string> = {};
  for (const rawLine of stdout.split("\n")) {
    const line = rawLine.trim();
    if (!line) continue;
    const arrow = line.indexOf(" -> ");
    if (arrow < 0) continue;
    const left = line.slice(0, arrow).trim();
    const right = line.slice(arrow + 4).trim();
    if (left && right) map[left] = right;
  }
  return map;
}

/// The container's published ports, from `docker port <id>`: a map from
/// "<container-port>/<proto>" to "<host>:<host-port>". Empty for a window
/// with no container, or when `docker` cannot answer (logged).
async function containerPortBindings(window: WindowRef): Promise<Record<string, string>> {
  if (window.containerId === null) return {};
  const host = await openHost(window);
  const res = await hostDocker(host, ["port", window.containerId]);
  if (res === null) {
    editor.debug("devcontainer: no docker CLI on the host; showing configured ports only");
    return {};
  }
  if (res.exit_code !== 0) {
    editor.debug(`devcontainer: docker port exited ${res.exit_code}: ${res.stderr.trim()}`);
    return {};
  }
  return parseDockerPortOutput(res.stdout);
}

async function devcontainer_show_ports(): Promise<void> {
  if (!config || !config.forwardPorts || config.forwardPorts.length === 0) {
    editor.setStatus(editor.t("status.no_ports"));
    return;
  }
  const window = activeWindowRef();
  const cfg = config;
  const forwardPorts = config.forwardPorts;

  // While attached, show which configured ports reached the host.
  const runtime = await containerPortBindings(window);

  const suggestions: PromptSuggestion[] = forwardPorts.map((port) => {
    const attrs = cfg.portsAttributes?.[String(port)];
    const proto = attrs?.protocol ?? "tcp";
    let desc = proto;
    if (attrs?.label) desc += ` · ${attrs.label}`;
    if (attrs?.onAutoForward) desc += ` (${attrs.onAutoForward})`;
    // Runtime bindings are keyed by "<port>/<protocol>" — Docker
    // emits `tcp` / `udp` lowercased. Match protocol defensively.
    const key = `${port}/${proto.toLowerCase()}`;
    const binding = runtime[key];
    if (binding) {
      desc += ` → ${binding}`;
    }
    return { id: `port:${key}`, text: String(port), description: desc };
  })
    // A config can list a port twice; it is one port, shown once.
    .filter((s, i, all) => all.findIndex((o) => o.id === s.id) === i);

  // Surface runtime-only ports (exposed by the container but not
  // listed in forwardPorts) so users see the full picture.
  for (const [key, binding] of Object.entries(runtime)) {
    const slash = key.indexOf("/");
    const portStr = slash >= 0 ? key.slice(0, slash) : key;
    const portNum = Number(portStr);
    const alreadyListed =
      forwardPorts.some((p) => String(p) === portStr) ||
      (!Number.isNaN(portNum) && forwardPorts.some((p) => p === portNum));
    if (alreadyListed) continue;
    suggestions.push({
      id: `runtime:${key}`,
      text: portStr,
      description: `${key} · runtime only → ${binding}`,
    });
  }

  inWindow(window, () => {
    editor.startPrompt(editor.t("prompt.ports"), "devcontainer-ports");
    editor.setPromptSuggestions(suggestions);
  });
}
registerHandler("devcontainer_show_ports", devcontainer_show_ports);

// =============================================================================
// Forwarded Ports Panel (spec §7)
// =============================================================================
//
// Phase A's `devcontainer_show_ports` is a prompt-picker: quick
// lookups for "did this port actually bind?" E-3 extends that with a
// standalone panel so users can see configured + runtime-bound ports
// at a glance rather than scrolling a picker.
//
// Data sources (identical to the picker):
//   - `config.forwardPorts` — declared port forwards
//   - `config.portsAttributes` — optional label / protocol / policy
//   - `docker port <id>` — runtime host binding per (port, proto)
//
// Layout: four columns — Configured | Protocol | Label | Runtime binding —
// followed by any runtime-only ports (container exposed but not in
// `forwardPorts`). Refresh key `r` re-runs `docker port` and rebuilds
// the buffer. Close via `q` / Escape.

let portsPanelBufferId: number | null = null;
let portsPanelSplitId: number | null = null;
let portsPanelOpen = false;

type PortRow = {
  port: string;
  protocol: string;
  label: string;
  binding: string;
  source: "configured" | "runtime";
};

async function gatherForwardedPortRows(
  window: WindowRef,
  cfg: DevContainerConfig,
): Promise<PortRow[]> {
  const runtime = await containerPortBindings(window);

  const rows: PortRow[] = [];
  const configured = cfg.forwardPorts ?? [];
  for (const port of configured) {
    const attrs = cfg.portsAttributes?.[String(port)];
    const protocol = attrs?.protocol ?? "tcp";
    const key = `${port}/${protocol.toLowerCase()}`;
    const binding = runtime[key] ?? "";
    const labelParts: string[] = [];
    if (attrs?.label) labelParts.push(attrs.label);
    if (attrs?.onAutoForward) labelParts.push(`(${attrs.onAutoForward})`);
    rows.push({
      port: String(port),
      protocol,
      label: labelParts.join(" "),
      binding,
      source: "configured",
    });
  }

  // Runtime-only ports: the container exposed them but they aren't in
  // `forwardPorts`. Worth surfacing so users see the full picture.
  for (const [key, binding] of Object.entries(runtime)) {
    const slash = key.indexOf("/");
    const portStr = slash >= 0 ? key.slice(0, slash) : key;
    const proto = slash >= 0 ? key.slice(slash + 1) : "tcp";
    const portNum = Number(portStr);
    const alreadyListed =
      configured.some((p) => String(p) === portStr) ||
      (!Number.isNaN(portNum) && configured.some((p) => p === portNum));
    if (alreadyListed) continue;
    rows.push({
      port: portStr,
      protocol: proto,
      label: "",
      binding,
      source: "runtime",
    });
  }
  return rows;
}

function buildPortsPanelEntries(rows: PortRow[]): TextPropertyEntry[] {
  const entries: TextPropertyEntry[] = [];

  entries.push({
    text: editor.t("ports_panel.header") + "\n",
    properties: { type: "heading" },
  });
  entries.push({ text: "\n", properties: { type: "blank" } });

  if (rows.length === 0) {
    entries.push({
      text: "  " + editor.t("ports_panel.no_ports") + "\n",
      properties: { type: "value" },
    });
    entries.push({ text: "\n", properties: { type: "blank" } });
  } else {
    // Column widths — pick the larger of the header width or the
    // longest value so the header stays aligned even when all rows
    // are shorter than the label.
    const headers = {
      port: editor.t("ports_panel.col_configured"),
      protocol: editor.t("ports_panel.col_protocol"),
      label: editor.t("ports_panel.col_label"),
      binding: editor.t("ports_panel.col_binding"),
    };
    const width = (label: string, values: string[]): number =>
      Math.max(label.length, ...values.map((v) => v.length));
    const portW = width(
      headers.port,
      rows.map((r) => r.port),
    );
    const protoW = width(
      headers.protocol,
      rows.map((r) => r.protocol),
    );
    const labelW = width(
      headers.label,
      rows.map((r) => r.label),
    );
    const bindingW = width(
      headers.binding,
      rows.map((r) => r.binding),
    );
    const pad = (s: string, n: number): string =>
      s + " ".repeat(Math.max(0, n - s.length));

    const headerLine =
      "  " +
      pad(headers.port, portW) +
      "  " +
      pad(headers.protocol, protoW) +
      "  " +
      pad(headers.label, labelW) +
      "  " +
      pad(headers.binding, bindingW);
    entries.push({
      text: headerLine + "\n",
      properties: { type: "heading" },
    });
    const rule =
      "  " +
      "─".repeat(portW) +
      "  " +
      "─".repeat(protoW) +
      "  " +
      "─".repeat(labelW) +
      "  " +
      "─".repeat(bindingW);
    entries.push({
      text: rule + "\n",
      properties: { type: "separator" },
    });

    for (const row of rows) {
      const rendered =
        "  " +
        pad(row.port, portW) +
        "  " +
        pad(row.protocol, protoW) +
        "  " +
        pad(row.label, labelW) +
        "  " +
        pad(row.binding || "—", bindingW);
      entries.push({
        text: rendered + "\n",
        properties: { type: "port-row", source: row.source },
      });
    }
    entries.push({ text: "\n", properties: { type: "blank" } });
  }

  entries.push({
    text: editor.t("ports_panel.footer") + "\n",
    properties: { type: "footer" },
  });

  return entries;
}

async function renderPortsPanel(window: WindowRef, cfg: DevContainerConfig): Promise<void> {
  const rows = await gatherForwardedPortRows(window, cfg);
  const entries = buildPortsPanelEntries(rows);
  inWindow(window, () => {
    if (portsPanelBufferId !== null) editor.setVirtualBufferContent(portsPanelBufferId, entries);
  });
}

async function devcontainer_show_forwarded_ports_panel(): Promise<void> {
  if (!config) {
    editor.setStatus(editor.t("status.no_config"));
    return;
  }

  const window = activeWindowRef();
  const rows = await gatherForwardedPortRows(window, config);
  const entries = buildPortsPanelEntries(rows);
  // Through the shared panel slot (Bug #6 retest), which checks the live
  // split list on each call rather than trusting module state.
  inWindow(window, () => {
    void openVirtualInPanelSlot({
      name: "*Dev Container Ports*",
      mode: "devcontainer-ports",
      entries,
    }).then((result) => {
      if (result === null) return;
      portsPanelOpen = true;
      portsPanelBufferId = result.bufferId;
      portsPanelSplitId = result.splitId;
      editor.setStatus(editor.t("status.ports_panel_opened"));
    });
  });
}
registerHandler(
  "devcontainer_show_forwarded_ports_panel",
  devcontainer_show_forwarded_ports_panel,
);

async function devcontainer_refresh_ports_panel(): Promise<void> {
  if (!portsPanelOpen || !config) return;
  const window = activeWindowRef();
  await renderPortsPanel(window, config);
  setWindowStatus(window, editor.t("status.ports_panel_refreshed"));
}
registerHandler(
  "devcontainer_refresh_ports_panel",
  devcontainer_refresh_ports_panel,
);

function devcontainer_close_ports_panel(): void {
  if (!portsPanelOpen) return;
  if (portsPanelSplitId !== null) {
    editor.closeSplit(portsPanelSplitId);
  }
  if (portsPanelBufferId !== null) {
    editor.closeBuffer(portsPanelBufferId);
  }
  portsPanelOpen = false;
  portsPanelBufferId = null;
  portsPanelSplitId = null;
}
registerHandler(
  "devcontainer_close_ports_panel",
  devcontainer_close_ports_panel,
);

editor.defineMode(
  "devcontainer-ports",
  [
    ["r", "devcontainer_refresh_ports_panel"],
    ["q", "devcontainer_close_ports_panel"],
    ["Escape", "devcontainer_close_ports_panel"],
  ],
  true, // read-only
  false, // allow_text_input
  true, // inherit Normal-context bindings so arrow keys / page nav still work
);

const INSTALL_COMMAND = "npm i -g @devcontainers/cli";

interface ActionPopupResultData {
  popup_id: string;
  action_id: string;
}

function showCliNotFoundPopup(): void {
  editor.showActionPopup({
    id: "devcontainer-cli-help",
    title: editor.t("popup.cli_title"),
    message: editor.t("popup.cli_message"),
    actions: [
      { id: "copy_install", label: "Copy: " + INSTALL_COMMAND },
      { id: "dismiss", label: "Dismiss (ESC)" },
    ],
  });
}



/// Surface a proactive action popup after a failed attach so users
/// don't have to notice the Remote Indicator's red state on their own.
/// Spec §8 calls for "Retry" / "Reopen Locally" on build failure; we
/// also offer "Show Build Logs" (the file is still on disk — see
/// `prepareBuildLogFile`) and a "Dismiss" escape so the user can come
/// back later via the Remote Indicator menu without the popup blocking.
///
/// All four actions map to existing handlers:
///   - Retry → `devcontainer_retry_attach`
///   - Show Build Logs → `devcontainer_show_build_logs`
///   - Reopen Locally → `clearRemoteIndicatorState` (no authority was
///     installed, so nothing to detach; just drop the red override).
///   - Dismiss → no-op; FailedAttach indicator stays so the user can
///     revisit the choice from the Remote Indicator popup.
function showFailedAttachPopup(errText: string): void {
  editor.showActionPopup({
    id: "devcontainer-failed-attach",
    title: editor.t("popup.failed_attach_title"),
    message: editor.t("popup.failed_attach_message", { error: errText }),
    actions: [
      { id: "retry", label: editor.t("popup.failed_attach_action_retry") },
      {
        id: "show_build_logs",
        label: editor.t("popup.failed_attach_action_show_logs"),
      },
      {
        id: "reopen_local",
        label: editor.t("popup.failed_attach_action_reopen_local"),
      },
      { id: "dismiss", label: editor.t("popup.failed_attach_action_dismiss") },
    ],
  });
}

function devcontainer_on_failed_attach_popup(data: ActionPopupResultData): void {
  if (data.popup_id !== "devcontainer-failed-attach") return;
  switch (data.action_id) {
    case "retry":
      void devcontainer_retry_attach();
      break;
    case "show_build_logs":
      void devcontainer_show_build_logs();
      break;
    case "reopen_local":
      // No authority was installed — failed attach never got that far —
      // so there is nothing to detach. Just drop the FailedAttach
      // override so the indicator returns to Local.
      editor.clearRemoteIndicatorState();
      break;
    case "dismiss":
    case "dismissed":
      // Leave the FailedAttach indicator visible so the user can revisit
      // via the Remote Indicator popup later.
      break;
  }
}
registerHandler(
  "devcontainer_on_failed_attach_popup",
  devcontainer_on_failed_attach_popup,
);

/// Convenience wrapper: flip the indicator to FailedAttach, set the
/// rebuild-failed status message, and surface the proactive action
/// popup in one call. Every branch in `runDevcontainerUp` that reaches
/// the failure state routes through here so the popup surfaces
/// consistently regardless of which step failed.
function enterFailedAttach(errText: string): void {
  editor.setStatus(editor.t("status.rebuild_failed", { error: errText }));
  editor.setRemoteIndicatorState({
    kind: "failed_attach",
    error: errText,
  });
  showFailedAttachPopup(errText);
}

// =============================================================================
// Authority lifecycle
// =============================================================================
//
// "Attach" = run `devcontainer up` on the host and install a container
// authority via editor.setAuthority({...}). The authority transition
// restarts the editor so every cached filesystem handle / LSP / PTY
// gets recreated against the new backend. We use spawnHostProcess for
// the CLI call so that a plugin triggering rebuild from inside an
// already-attached session still runs on the host, not inside the
// container that is about to be destroyed.

/// What a successful `devcontainer up` reported. Every field the attach
/// needs is present; `parseDevcontainerUpOutput` is the only way to get one.
interface UpSuccess {
  containerId: string;
  /// The user to exec as; null means the container's own default.
  remoteUser: string | null;
  remoteWorkspaceFolder: ContainerPath;
}

type UpOutcome =
  | { kind: "success"; up: UpSuccess }
  | { kind: "failure"; error: string };

function nonEmptyString(value: unknown): string | null {
  return typeof value === "string" && value.length > 0 ? value : null;
}

/// Read `devcontainer up`'s result: the last JSON line on its stdout.
function parseDevcontainerUpOutput(stdout: string): UpOutcome {
  let json: Record<string, unknown> | null = null;
  const lines = stdout.split("\n");
  for (let i = lines.length - 1; i >= 0 && json === null; i--) {
    const line = lines[i].trim();
    if (!line.startsWith("{")) continue;
    try {
      const value = JSON.parse(line) as unknown;
      if (value && typeof value === "object" && !Array.isArray(value)) {
        json = value as Record<string, unknown>;
      }
    } catch {
      continue;
    }
  }
  if (json === null || json.outcome !== "success") {
    return { kind: "failure", error: editor.t("status.rebuild_parse_failed") };
  }
  const containerId = nonEmptyString(json.containerId);
  if (containerId === null) {
    return { kind: "failure", error: editor.t("status.rebuild_missing_container_id") };
  }
  const remoteWorkspaceFolder = nonEmptyString(json.remoteWorkspaceFolder);
  if (remoteWorkspaceFolder === null) {
    return { kind: "failure", error: editor.t("status.rebuild_missing_workspace_folder") };
  }
  return {
    kind: "success",
    up: {
      containerId,
      remoteUser: nonEmptyString(json.remoteUser),
      remoteWorkspaceFolder: containerPath(remoteWorkspaceFolder),
    },
  };
}

/// The authority for a container `devcontainer up` started, for the window
/// whose folder is `hostRoot`; its terminals' tabs are named for `name`, the
/// config's (`devcontainer.json`'s `name`), else the container's short id.
function buildContainerAuthorityPayload(
  up: UpSuccess,
  baseEnv: Array<[string, string]>,
  hostRoot: HostPath,
  name: string | undefined,
): AuthorityPayload {
  const args: string[] = ["exec", "-it"];
  if (up.remoteUser !== null) {
    args.push("-u", up.remoteUser);
  }
  args.push("-w", up.remoteWorkspaceFolder);
  // Apply the captured userEnvProbe env to the integrated terminal too, so it
  // matches what LSP / runOnTarget get inside the container (issue #2355; see
  // docs/internal/uniform-env-activation-design.md). Mirrors the spawner's
  // `build_docker_exec_prefix`, which already passes these as `-e` flags;
  // without them the terminal would drop into `bash -l` with only whatever the
  // container's default exec env provides. Placed after `-w` and before the
  // container id, matching docker's flag-parsing rules.
  for (const [k, v] of baseEnv) {
    args.push("-e", `${k}=${v}`);
  }
  args.push(up.containerId, "bash", "-l");

  return {
    filesystem: { kind: "local" },
    spawner: {
      kind: "docker-exec",
      container_id: up.containerId,
      user: up.remoteUser,
      workspace: up.remoteWorkspaceFolder,
      env: baseEnv,
    },
    terminal_wrapper: {
      kind: "explicit",
      command: "docker",
      args,
      manages_cwd: true,
    },
    display_label: CONTAINER_LABEL_PREFIX + up.containerId.slice(0, 12),
    // A terminal's tab is named for the dev container: `[name]`, or
    // `[<short id>]` when it has none.
    place_name: name !== undefined && name.trim() !== "" ? name.trim() : up.containerId.slice(0, 12),
    // The host↔container workspace mapping, so LSP URIs carrying a
    // workspace path translate at the boundary: didOpen would otherwise send
    // host paths to the in-container server, and Goto-Definition would come
    // back with container paths the editor opens on the host.
    path_translation: { host_root: hostRoot, remote_root: up.remoteWorkspaceFolder },
  };
}

/// A path on this computer, as its programs take it. Made only by
/// [`hostPath`], which checks that it is absolute here, and
/// [`openedFolder`]: a path Docker reports from its VM
/// (`/run/desktop/mnt/host/...` on Docker Desktop) is never one.
type HostPath = string & { readonly __brand: "HostPath" };

/// A path inside the container: POSIX, absolute.
type ContainerPath = string & { readonly __brand: "ContainerPath" };

function hostPath(path: string): HostPath | null {
  return editor.pathIsAbsolute(path) ? (path as HostPath) : null;
}

/// The window's folder: a path on this computer by the editor's word.
function openedFolder(window: WindowRef): HostPath {
  return window.root as HostPath;
}

/// `path` with its `.`s and empty parts dropped, as a container path.
function containerPath(path: string): ContainerPath {
  return ("/" + posixParts(path).join("/")) as ContainerPath;
}

function posixParts(path: string): string[] {
  return path.split("/").filter((p) => p !== "" && p !== ".");
}

/// `base` with `parts` below it: a path on this computer still.
function hostJoin(base: HostPath, parts: string[]): HostPath {
  return (parts.length === 0 ? base : editor.pathJoin(base, ...parts)) as HostPath;
}

/// One of a container's bind mounts: where it is in the container, and its
/// source as Docker spelled it — the client's, then the daemon's (which
/// need not be a path on this computer).
interface BindMount {
  target: ContainerPath;
  sources: string[];
}

/// The host folder that is `remoteWorkspaceFolder` in the container: what
/// LSP URIs translate between (sinelaw/fresh#3963).
///
/// Docker says, not the config: the container's bind mounts as
/// `docker inspect` reports them cover a `workspaceMount`, a compose file's
/// volumes and the CLI's default alike. The mount whose target holds
/// `remoteWorkspaceFolder` (the deepest, when several do) gives the folder:
/// its source, and the rest of the path below it. A mount of a subfolder
/// (`source=${localWorkspaceFolder}/app,target=/app`) makes the container's
/// `/app` the host's `<root>/app`.
///
/// A mount's source is taken as the client gave it (`HostConfig`) or as the
/// daemon reports it (`Mounts`) — the first that is a path on this computer.
/// With no such mount (a workspace in a volume) or no answer, the opened
/// folder.
async function mountedHostFolder(
  host: Host,
  root: HostPath,
  containerId: string,
  remoteWorkspaceFolder: ContainerPath,
): Promise<HostPath> {
  const res = await host.run({ program: "docker", args: ["inspect", containerId] });
  if (res.exit_code !== 0) {
    editor.debug(`devcontainer: docker inspect exited ${res.exit_code}: ${res.stderr.trim()}`);
    return root;
  }
  const remote = posixParts(remoteWorkspaceFolder);
  let best: { mount: BindMount; below: string[] } | null = null;
  for (const mount of parseBindMounts(res.stdout)) {
    const target = posixParts(mount.target);
    if (target.length > remote.length || !target.every((p, i) => remote[i] === p)) continue;
    if (best !== null && posixParts(best.mount.target).length >= target.length) continue;
    best = { mount, below: remote.slice(target.length) };
  }
  if (best === null) return root;
  for (const source of best.mount.sources) {
    const checked = hostPath(source);
    // As Docker spells it (`<folder>/..` for a mount of the folder's
    // parent): the editor names it as it names files (`setAuthority`).
    if (checked !== null) return hostJoin(checked, best.below);
  }
  return root;
}

/// A container's bind mounts, from `docker inspect <id>`, with each source
/// as the client gave it (`HostConfig.Mounts`, `HostConfig.Binds`), then as
/// the daemon reports it (`Mounts`). Empty for output that is not
/// `docker inspect`'s.
function parseBindMounts(stdout: string): BindMount[] {
  let parsed: unknown;
  try {
    parsed = JSON.parse(stdout);
  } catch {
    return [];
  }
  const c = Array.isArray(parsed) ? parsed[0] : null;
  if (c === null || typeof c !== "object") return [];
  const byTarget = new Map<ContainerPath, string[]>();
  const add = (target: unknown, source: unknown) => {
    if (typeof target !== "string" || typeof source !== "string" || source === "") return;
    const t = containerPath(target);
    const list = byTarget.get(t) ?? [];
    if (!list.includes(source)) list.push(source);
    byTarget.set(t, list);
  };
  const hostConfig = (c as Record<string, unknown>).HostConfig as Record<string, unknown> | undefined;
  for (const m of asArray(hostConfig?.Mounts)) {
    if (m.Type === "bind") add(m.Target, m.Source);
  }
  for (const b of asStringArray(hostConfig?.Binds)) {
    const bind = parseBind(b);
    if (bind !== null) add(bind.target, bind.source);
  }
  for (const m of asArray((c as Record<string, unknown>).Mounts)) {
    if (m.Type === "bind") add(m.Destination, m.Source);
  }
  return [...byTarget].map(([target, sources]) => ({ target, sources }));
}

function asArray(v: unknown): Record<string, unknown>[] {
  return Array.isArray(v) ? v.filter((x) => x !== null && typeof x === "object") : [];
}

function asStringArray(v: unknown): string[] {
  return Array.isArray(v) ? v.filter((x): x is string => typeof x === "string") : [];
}

/// A `HostConfig.Binds` entry, `source:target[:options]`. The target is a
/// path in a Linux container, so it starts at the last `:/`; a Windows
/// source's drive (`C:\...`, `C:/...`) comes before it.
function parseBind(bind: string): { source: string; target: string } | null {
  const at = bind.lastIndexOf(":/");
  if (at <= 0) return null;
  const rest = bind.slice(at + 1);
  const colon = rest.indexOf(":");
  return { source: bind.slice(0, at), target: colon < 0 ? rest : rest.slice(0, colon) };
}

/// Run `initializeCommand` on the host before `devcontainer up`. Per the
/// spec it is the host-side prologue, and the CLI does not run it: Fresh
/// has to. True when it succeeded or there is none; on failure the
/// window's status line says which command failed.
async function runInitializeCommand(
  window: WindowRef,
  cfg: DevContainerConfig,
  host: Host,
): Promise<boolean> {
  const cmd = cfg.initializeCommand;
  if (cmd === undefined) return true;
  setWindowStatus(window, editor.t("status.running", { name: "initializeCommand" }));
  const runs = await runLifecycleCommand(hostRunner(host), cmd);
  if (runs.every((r) => r.result.code === 0)) return true;
  setWindowStatus(window, lifecycleStatus("initializeCommand", runs));
  return false;
}

/// The dev-container CLI to run on `host`, or null when there is none.
/// Probes by running `devcontainer --version` through the same spawn the
/// attach uses, instead of asking `which`: Windows has no `which`, so that
/// probe said "CLI Not Found" there however the CLI was installed (#2201),
/// and even on Unix it answers the wrong question. On Windows the host
/// spawn finds npm's `devcontainer.cmd` and Bun's `devcontainer.exe` by
/// that one name, as a shell would.
async function resolveDevcontainerBin(host: Host): Promise<string | null> {
  const probe = await host.run({ program: "devcontainer", args: ["--version"] });
  return probe.exit_code === 0 ? "devcontainer" : null;
}

/// An attach in progress, for one window. At most one per window
/// (`attaches`); it ends when its authority is installed, or when it fails
/// or is cancelled.
interface AttachSession {
  readonly window: WindowRef;
  readonly cfg: DevContainerConfig;
  /// The running `devcontainer up`, while it runs.
  up: ProcessHandle<SpawnResult> | null;
  /// The finished attach, waiting to be installed: `up` succeeded while
  /// the user was in another window.
  pending: { payload: AuthorityPayload; remoteWorkspaceFolder: string } | null;
  cancelled: boolean;
}

const attaches = new Map<WindowId, AttachSession>();

function failAttach(session: AttachSession, errText: string): void {
  inWindow(session.window, () => enterFailedAttach(errText));
}

function setSessionIndicator(session: AttachSession, label: string): void {
  inWindow(session.window, () =>
    editor.setRemoteIndicatorState({ kind: "connecting", label }),
  );
}

/// Install a finished attach's authority, if its window is the active one
/// and it was not cancelled. Otherwise it waits for the window.
function installAttach(session: AttachSession): void {
  const pending = session.pending;
  if (pending === null) return;
  if (session.cancelled) {
    attaches.delete(session.window.id);
    return;
  }
  if (editor.activeWindow() !== session.window.id) return;
  attaches.delete(session.window.id);
  // The breadcrumb lets the `authority_changed` that follows tell a container
  // that came up from one that did not (surfaced as FailedAttach).
  writeAttachAttempt(session.window.root);
  // For the lifecycle commands run in the container later (`openContainer`).
  writeRemoteWorkspace(session.window.root, pending.remoteWorkspaceFolder);
  editor.setAuthority(pending.payload);
}

/// Attach `window` to its dev container: run `initializeCommand` and
/// `devcontainer up` on the host, then install the container's authority.
async function runDevcontainerUp(
  window: WindowRef,
  cfg: DevContainerConfig,
  extraArgs: string[],
): Promise<void> {
  if (attaches.has(window.id)) {
    setWindowStatus(window, editor.t("status.attach_in_progress"));
    return;
  }
  if (!trusted(window, "devcontainer")) return;
  const session: AttachSession = {
    window,
    cfg,
    up: null,
    pending: null,
    cancelled: false,
  };
  attaches.set(window.id, session);
  try {
    await attach(session, extraArgs);
  } finally {
    // A session with an authority waiting for its window stays until
    // `installAttach` takes it.
    if (session.pending === null && attaches.get(window.id) === session) {
      attaches.delete(window.id);
    }
  }
}

async function attach(session: AttachSession, extraArgs: string[]): Promise<void> {
  const { window, cfg } = session;
  const host = await openHost(window);
  const devcontainerBin = await resolveDevcontainerBin(host);
  if (session.cancelled) return;
  if (devcontainerBin === null) {
    inWindow(window, showCliNotFoundPopup);
    return;
  }

  setSessionIndicator(session, editor.t("indicator.phase_initialize"));
  const initialized = await runInitializeCommand(window, cfg, host);
  if (session.cancelled) return;
  if (!initialized) {
    failAttach(session, editor.t("indicator.error_initialize"));
    return;
  }

  setSessionIndicator(session, editor.t("indicator.phase_build"));
  setWindowStatus(window, editor.t("status.rebuilding"));

  // `devcontainer up`'s stderr (progress and errors) goes to a log file
  // under the workspace; its stdout (the result JSON) comes back here.
  //   - "Show Build Logs" is just `openFile(path)`.
  //   - Auto-revert (2s poll) shows the lines as they arrive.
  //   - Under the workspace, the bind mount keeps it reachable from the
  //     container.
  //   - `.fresh-cache/.gitignore = *` keeps it out of git.
  const logPath = prepareBuildLogFile(window.root);
  if (logPath === null) {
    failAttach(session, editor.t("status.build_log_prepare_failed"));
    return;
  }
  const upArgs = ["up", "--workspace-folder", host.workspace, ...extraArgs];
  // The log starts with the command it is the output of, and the CLI's
  // stderr is appended after it: a text not empty, so a cursor at its end
  // is not also at its start, and follows what the CLI prints
  // (`openBuildLogInSplit`).
  const logHeader = `$ ${["devcontainer", ...upArgs].join(" ")}\n`;
  if (!editor.replaceFile(editor.localPath(logPath), logHeader)) {
    failAttach(session, editor.t("status.build_log_prepare_failed"));
    return;
  }
  rememberLastBuildLogPath(window.root, logPath);
  inWindow(window, () => {
    // Session-restored logs from earlier runs would sit next to this one
    // with nothing to say which is live.
    closeStaleBuildLogBuffers(window, host);
    // In a split below, so the user keeps the buffer they were editing.
    openBuildLogInSplit(logPath);
  });

  switch (host.shell) {
    case "cmd":
      // No `sh` to redirect stderr with (#3876), and not `cmd.exe` either:
      // its copy of the editor's stderr pipe reaches what the CLI leaves
      // running (hooks after `waitFor`), so `up` would not be seen to end
      // until they did. The editor appends the CLI's stderr to the log as
      // it arrives instead.
      session.up = host.run(
        { program: devcontainerBin, args: upArgs },
        withoutVerbatimPrefix(logPath.replace(/\//g, "\\")),
      );
      break;
    case "posix":
      // `sh -c 'exec "$BIN" "$@" 2>> "$LOG"' sh <log> <bin> <args...>`:
      // positional arguments, so the log path, CLI and workspace are never
      // interpolated into the script. On a POSIX host the editor's path is
      // the host's.
      session.up = host.run({
        program: "sh",
        args: [
          "-c",
          'LOG="$1"; BIN="$2"; shift 2; exec "$BIN" "$@" 2>> "$LOG"',
          "sh",
          logPath,
          devcontainerBin,
          ...upArgs,
        ],
      });
      break;
  }
  let result: SpawnResult;
  try {
    result = await session.up;
  } finally {
    session.up = null;
  }
  // `devcontainer_cancel_attach` already put the indicator back to Local;
  // the kill's non-zero exit is not a failure.
  if (session.cancelled) return;

  // Stderr the editor could not write to the log (it could not open the
  // file) comes back here instead.
  if (host.shell === "cmd" && result.stderr.length > 0) {
    editor.replaceFile(editor.localPath(logPath), logHeader + result.stderr);
  }

  if (result.exit_code !== 0) {
    // The last line the CLI wrote to the log (after the header) is its
    // error; the exit code drove the branch, this only words it.
    const logText = editor.readFile(editor.localPath(logPath));
    const printed =
      typeof logText === "string" && logText.startsWith(logHeader)
        ? logText.slice(logHeader.length)
        : null;
    const lastLine = printed === null ? null : extractLastNonEmptyLine(printed);
    failAttach(session, lastLine ?? `exit ${result.exit_code}`);
    return;
  }

  const outcome = parseDevcontainerUpOutput(result.stdout);
  if (outcome.kind === "failure") {
    failAttach(session, outcome.error);
    return;
  }
  const { up } = outcome;

  // The in-container `userEnvProbe` env goes into the payload: the
  // spawner is built from it, so LSP `command_exists` and the server spawn
  // see the binaries the user's shell sees (e.g. `pylsp` installed into
  // `~/.local/bin` by a `postCreateCommand`).
  const baseEnv = await captureContainerLoginEnv(cfg, host, up);
  if (session.cancelled) return;

  const hostRoot = await mountedHostFolder(
    host,
    openedFolder(window),
    up.containerId,
    up.remoteWorkspaceFolder,
  );
  if (session.cancelled) return;

  session.pending = {
    payload: buildContainerAuthorityPayload(up, baseEnv, hostRoot, cfg.name),
    remoteWorkspaceFolder: up.remoteWorkspaceFolder,
  };
  installAttach(session);
}

// Lay out `.fresh-cache/devcontainer-logs/<timestamp>.log` under the
// workspace, on this computer (a host process writes it). Returns the log
// path, or null when the folder cannot be made. The folder carries its own
// `.gitignore = *` so the cache never reaches a commit.
//
// The folder is made with `editor.createDir`, not by spawning `mkdir -p`:
// on Windows `mkdir` is a `cmd.exe` builtin, so spawning it failed with
// "program not found" (#3876). Paths are built with `editor.pathJoin`, not
// `${root}/...`: Windows takes a `/` inside a verbatim `\\?\C:\...` path
// literally.
function prepareBuildLogFile(root: string): string | null {
  const cacheDir = editor.pathJoin(root, ".fresh-cache");
  const logDir = editor.pathJoin(cacheDir, "devcontainer-logs");
  if (!editor.createDir(editor.localPath(logDir))) {
    editor.debug(`devcontainer: creating ${logDir} failed`);
    return null;
  }
  // `writeFile` only creates, so an existing `.gitignore` stays. A failure
  // costs only `.fresh-cache/` showing in `git status`.
  editor.writeFile(editor.localPath(editor.pathJoin(cacheDir, ".gitignore")), "*\n");
  // `toISOString()` → "2026-04-21T12:34:56.789Z"; drop the ms and Z, and
  // the separators some file systems refuse.
  const ts = new Date()
    .toISOString()
    .replace(/\.\d+Z$/, "")
    .replace(/:/g, "-")
    .replace("T", "_");
  return editor.pathJoin(logDir, `build-${ts}.log`);
}

function lastBuildLogKey(root: string): string {
  return "last-build-log:" + root;
}

/// Open the build log file in a horizontal split below the current
/// pane, leaving whatever the user was editing in the top split. Used
/// both during the live build (so users see progress without losing
/// their working buffer) and from `devcontainer_show_build_logs` so
/// the post-attach access path doesn't replace the user's file
/// either.
///
/// Dedupe uses `BufferInfo.splits` from `listBuffers()` — if the log
/// is already visible in some split, focus that split. Otherwise
/// split + openFile. Reading the current snapshot each call (rather
/// than tracking split ids in module state) means the dedupe
/// survives the post-attach editor restart: after setAuthority
/// rebuilds the editor and workspace restore brings the log buffer
/// back, the first `Show Build Logs` finds the restored split and
/// focuses it instead of stacking a new one on top.
/// Resolve the split id to drop a panel into. If we have a
/// previously-claimed panel split that's still alive, reuse it.
/// Otherwise grab the currently focused split — never spawn a
/// new one. Returns the chosen split id.
function resolvePanelSplit(): number {
  if (panelSplitId !== null) {
    const stillAlive = editor.listSplits().some((s) => s.splitId === panelSplitId);
    if (stillAlive) return panelSplitId;
    panelSplitId = null;
  }
  const active = editor.getActiveSplitId();
  panelSplitId = active;
  return active;
}

/// Per-name registry of panel buffers. Keyed by the
/// `*Dev Container*` / `*Dev Container Logs*` etc. names so
/// re-running a Show command refreshes its own buffer in place
/// without destroying the other Show commands' buffers. Lives
/// in module state — resets on plugin reload, which is fine
/// since buffer ids change across editor restarts anyway and
/// the next Show * invocation will (re)create as needed.
const namedPanelBuffers = new Map<string, number>();

/// Drop a virtual buffer into the shared panel slot.
///
/// Per-name dedupe: re-running the same Show command refreshes
/// the existing same-name buffer in place (`setVirtualBufferContent`)
/// rather than creating a new one. Different Show commands keep
/// their own buffers — `Show Container Logs` no longer wipes out
/// `Show Container Info`'s buffer, so the user can switch back to
/// it via the tab bar / buffer list.
///
/// Returns the new buffer id, or null if the runtime call failed.
async function openVirtualInPanelSlot(opts: {
  name: string;
  mode: string;
  entries: TextPropertyEntry[];
  readOnly?: boolean;
  showLineNumbers?: boolean;
  showCursors?: boolean;
  editingDisabled?: boolean;
  lineWrap?: boolean;
}): Promise<{ bufferId: number; splitId: number } | null> {
  const splitId = resolvePanelSplit();
  const liveBuffers = editor.listBuffers();

  // If we already have a same-name buffer (and it's still alive),
  // refresh its contents and surface it in the panel split rather
  // than minting a duplicate. This is the per-command-buffer fix:
  // running `Show Container Logs` twice updates one buffer instead
  // of stacking two; running it then `Show Container Info` keeps
  // both alive.
  const existingId = namedPanelBuffers.get(opts.name);
  if (existingId !== undefined) {
    const existing = liveBuffers.find((b) => b.id === existingId);
    if (existing) {
      editor.setVirtualBufferContent(
        existing.id,
        opts.entries as unknown as Record<string, unknown>[],
      );
      editor.focusSplit(splitId);
      editor.showBuffer(existing.id);
      panelBufferIds.add(existing.id);
      return { bufferId: existing.id, splitId };
    }
    namedPanelBuffers.delete(opts.name);
  }

  const result = await editor.createVirtualBufferInExistingSplit({
    name: opts.name,
    splitId,
    mode: opts.mode,
    readOnly: opts.readOnly ?? true,
    showLineNumbers: opts.showLineNumbers ?? false,
    showCursors: opts.showCursors ?? true,
    editingDisabled: opts.editingDisabled ?? true,
    lineWrap: opts.lineWrap ?? false,
    entries: opts.entries,
  });
  if (result === null) return null;
  panelBufferIds.add(result.bufferId);
  namedPanelBuffers.set(opts.name, result.bufferId);
  return { bufferId: result.bufferId, splitId };
}

/// File-backed equivalent for build-log files: focuses the
/// panel-slot split and opens the file there. `openFile` is
/// idempotent by path, so re-running `Show Build Logs` for the
/// same file just brings the existing buffer to the front; we
/// don't need our own dedupe layer.
///
/// We also turn line-wrap off — build logs are wide structured
/// output (docker buildx, lifecycle stdout) that's much more
/// readable scrolled horizontally than soft-wrapped at column 80.
function openFileInPanelSlot(path: string): void {
  const splitId = resolvePanelSplit();
  editor.focusSplit(splitId);
  editor.openFile(path, null, null);
  // After the file is open, find its buffer id and disable
  // line wrap. The new-buffer case sets this on first open;
  // subsequent invocations are no-ops.
  const opened = editor.listBuffers().find((b) => b.path === path);
  if (opened) {
    editor.setLineWrap(opened.id, null, false);
    panelBufferIds.add(opened.id);
  }
}

/// Open a build log in the panel slot, its cursor at its end as it is when
/// it opens: a view at the end of a file that grows on disk follows it
/// (`CursorsBeforeReread::after`), so the newest line the CLI printed stays
/// in sight until the user moves off the end. The end whatever the CLI has
/// printed by then: an attach started from a window in the background opens
/// it only once the user comes back (`inWindow`).
function openBuildLogInSplit(path: string): void {
  openFileInPanelSlot(path);
  // After the open, in order: the log is the active buffer.
  editor.executeAction("move_document_end");
}

/// Close the window's open build-log buffers before an attach opens its
/// own. A session-restored log from an earlier run would otherwise sit next
/// to the live one with nothing to say which is which.
///
/// Any buffer under `<root>/.fresh-cache/devcontainer-logs/` is a build log:
/// the folder is the plugin's (see `prepareBuildLogFile`).
function closeStaleBuildLogBuffers(window: WindowRef, host: Host): void {
  const dir = editor.pathJoin(window.root, ".fresh-cache", "devcontainer-logs");
  for (const b of editor.listBuffers(window.id)) {
    if (b.path && hostPathIsUnder(host, b.path, dir)) {
      editor.closeBuffer(b.id);
    }
  }
}

function rememberLastBuildLogPath(root: string, path: string): void {
  editor.setGlobalState(lastBuildLogKey(root), path);
}

function readLastBuildLogPath(root: string): string | null {
  const raw = editor.getGlobalState(lastBuildLogKey(root)) as unknown;
  return typeof raw === "string" && raw.length > 0 ? raw : null;
}

function extractLastNonEmptyLine(text: string): string | null {
  const lines = text.split("\n");
  for (let i = lines.length - 1; i >= 0; i--) {
    const t = lines[i].trim();
    if (t.length > 0) return t;
  }
  return null;
}

async function devcontainer_attach(): Promise<void> {
  if (!config) {
    editor.setStatus(editor.t("status.no_config"));
    return;
  }
  await runDevcontainerUp(activeWindowRef(), config, []);
}
registerHandler("devcontainer_attach", devcontainer_attach);

async function devcontainer_rebuild(): Promise<void> {
  if (!config) {
    editor.setStatus(editor.t("status.no_config"));
    return;
  }
  await runDevcontainerUp(activeWindowRef(), config, ["--remove-existing-container"]);
}
registerHandler("devcontainer_rebuild", devcontainer_rebuild);

/// Rebuild with nothing from Docker's build cache, and the base image
/// pulled again: a plain rebuild reuses cached layers, so a `RUN` that
/// downloads something, or a moved tag such as `:latest`, keeps what the
/// first build got.
async function devcontainer_rebuild_no_cache(): Promise<void> {
  if (!config) {
    editor.setStatus(editor.t("status.no_config"));
    return;
  }
  await runDevcontainerUp(activeWindowRef(), config, [
    "--remove-existing-container",
    "--build-no-cache",
  ]);
}
registerHandler("devcontainer_rebuild_no_cache", devcontainer_rebuild_no_cache);

/// Retry a failed attach: what the FailedAttach popup's Retry and the
/// Remote Indicator run.
async function devcontainer_retry_attach(): Promise<void> {
  // Drop the FailedAttach state first, so the indicator shows the new
  // attempt from its start.
  editor.clearRemoteIndicatorState();
  await devcontainer_attach();
}
registerHandler("devcontainer_retry_attach", devcontainer_retry_attach);

async function devcontainer_detach(): Promise<void> {
  const window = activeWindowRef();
  // `shutdownAction` first: the container is addressed through the host's
  // `docker`, by the id the window's authority names.
  if (window.containerId !== null && config) {
    await stopContainerIfShutdownActionRequires(window, window.containerId, config);
  }
  inWindow(window, () => editor.clearAuthority());
}
registerHandler("devcontainer_detach", devcontainer_detach);

/// The configured `shutdownAction`, or the spec's default for the kind of
/// config: `stopCompose` for Docker Compose, `stopContainer` otherwise.
function shutdownAction(cfg: DevContainerConfig): string {
  if (cfg.shutdownAction !== undefined) return cfg.shutdownAction;
  return cfg.dockerComposeFile !== undefined ? "stopCompose" : "stopContainer";
}

/// `docker stop <id>` on the host when `shutdownAction` is `stopContainer`.
/// `none` and `stopCompose` (Compose's own teardown, which the plugin does
/// not drive) do nothing. A failure is logged and does not block the
/// detach: keeping the user in a container because `docker stop` failed
/// would be worse than leaving it running.
async function stopContainerIfShutdownActionRequires(
  window: WindowRef,
  containerId: string,
  cfg: DevContainerConfig,
): Promise<void> {
  if (shutdownAction(cfg) !== "stopContainer") return;
  const host = await openHost(window);
  const result = await hostDocker(host, ["stop", containerId]);
  if (result === null) {
    editor.debug("devcontainer: no docker CLI on the host; skipping shutdownAction=stopContainer");
  } else if (result.exit_code !== 0) {
    editor.debug(
      `devcontainer: docker stop ${containerId} exited ${result.exit_code}: ${result.stderr.trim()}`,
    );
  }
}

/// Cancel this window's attach. Cancelling is the user going back to
/// Local, not a failure: the indicator returns to Local at once.
async function devcontainer_cancel_attach(): Promise<void> {
  const session = attaches.get(editor.activeWindow());
  if (!session || session.cancelled) {
    editor.setStatus(editor.t("status.cancel_nothing_in_flight"));
    return;
  }
  // Flag first, so the attach sees it when the killed `up` returns and
  // does not paint FailedAttach over Local. The window is free again at
  // once rather than when `up` returns. The kill stops `up` with what it
  // started (on Windows `cmd.exe`, npm's `devcontainer.cmd` and the Node
  // process under them), so a later attach does not race a build still
  // running from this one.
  session.cancelled = true;
  attaches.delete(session.window.id);
  editor.setRemoteIndicatorState({ kind: "local" });
  editor.setStatus(editor.t("status.attach_cancelled"));
  if (session.up !== null) void session.up.kill();
}
registerHandler("devcontainer_cancel_attach", devcontainer_cancel_attach);

/// Open the build log of this folder's last `devcontainer up`. Remembered
/// across restarts, so it works while the build runs (auto-revert shows new
/// lines) and after it failed or attached.
async function devcontainer_show_build_logs(): Promise<void> {
  const path = readLastBuildLogPath(editor.getCwd());
  if (path === null) {
    editor.setStatus(editor.t("status.no_build_log"));
    return;
  }
  // A missing file reads back as `undefined`, not `null`.
  if (typeof editor.readFile(editor.localPath(path)) !== "string") {
    editor.setStatus(editor.t("status.build_log_missing"));
    return;
  }
  openBuildLogInSplit(path);
}
registerHandler("devcontainer_show_build_logs", devcontainer_show_build_logs);

/// Show the last 1000 lines of the attached container's output
/// (`docker logs`), as a snapshot in the panel slot.
///
/// Through the host's `docker`, so it works while the container is
/// restarting or has no shell. The container id is the one the window's
/// authority label names.
async function devcontainer_show_logs(): Promise<void> {
  const window = activeWindowRef();
  if (window.containerId === null) {
    editor.setStatus(editor.t("status.logs_require_container"));
    return;
  }
  editor.setStatus(editor.t("status.logs_loading"));
  const host = await openHost(window);
  const res = await hostDocker(host, ["logs", "--tail", "1000", window.containerId]);
  if (res === null) {
    setWindowStatus(window, editor.t("status.logs_docker_missing"));
    return;
  }

  // `docker logs` gives the container's stdout on stdout and its stderr on
  // stderr; keep them apart with a marker.
  const parts: string[] = [];
  if (res.stdout.length > 0) parts.push(res.stdout);
  if (res.stderr.length > 0) parts.push("--- stderr ---\n" + res.stderr);
  const merged = parts.length > 0 ? parts.join("\n") : editor.t("status.logs_empty");

  inWindow(window, () => {
    void openVirtualInPanelSlot({
      name: "*Dev Container Logs*",
      mode: "devcontainer-info",
      entries: [{ text: merged, properties: { type: "log" } }],
    }).then((result) => {
      if (result !== null) editor.setStatus(editor.t("status.logs_shown"));
    });
  });
}
registerHandler("devcontainer_show_logs", devcontainer_show_logs);

// =============================================================================
// Scaffold
// =============================================================================

/// Write a minimal `.devcontainer/devcontainer.json` when the workspace
/// doesn't have one yet, and open it for editing. The template is
/// deliberately conservative — the user picks an image and tweaks
/// lifecycle hooks from there. Matches the spec's "Configure Dev
/// Container" entry for the Local branch of the Remote Indicator
/// popup.
function devcontainer_scaffold_config(): void {
  const cwd = editor.getCwd();
  const dcDir = editor.pathJoin(cwd, ".devcontainer");
  const configFile = editor.pathJoin(dcDir, "devcontainer.json");

  // Respect an existing config — always a safer default than
  // overwriting. The user can call `devcontainer_open_config` if they
  // just meant to edit it.
  if (editor.fileExists(editor.authorityPath(configFile))) {
    editor.setStatus(editor.t("status.scaffold_already_exists"));
    editor.openFile(configFile, null, null);
    return;
  }

  if (!editor.createDir(editor.authorityPath(dcDir))) {
    editor.setStatus(editor.t("status.scaffold_failed"));
    return;
  }

  // Split on both separators: a Windows cwd uses `\` (#3876).
  const workspaceName = cwd.split(/[\\/]/).filter(Boolean).pop() ?? "workspace";
  const template =
    JSON.stringify(
      {
        name: workspaceName,
        image: "mcr.microsoft.com/devcontainers/base:ubuntu",
      },
      null,
      2,
    ) + "\n";

  if (!editor.writeFile(editor.authorityPath(configFile), template)) {
    editor.setStatus(editor.t("status.scaffold_failed"));
    return;
  }

  // Refresh the in-memory config so a subsequent "Reopen in Container"
  // uses the new file without requiring a plugin reload.
  try {
    config = editor.parseJsonc(template) as DevContainerConfig;
    configPath = configFile;
    registerCommands();
  } catch (e) {
    editor.debug("devcontainer: scaffold parse failed: " + String(e));
  }

  editor.setStatus(editor.t("status.scaffold_created"));
  editor.openFile(configFile, null, null);
}
registerHandler("devcontainer_scaffold_config", devcontainer_scaffold_config);

// =============================================================================
// One-shot attach prompt
// =============================================================================
//
// When the plugin loads and a devcontainer.json is found, check whether
// we've already asked the user about this workspace. If not, surface a
// one-shot "attach?" popup. The answer is remembered per-workspace via
// plugin global state (keyed by cwd) so reopening the same project
// doesn't re-prompt every time.

type AttachDecision = "attached" | "dismissed";

function attachDecisionKey(root: string): string {
  return "attach:" + root;
}

function readAttachDecision(root: string): AttachDecision | null {
  const raw = editor.getGlobalState(attachDecisionKey(root)) as unknown;
  if (raw === "attached" || raw === "dismissed") return raw;
  return null;
}

function writeAttachDecision(root: string, value: AttachDecision): void {
  editor.setGlobalState(attachDecisionKey(root), value);
}


/// Breadcrumb written before `editor.setAuthority(payload)`. If it is still
/// here with no container authority installed, core failed to construct the
/// authority (rare: a rejected AuthorityPayload), and `settleAttachAttempt`
/// surfaces that as FailedAttach rather than a silent fall back to Local.
///
/// The key carries the epoch-ms timestamp of the attempt so stale
/// entries from long-dormant sessions don't bleed into a fresh
/// attach years later.
function attachAttemptKey(root: string): string {
  return "attach-attempt:" + root;
}

function writeAttachAttempt(root: string): void {
  editor.setGlobalState(attachAttemptKey(root), String(Date.now()));
}

function clearAttachAttempt(root: string): void {
  editor.setGlobalState(attachAttemptKey(root), null);
}

function readAttachAttemptMs(root: string): number | null {
  const raw = editor.getGlobalState(attachAttemptKey(root)) as unknown;
  if (typeof raw === "string") {
    const n = Number(raw);
    return Number.isFinite(n) ? n : null;
  }
  return null;
}

/// Settle an outstanding attach attempt, and say whether it surfaced a failure.
/// Called from `authority_changed`, and from init for a relaunch mid-attach or
/// a container that failed before any authority changed. Idempotent: the
/// breadcrumb is cleared either way, so the second caller finds nothing to do.
function settleAttachAttempt(window: WindowRef): boolean {
  const attemptMs = readAttachAttemptMs(window.root);
  if (attemptMs === null) return false;
  clearAttachAttempt(window.root);

  // Stale breadcrumbs (> 30 min) are dropped.
  const MAX_AGE_MS = 30 * 60 * 1000;
  if (Date.now() - attemptMs > MAX_AGE_MS) return false;
  if (window.containerId !== null) {
    // The container's authority came up.
    editor.clearRemoteIndicatorState();
    return false;
  }
  // No container landed. Surface it with the same popup as an in-flight failure.
  enterFailedAttach(editor.t("indicator.error_restart_recovery"));
  return true;
}

function showAttachPrompt(): void {
  editor.showActionPopup({
    id: "devcontainer-attach",
    title: editor.t("popup.attach_title"),
    message: editor.t("popup.attach_message", {
      name: config?.name ?? "unnamed",
    }),
    actions: [
      { id: "attach", label: editor.t("popup.attach_action_attach") },
      { id: "dismiss_once", label: editor.t("popup.attach_action_dismiss_once") },
      { id: "dismiss_always", label: editor.t("popup.attach_action_dismiss_always") },
    ],
  });
}

function devcontainer_on_attach_popup(data: ActionPopupResultData): void {
  if (data.popup_id !== "devcontainer-attach") return;
  const root = editor.getCwd();
  if (data.action_id === "attach") {
    writeAttachDecision(root, "attached");
    // Fire and forget: runDevcontainerUp's setAuthority call restarts
    // the editor, so nothing after this runs anyway.
    void devcontainer_attach();
  } else if (data.action_id === "dismiss_always") {
    // Persistent ignore: write to plugin global state so the next
    // editor restart in this workspace finds the breadcrumb and
    // skips the popup entirely.
    writeAttachDecision(root, "dismissed");
  } else {
    // `dismiss_once` (or the legacy `dismiss` id from older
    // popups whose state is replayed mid-session): nothing to record.
    // The prompt is offered once per folder per session
    // (`attachOfferedIn`), so the next editor restart re-asks.
  }
}
registerHandler("devcontainer_on_attach_popup", devcontainer_on_attach_popup);

// =============================================================================
// Event Handlers
// =============================================================================

editor.on("prompt_confirmed", async (data) => {
  if (data.prompt_type !== "devcontainer-lifecycle") return;
  const hook = parseLifecycleHook(data.input);
  if (!config || hook === null) return;
  const cmd = config[hook];
  if (cmd === undefined) return;
  await runLifecycleHook(activeWindowRef(), config, hook, cmd);
});
editor.on("action_popup_result", (data) => {
  if (data.popup_id === "devcontainer-cli-help") {
    switch (data.action_id) {
      case "copy_install":
        editor.setClipboard(INSTALL_COMMAND);
        editor.setStatus(editor.t("status.copied_install", { cmd: INSTALL_COMMAND }));
        break;
      case "dismiss":
      case "dismissed":
        break;
    }
    return;
  }
  if (data.popup_id === "devcontainer-attach") {
    devcontainer_on_attach_popup(data);
    return;
  }
  if (data.popup_id === "devcontainer-failed-attach") {
    devcontainer_on_failed_attach_popup(data);
  }
});
editor.on("authority_changed", () => {
  // A window switch fires this before `active_window_changed`, so the
  // config may still be the previous window's: load this one's first.
  followActiveWindowFolder();
  // A folder without a usable config keeps what `setUpForCwd` gave it:
  // nothing, or the recovery commands for a broken config.
  if (config) registerCommands();
  const window = activeWindowRef();
  // Attaching does not restart the editor, so this is where an attach's
  // outcome is learned.
  settleAttachAttempt(window);
  if (window.containerId !== null && config) {
    void runAutoForwardSweep(window, config);
  } else {
    notifiedPorts.delete(window.id);
  }
});

/// Re-register state-gated commands when the authority transitions
/// (local ↔ container). Attaching does not reload the plugin, so without this
/// we'd still have `Attach` / `Cancel Startup` in the
/// palette and `Detach` / `Show Logs` missing.
///
/// Also runs the auto-forward port-detection sweep when entering
/// container mode — Bug #4 (L171). Detecting an entry from
/// `forwardPorts` that's actually bound (host-side) and emitting
/// the spec'd `onAutoForward: notify` toast.


/// Per window, the `port/protocol` keys the `onAutoForward: notify` toast
/// already fired for in its current attach. Cleared on detach so a
/// re-attach notifies again.
const notifiedPorts = new Map<WindowId, Set<string>>();

/// Bug #4 (L171): emit the spec'd `onAutoForward: notify` toast
/// for ports that are both declared in `forwardPorts` AND
/// actually bound on the host (visible in `docker port <id>`).
///
/// Scoped fix: only the notification half of the spec. Actually
/// publishing ports that aren't already mapped is a separate
/// effort — it requires either a host-side userspace forwarder
/// (the VS Code approach) or `appPort`/runArgs glue when starting
/// the container, both of which are larger than this commit.
async function runAutoForwardSweep(window: WindowRef, cfg: DevContainerConfig): Promise<void> {
  if (!cfg.forwardPorts || cfg.forwardPorts.length === 0) return;
  const rows = await gatherForwardedPortRows(window, cfg);
  let notified = notifiedPorts.get(window.id);
  if (!notified) {
    notified = new Set<string>();
    notifiedPorts.set(window.id, notified);
  }
  for (const row of rows) {
    if (row.source !== "configured") continue;
    if (!row.binding) continue;
    const attrs = cfg.portsAttributes?.[row.port];
    if (attrs?.onAutoForward !== "notify") continue;
    const key = `${row.port}/${row.protocol.toLowerCase()}`;
    if (notified.has(key)) continue;
    notified.add(key);
    const labelSuffix = attrs.label ? ` (${attrs.label})` : "";
    setWindowStatus(
      window,
      editor.t("status.port_forwarded", {
        port: row.port,
        label: labelSuffix,
      }),
    );
  }
}

// =============================================================================
// Command Registration
// =============================================================================

/// State-gated commands that get re-evaluated on every authority
/// transition. Listed in one place so `registerCommands` and the
/// `authority_changed` cleanup path stay in sync.
///
/// `show_forwarded_ports_panel` stays available in BOTH modes —
/// the panel renders configured `forwardPorts` even when no
/// container is up, which is useful for previewing a config
/// (and one of the tests exercises that exact "configured only"
/// branch).
const ATTACHED_ONLY_COMMANDS = ["%cmd.detach", "%cmd.show_logs"];
const DETACHED_ONLY_COMMANDS = ["%cmd.attach", "%cmd.cancel_attach"];

/// Bug #3 (L170): when `devcontainer.json` exists but fails to
/// parse, register *only* a tiny recovery set so the user has an
/// in-editor path to fix the JSON. Without this, the plugin's
/// init path used to register zero commands and the user lost
/// the entire `Dev Container:` family until restarting the
/// editor.
function registerRecoveryCommands(): void {
  // Drop full-mode entries in case we're transitioning from a
  // working config to a broken one (rebuild → restart → reparse
  // fails). `unregisterCommand` is a no-op when the name isn't
  // registered.
  for (const name of ATTACHED_ONLY_COMMANDS) editor.unregisterCommand(name);
  for (const name of DETACHED_ONLY_COMMANDS) editor.unregisterCommand(name);
  for (const name of [
    "%cmd.show_info",
    "%cmd.show_features",
    "%cmd.show_ports",
    "%cmd.rebuild",
    "%cmd.rebuild_no_cache",
    "%cmd.run_lifecycle",
  ]) {
    editor.unregisterCommand(name);
  }
  // `Open Config` is the recovery escape hatch — we set
  // `configPath` even on parse failure so this opens the broken
  // file in the editor for the user to repair.
  editor.registerCommand(
    "%cmd.open_config",
    "%cmd.open_config_desc",
    "devcontainer_open_config",
    null,
  );
  // `Show Build Logs` stays available so the user can read the
  // last rebuild output (likely shows the validation error from
  // the CLI / docker layer too).
  editor.registerCommand(
    "%cmd.show_build_logs",
    "%cmd.show_build_logs_desc",
    "devcontainer_show_build_logs",
    null,
  );
}

function registerCommands(): void {
  // Commands that are state-relevant in BOTH local and container
  // modes (`Show Info`, `Open Config`, etc.) get registered
  // unconditionally. Commands that are only meaningful in one
  // mode are gated below — `attach` / `cancel_attach` only when
  // not already attached, `detach` / `show_forwarded_ports_panel` /
  // `show_logs` only when attached. `authority_changed` runs this on every
  // transition; attaching does not reload the plugin.
  const attached = activeWindowRef().containerId !== null;
  // Drop any stale state-gated registrations from the previous
  // mode before re-registering. `editor.unregisterCommand` is a
  // no-op when the name isn't registered, so this is safe to call
  // even on first init.
  for (const name of ATTACHED_ONLY_COMMANDS) editor.unregisterCommand(name);
  for (const name of DETACHED_ONLY_COMMANDS) editor.unregisterCommand(name);
  editor.registerCommand(
    "%cmd.show_info",
    "%cmd.show_info_desc",
    "devcontainer_show_info",
    null,
  );
  editor.registerCommand(
    "%cmd.open_config",
    "%cmd.open_config_desc",
    "devcontainer_open_config",
    null,
  );
  editor.registerCommand(
    "%cmd.show_features",
    "%cmd.show_features_desc",
    "devcontainer_show_features",
    null,
  );
  editor.registerCommand(
    "%cmd.show_ports",
    "%cmd.show_ports_desc",
    "devcontainer_show_ports",
    null,
  );
  editor.registerCommand(
    "%cmd.rebuild",
    "%cmd.rebuild_desc",
    "devcontainer_rebuild",
    null,
  );
  editor.registerCommand(
    "%cmd.rebuild_no_cache",
    "%cmd.rebuild_no_cache_desc",
    "devcontainer_rebuild_no_cache",
    null,
  );
  editor.registerCommand(
    "%cmd.show_build_logs",
    "%cmd.show_build_logs_desc",
    "devcontainer_show_build_logs",
    null,
  );
  // `run_lifecycle` works in both modes — `initializeCommand` is
  // host-side per spec, the rest are container-side. The picker
  // itself filters which entries are runnable.
  editor.registerCommand(
    "%cmd.run_lifecycle",
    "%cmd.run_lifecycle_desc",
    "devcontainer_run_lifecycle",
    null,
  );
  // `show_forwarded_ports_panel` works in both modes too — the
  // panel renders configured `forwardPorts` even with no
  // container up. (The "configured only" branch is what the
  // panel's regression test exercises.)
  editor.registerCommand(
    "%cmd.show_forwarded_ports_panel",
    "%cmd.show_forwarded_ports_panel_desc",
    "devcontainer_show_forwarded_ports_panel",
    null,
  );
  if (attached) {
    editor.registerCommand(
      "%cmd.detach",
      "%cmd.detach_desc",
      "devcontainer_detach",
      null,
    );
    editor.registerCommand(
      "%cmd.show_logs",
      "%cmd.show_logs_desc",
      "devcontainer_show_logs",
      null,
    );
  } else {
    editor.registerCommand(
      "%cmd.attach",
      "%cmd.attach_desc",
      "devcontainer_attach",
      null,
    );
    editor.registerCommand(
      "%cmd.cancel_attach",
      "%cmd.cancel_attach_desc",
      "devcontainer_cancel_attach",
      null,
    );
  }
}

// =============================================================================
// Initialization
// =============================================================================

// The scaffold command is the only palette entry that makes sense
// without a detected config — it's how the user creates one. Register
// unconditionally so "Dev Container: Create Config" is reachable from
// a cold workspace.
editor.registerCommand(
  "%cmd.scaffold_config",
  "%cmd.scaffold_config_desc",
  "devcontainer_scaffold_config",
  null,
);

/// Every command that needs a detected (or broken) config. Dropped when
/// the active folder changes, before the new folder's set is registered.
function unregisterConfigCommands(): void {
  for (const name of ATTACHED_ONLY_COMMANDS) editor.unregisterCommand(name);
  for (const name of DETACHED_ONLY_COMMANDS) editor.unregisterCommand(name);
  for (const name of [
    "%cmd.show_info",
    "%cmd.open_config",
    "%cmd.show_features",
    "%cmd.show_ports",
    "%cmd.rebuild",
    "%cmd.rebuild_no_cache",
    "%cmd.show_build_logs",
    "%cmd.run_lifecycle",
    "%cmd.show_forwarded_ports_panel",
  ]) {
    editor.unregisterCommand(name);
  }
}

/// Detect the config of the folder the editor is showing and register the
/// matching commands. Returns whether a usable config was found.
function setUpForCwd(): boolean {
  if (findConfig()) {
    registerCommands();

    const name = config!.name ?? "unnamed";
    const image = getImageSummary();
    const featureCount = config!.features ? Object.keys(config!.features).length : 0;
    const portCount = config!.forwardPorts?.length ?? 0;

    editor.setStatus(
      editor.t("status.detected", {
        name,
        image,
        features: String(featureCount),
        ports: String(portCount),
      }),
    );

    editor.debug("Dev Container plugin initialized: " + name);
    return true;
  }
  // Bug #2 + #3: a `devcontainer.json` that exists but fails to
  // parse used to fail silently AND drop every `Dev Container:`
  // command from the palette, leaving no in-editor recovery path
  // (the user had to restart the editor). Now: surface the parse
  // error in the status bar AND register a small recovery set
  // (Open Config + Show Build Logs) so the user can navigate to
  // the broken file and fix it.
  if (lastParseError) {
    showParseErrorIfAny();
    registerRecoveryCommands();
  } else {
    editor.debug("Dev Container plugin: no devcontainer.json found");
  }
  return false;
}

/// The folder `config` was detected for.
let detectedCwd = editor.getCwd();

/// Folders the attach prompt was already offered in during this editor
/// session, so switching back and forth between workspaces doesn't re-ask.
const attachOfferedIn = new Set<string>();

// Decide whether to surface the attach prompt once the editor is there
// (`plugins_loaded`): the plugin's top-level body runs while it is still
// being constructed.
function devcontainer_maybe_show_attach_prompt(): void {
  if (!config) return;
  const window = activeWindowRef();
  const authorityLabel = editor.getAuthorityLabel();
  const alreadyAttached = authorityLabel.length > 0;

  // Surface a failed attach if `authority_changed` did not get to it first.
  if (settleAttachAttempt(window)) {
    // Not the attach prompt too; a second popup would bury the failure.
    return;
  }

  if (alreadyAttached) {
    editor.debug(
      "Dev Container plugin: authority '" + authorityLabel + "' already installed, skipping attach prompt",
    );
    return;
  }
  // Persistent dismissal (`Ignore (always in this directory)`)
  // OR a successful prior attach — both are recorded in plugin
  // global state and survive editor restarts. Skip the popup.
  const previousDecision = readAttachDecision(window.root);
  if (previousDecision !== null) return;
  // Offered once per folder per editor session: `Ignore (once)` and a
  // popup closed unanswered are not asked again until the next restart
  // (or plugin reload), and switching back to this folder doesn't re-ask.
  if (attachOfferedIn.has(window.root)) return;
  attachOfferedIn.add(window.root);
  showAttachPrompt();
}

/// A running editor that switches to another folder (a bare `fresh`
/// typed elsewhere while the background editor is up, an Orchestrator
/// session) gets that folder's config, commands and attach offer, just
/// as a first launch there would (#3779).
function followActiveWindowFolder(): void {
  const cwd = editor.getCwd();
  if (cwd === detectedCwd) return;
  detectedCwd = cwd;
  config = null;
  configPath = null;
  unregisterConfigCommands();
  if (setUpForCwd()) devcontainer_maybe_show_attach_prompt();
}

function devcontainer_on_active_window_changed(): void {
  followActiveWindowFolder();
  // What came due for this window while it was in the background: its
  // status, indicator and popups, then an attach that finished meanwhile.
  const windowId = editor.activeWindow();
  runDeferredEffects(windowId);
  const session = attaches.get(windowId);
  if (session) installAttach(session);
}

setUpForCwd();
editor.on("plugins_loaded", devcontainer_maybe_show_attach_prompt);
editor.on("active_window_changed", devcontainer_on_active_window_changed);
