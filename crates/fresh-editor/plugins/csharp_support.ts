/// <reference path="./lib/fresh.d.ts" />
const editor = getEditor();

/**
 * C# Language Server Support Plugin
 *
 * Provides comprehensive C# LSP support including:
 * - Project root detection (finds nearest .csproj/.sln)
 * - Auto-restore NuGet packages when opening C# files
 * - Handle LSP server requests (e.g., workspace/_roslyn_projectNeedsRestore)
 * - User-friendly error handling when csharp-ls fails to start
 * - Installation help popup with commands to install csharp-ls
 */

// ==================== Type Definitions ====================

interface LspServerRequestData {
  language: string;
  method: string;
  server_command: string;
  params: string | null;
}

interface LspServerErrorData {
  language: string;
  server_command: string;
  error_type: string;
  message: string;
}

interface LspStatusClickedData {
  language: string;
  has_error: boolean;
}

interface ActionPopupResultData {
  popup_id: string;
  action_id: string;
}

interface ProjectNeedsRestoreParams {
  projectFilePath: string;
}

interface AfterFileOpenData {
  path: string;
  buffer_id: number;
}

// ==================== State ====================

// Track which directories we've already restored to avoid repeated restores
const restoredDirectories = new Set<string>();

// Projects whose restore we *wanted* to run but skipped because the workspace
// wasn't trusted yet. Drained by the `trust_changed` hook once the user
// trusts the folder, so the one "Trust" decision both grants trust and runs
// the deferred restore — mirroring env-manager's activate-on-trust flow.
const pendingRestores = new Set<string>();

// Track which project roots we've already set for LSP
const configuredProjectRoots = new Set<string>();

// Cache whether dotnet is available (null = not checked yet)
let dotnetAvailable: boolean | null = null;

// Track error state for C# LSP
let csharpLspError: { serverCommand: string; message: string } | null = null;

// Install command for csharp-ls
const INSTALL_COMMAND = "dotnet tool install --global csharp-ls";

// ==================== Utility Functions ====================

/**
 * Whether the active workspace is trusted (see Workspace Trust). Anything
 * other than `"trusted"` means "do not run repo-controlled code" — the
 * contract every plugin that executes project content follows.
 */
function isTrusted(): boolean {
  return editor.workspaceTrustLevel() === "trusted";
}

/**
 * Whether `projectPath` belongs to the workspace, inside it or around it: the
 * workspace's trust speaks for no other project (`fresh ../other/Main.cs`).
 */
function isWorkspaceProject(projectPath: string): boolean {
  const within = (path: string, dir: string) =>
    path === dir || path.startsWith(dir) && /[\\/]/.test(path[dir.length] + dir[dir.length - 1]);
  const cwd = editor.getCwd();
  const dir = /\.(csproj|sln)$/.test(projectPath) ? getDirectory(projectPath) : projectPath;
  return within(cwd, dir) || within(dir, cwd);
}

/**
 * Check if dotnet CLI is available
 */
async function isDotnetAvailable(): Promise<boolean> {
  if (dotnetAvailable !== null) {
    return dotnetAvailable;
  }

  try {
    const result = await editor.runOnTarget("dotnet", ["--version"]);
    dotnetAvailable = result.code === 0;
  } catch {
    dotnetAvailable = false;
  }

  if (!dotnetAvailable) {
    editor.debug("csharp_support: dotnet CLI not found, C# support will be limited");
  }

  return dotnetAvailable;
}

/**
 * Get the directory containing the file
 */
function getDirectory(filePath: string): string {
  return editor.pathDirname(filePath);
}

/**
 * Find the project root by walking up directories looking for .csproj or .sln files
 * Returns the directory containing the project file, or null if not found
 */
function findProjectRoot(startPath: string): string | null {
  let currentDir = getDirectory(startPath);
  const maxDepth = 20; // Prevent infinite loops
  let depth = 0;

  while (depth < maxDepth) {
    // Check if this directory contains a .csproj or .sln file
    try {
      const entries = editor.readDir(editor.authorityPath(currentDir));
      for (const entry of entries) {
        if (entry.is_file) {
          if (entry.name.endsWith(".csproj") || entry.name.endsWith(".sln")) {
            editor.debug(`csharp_support: Found project file ${entry.name} in ${currentDir}`);
            return currentDir;
          }
        }
      }
    } catch (e) {
      // Directory read failed, stop searching
      editor.debug(`csharp_support: Failed to read directory ${currentDir}: ${e}`);
      break;
    }

    // Move up to parent directory
    const parentDir = editor.pathDirname(currentDir);
    if (parentDir === currentDir || parentDir === "/" || parentDir === "") {
      // Reached root or can't go higher
      break;
    }
    currentDir = parentDir;
    depth++;
  }

  editor.debug(`csharp_support: No .csproj or .sln found for ${startPath}`);
  return null;
}

/**
 * Run dotnet restore for a project.
 *
 * Workspace Trust gate: `dotnet restore` evaluates the project's MSBuild
 * targets, which can run arbitrary commands from an attacker-controlled
 * `.csproj`/`.sln` (issue #2063 — opening a `.cs` file must not execute code).
 * That is repo-controlled execution, so it may not run until the user trusts
 * the folder. Core's spawn gate can't catch it on its own: `dotnet` is a
 * trusted system binary on `$PATH`, and the danger lives in the *argument*
 * (the project path), which the path-based gate never inspects. So the plugin
 * that initiates the side effect enforces the policy — exactly as env-manager
 * gates activation. When the workspace isn't trusted we record the project in
 * `pendingRestores`, ask core to ask for trust, and return; the
 * `trust_changed` hook re-drives it once the user trusts the folder.
 */
async function restoreProject(projectPath: string): Promise<void> {
  if (!isWorkspaceProject(projectPath)) {
    editor.debug(`csharp_support: ${projectPath} is another project, not restored`);
    return;
  }

  if (!isTrusted()) {
    pendingRestores.add(projectPath);
    editor.debug(
      `csharp_support: workspace not trusted, deferring dotnet restore for ${projectPath}`
    );
    // Core asks, if nobody has decided about this folder yet.
    editor.requestWorkspaceTrust("dotnet restore");
    return;
  }

  if (!(await isDotnetAvailable())) {
    return;
  }

  editor.setStatus(editor.t("status.restoring_packages", { project: projectPath }));
  editor.debug(`csharp_support: Running dotnet restore for ${projectPath}`);

  try {
    const result = await editor.runOnTarget("dotnet", ["restore", projectPath]);

    if (result.code === 0) {
      editor.setStatus(editor.t("status.restore_completed", { project: projectPath }));
      editor.debug(`csharp_support: dotnet restore succeeded`);
    } else {
      editor.setStatus(editor.t("status.restore_failed", { error: result.stderr }));
      editor.debug(`csharp_support: dotnet restore failed: ${result.stderr}`);
    }
  } catch (e) {
    const err = e instanceof Error ? e : new Error(String(e));
    editor.setStatus(editor.t("status.restore_error", { error: err.message }));
    editor.debug(`csharp_support: dotnet restore error: ${err.message}`);
  }
}

// ==================== Event Handlers ====================

/**
 * Handle file open - set project root and restore packages
 */


// Register hook for file open
editor.on("after_file_open", async (data) => {
  // Only handle .cs files
  if (!data.path.endsWith(".cs")) {
    return;
  }

  editor.debug(`csharp_support: C# file opened: ${data.path}`);

  // Find the project root
  const projectRoot = findProjectRoot(data.path);

  if (projectRoot) {
    // Set the LSP root URI if we haven't already for this project
    if (!configuredProjectRoots.has(projectRoot)) {
      configuredProjectRoots.add(projectRoot);

      // Convert path to file:// URI
      const rootUri = editor.pathToFileUri(projectRoot);
      editor.debug(`csharp_support: Setting LSP root URI to ${rootUri}`);
      editor.setLspRootUri("csharp", rootUri);
    }

    // Run dotnet restore if we haven't already for this directory
    if (!restoredDirectories.has(projectRoot)) {
      restoredDirectories.add(projectRoot);
      editor.debug(`csharp_support: Running dotnet restore in ${projectRoot}`);
      await restoreProject(projectRoot);
    }
  } else {
    // No project file found - use file's directory for restore
    const dir = getDirectory(data.path);
    if (!restoredDirectories.has(dir)) {
      restoredDirectories.add(dir);
      editor.debug(`csharp_support: No project found, running dotnet restore in ${dir}`);
      await restoreProject(dir);
    }
  }
});

/**
 * Trust is granted elsewhere — the core trust modal, the status-bar trust
 * pill, or a palette command — all of which fire `trust_changed`. That is our
 * cue to run any restore we deferred while the folder was untrusted, so the
 * user's single "Trust" decision both elevates trust and restores the C#
 * projects they opened. Mirrors env-manager's activate-on-trust handler.
 */
editor.on("trust_changed", (data) => {
  if (data.level !== "trusted" || pendingRestores.size === 0) {
    return;
  }
  const targets = Array.from(pendingRestores);
  pendingRestores.clear();
  editor.debug(
    `csharp_support: workspace now trusted, running ${targets.length} deferred restore(s)`
  );
  for (const target of targets) {
    // Fire-and-forget, matching the LSP-request restore path below.
    restoreProject(target);
  }
});

/**
 * Handle LSP server requests from C# language servers (Roslyn-based)
 */


// Register hook for LSP server requests
editor.on("lsp_server_request", (data) => {
  // Only handle requests from C# language servers
  if (data.server_command !== "csharp-ls" && data.server_command !== "csharp-language-server") {
    return;
  }

  editor.debug(`csharp_support: Received LSP request ${data.method} from ${data.server_command}`);

  switch (data.method) {
    case "workspace/_roslyn_projectNeedsRestore": {
      // Roslyn LSP server is asking us to restore a project
      if (data.params) {
        try {
          const params: ProjectNeedsRestoreParams = JSON.parse(data.params);
          if (params.projectFilePath) {
            restoreProject(params.projectFilePath);
          }
        } catch (e) {
          editor.debug(`csharp_support: Failed to parse params: ${e}`);
        }
      }
      break;
    }

    default:
      // Log unhandled requests for debugging
      editor.debug(`csharp_support: Unhandled LSP request: ${data.method}`);
  }
});

/**
 * Handle LSP server errors for C#
 */


// Register hook for LSP server errors
editor.on("lsp_server_error", (data) => {
  // Only handle C# language errors
  if (data.language !== "csharp") {
    return;
  }

  editor.debug(`csharp_support: Server error - ${data.error_type}: ${data.message}`);

  // Store error state for later reference
  csharpLspError = {
    serverCommand: data.server_command,
    message: data.message,
  };

  // Show a status message for immediate feedback
  if (data.error_type === "not_found") {
    editor.setStatus(
      `C# LSP server '${data.server_command}' not found. Click status bar for help.`
    );
  } else {
    editor.setStatus(`C# LSP error: ${data.message}`);
  }
});

/**
 * Handle status bar click when there's a C# LSP error
 */


// Register hook for status bar clicks
editor.on("lsp_status_clicked", (data) => {
  // Only handle C# language clicks when there's an error
  if (data.language !== "csharp" || !csharpLspError) {
    return;
  }

  editor.debug("csharp_support: Status clicked, showing help popup");

  // Show action popup with install options
  editor.showActionPopup({
    id: "csharp-lsp-help",
    title: "C# Language Server Not Found",
    message: `"${csharpLspError.serverCommand}" provides code completion, diagnostics, and navigation for C# files. Requires .NET SDK. Copy the command below to install it.`,
    actions: [
      { id: "copy_dotnet", label: `Copy: ${INSTALL_COMMAND}` },
      { id: "disable", label: "Disable C# LSP" },
      { id: "dismiss", label: "Dismiss (ESC)" },
    ],
  });
});

/**
 * Handle action popup results for C# LSP help
 */


// Register hook for action popup results
editor.on("action_popup_result", (data) => {
  // Only handle our popup
  if (data.popup_id !== "csharp-lsp-help") {
    return;
  }

  editor.debug(`csharp_support: Action selected - ${data.action_id}`);

  switch (data.action_id) {
    case "copy_dotnet":
      editor.setClipboard(INSTALL_COMMAND);
      editor.setStatus("Copied: " + INSTALL_COMMAND);
      break;

    case "disable":
      editor.disableLspForLanguage("csharp");
      editor.setStatus("C# LSP disabled");
      csharpLspError = null;
      break;

    case "dismiss":
    case "dismissed":
      // Just close the popup without action
      break;

    default:
      editor.debug(`csharp_support: Unknown action: ${data.action_id}`);
  }
});

editor.debug("csharp_support: Plugin loaded");
