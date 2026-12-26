/// <reference path="./lib/fresh.d.ts" />

const editor = getEditor();

/**
 * Open in File Manager: show a file's folder, or a folder itself, in the
 * file manager this computer uses: Explorer on Windows, Finder on macOS,
 * the desktop's own on Linux and the BSDs.
 *
 * Offered on files and folders in the file explorer's right-click menu, on
 * file tabs in the tab menu, and as a command for the active tab's file.
 * Each use acts on the file of the window it came from. The folder is handed
 * to the same launcher Open in Default App uses, which opens a folder in the
 * file manager, so nothing here depends on the platform. In a window whose
 * files are on another machine (SSH, Kubernetes) this computer's file
 * manager cannot reach them: the menu items are greyed out and the command
 * is hidden there, through a context this plugin keeps for the active
 * window.
 */

/** Set while the active window's files are on this computer. */
const LOCAL_FILES = "open-in-file-manager-local";

/** As in Open in Default App: a window not listed yet counts as here, since
 *  `openInSystemApp` refuses a folder that is not. */
function updateLocalFilesContext(): void {
  const id = editor.activeWindow();
  const window = editor.listWindows().find((w) => w.id === id);
  editor.setContext(LOCAL_FILES, window === undefined || !window.remote);
}

/** The folder holding `file`, in the same window. */
function containingFolder(file: WindowPath): WindowPath {
  // A path with no parent is a root, which is its own folder.
  const parent = editor.pathDirname(file.value) || file.value;
  return editor.windowPath(file.window, parent);
}

function folderName(folder: WindowPath): string {
  return editor.pathBasename(folder.value) || folder.value;
}

async function openInFileManager(folder: WindowPath): Promise<void> {
  const name = folderName(folder);
  // The launcher can take a moment to answer.
  editor.setStatus(editor.t("status.opening", { name }));
  const result = await editor.openInSystemApp(folder);
  switch (result.kind) {
    case "opened":
      editor.setStatus(editor.t("status.opened", { name }));
      break;
    case "notLocal":
      editor.setStatus(editor.t("status.not_local", { name }));
      break;
    case "failed":
      editor.setStatus(editor.t("status.failed", { name, error: result.error }));
      break;
  }
}

function report(e: unknown): void {
  editor.error(`open_in_file_manager: ${e}`);
}

registerHandler("open_in_file_manager_explorer", (target: FileExplorerMenuTarget) => {
  const folder = target.kind === "directory" ? target.path : containingFolder(target.path);
  openInFileManager(folder).catch(report);
});

registerHandler("open_in_file_manager_tab", (target: TabMenuTarget) => {
  // A "fileTab" item: the target always has a file.
  if (target.path) openInFileManager(containingFolder(target.path)).catch(report);
});

registerHandler("open_in_file_manager_active", () => {
  const file = editor.getBufferPath(editor.getActiveBufferId());
  if (!file) {
    editor.setStatus(editor.t("status.no_file"));
    return;
  }
  const path = editor.windowPath(editor.activeWindow(), file);
  openInFileManager(containingFolder(path)).catch(report);
});

editor.addFileExplorerMenuItem({
  label: editor.t("menu.open_in_file_manager"),
  scope: "fileOrDirectory",
  handler: "open_in_file_manager_explorer",
  context: LOCAL_FILES,
});

editor.addTabMenuItem({
  label: editor.t("menu.open_in_file_manager"),
  scope: "fileTab",
  handler: "open_in_file_manager_tab",
  context: LOCAL_FILES,
});

editor.registerCommand(
  "%cmd.open_in_file_manager",
  "%cmd.open_in_file_manager_desc",
  "open_in_file_manager_active",
  LOCAL_FILES,
);

// Contexts are kept per window, and a window's machine can change under it
// (attaching to a host): set it for whichever window is in front, and again
// once the editor is ready and lists its windows.
editor.on("ready", updateLocalFilesContext);
editor.on("active_window_changed", updateLocalFilesContext);
editor.on("authority_changed", updateLocalFilesContext);
updateLocalFilesContext();
