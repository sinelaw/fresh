/**
 * The install help's dealings with the editor, shared by the plugins that
 * offer it (Markdown's renderers, Check Spelling): which platform a machine
 * is, for the command to suggest (`install_methods.ts`), and typing the
 * command chosen into a terminal there.
 */

import { type HostPlatform, hostPlatform } from "./install_methods.ts";

type Machine = Parameters<EditorAPI["openMachine"]>[0];

/** The computer the editor runs on, whatever the window's authority. */
export const THIS_COMPUTER: Machine = {
  filesystem: { kind: "local" },
  spawner: { kind: "local" },
  terminal_wrapper: { kind: "host-shell" },
};

/** The platform of `machine`; null when it can't be learned. */
export async function machinePlatform(editor: EditorAPI, machine: Machine): Promise<HostPlatform | null> {
  try {
    const opened = await editor.openMachine(machine);
    try {
      return await hostPlatform({
        localOs: async () => opened.platform,
        readLocalFile: async (path) => (await opened.readFilePrefixes([{ path, maxBytes: 16384 }]))[0]?.text ?? null,
      });
    } finally {
      await opened.close();
    }
  } catch {
    return null;
  }
}

/** Type an install command into a new terminal, below the document, without
 * running it: the user reads it, and presses Enter there to run it (or
 * edits it, or closes the terminal). `local` opens the terminal on this
 * computer even in a window whose terminals otherwise open on an SSH host or
 * in a container: for a program that runs here. The command is copied
 * instead when the terminal can't be opened. What was done is said in the
 * status bar, in the plugin's own `install.typed` and `install.copied`. */
export async function typeInTerminal(editor: EditorAPI, command: string, local: boolean): Promise<void> {
  const copy = () => {
    editor.setClipboard(command);
    editor.setStatus(editor.t("install.copied", { command }));
  };
  let terminal: TerminalResult;
  try {
    terminal = await editor.createTerminal({ direction: "horizontal", ratio: 0.65, focus: true, local });
  } catch {
    copy();
    return;
  }
  // Input sent before the shell reads its line can be echoed twice, or
  // land above the prompt: wait (a few seconds at most) until the screen
  // shows something and then stops changing — the prompt, after whatever
  // the shell's startup files print.
  let last = "";
  let steadySince = 0;
  for (let waited = 0; waited < 4000; waited += 50) {
    const screens = await editor.getTerminalScreens();
    const screen = screens.find((s) => s.bufferId === terminal.bufferId);
    const text = screen ? screen.lines.join("\n").trimEnd() : "";
    if (text !== last) {
      last = text;
      steadySince = waited;
    } else if (text !== "" && waited - steadySince >= 300) {
      break;
    }
    await editor.delay(50);
  }
  if (editor.sendTerminalInput(terminal.terminalId, command)) {
    editor.setStatus(editor.t("install.typed", { command }));
  } else {
    copy();
  }
}
