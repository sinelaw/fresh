/// <reference path="./lib/fresh.d.ts" />

// Stages scenes in the GUI for screenshots (run.ps1). Loaded as a user plugin
// only when FRESH_GUI_CHECK_DIR is set. For each scene it sets the editor up,
// writes `<dir>/<n>.ready` and waits for `<dir>/<n>.done`, which the runner
// writes once it has taken the screenshot. The runner then closes the editor.

const editor = getEditor();
const dir = editor.getEnv("FRESH_GUI_CHECK_DIR");

async function scene(n: number, name: string): Promise<void> {
  // Time for the frame to reach the screen.
  await editor.delay(2500);
  editor.writeFile(editor.pathJoin(dir!, `${n}.ready`), name);
  const done = editor.pathJoin(dir!, `${n}.done`);
  for (let i = 0; i < 600 && !editor.fileExists(done); i++) await editor.delay(100);
}

async function pictures(): Promise<void> {
  // Pictures read from PNG files (no terminal): a large one scaled down,
  // one at its own size.
  const lines = ["big.png, 1600x1000, scaled to fit 40x12 cells:", "", "small.png, at its own size:", ""];
  const { bufferId } = await editor.createVirtualBuffer({
    name: "pictures",
    readOnly: true,
    editingDisabled: true,
    showLineNumbers: false,
    highlightCurrentLine: false,
    entries: [{ text: lines.join("\n") + "\n" }],
  });
  const big = await editor.loadImageFile(editor.pathJoin(dir!, "big.png"), 40, 12);
  editor.placeProgramImage(bufferId, 0, big.handle, "gui-check", false);
  const smallAt = lines[0].length + 1 + 1;
  const small = await editor.loadImageFile(editor.pathJoin(dir!, "small.png"), 60, 10);
  editor.placeProgramImage(bufferId, smallAt, small.handle, "gui-check", false);
}

async function run(): Promise<void> {
  editor.openFile(editor.pathJoin(dir!, "main.rs"));
  await scene(1, "font");

  editor.openFile(editor.pathJoin(dir!, "icons.txt"));
  await scene(2, "icons");

  await pictures();
  await scene(3, "buffer-pictures");

  // A program drawing with the kitty graphics protocol in a terminal pane.
  const python = editor.getEnv("FRESH_GUI_CHECK_PYTHON") ?? "python";
  await editor.createTerminal({
    command: [python, editor.pathJoin(dir!, "kitty_demo.py")],
    title: "kitty demo",
    direction: "vertical",
    ratio: 0.5,
  });
  await editor.delay(5000);
  await scene(4, "terminal-pictures");

  editor.executeAction("menu_activate");
  await scene(5, "menu-over-pictures");
}

if (dir) {
  editor.on("ready", () => {
    run().catch((e) => {
      editor.writeFile(editor.pathJoin(dir!, "error"), String(e));
      editor.error(`gui_check: ${e}`);
    });
  });
}
