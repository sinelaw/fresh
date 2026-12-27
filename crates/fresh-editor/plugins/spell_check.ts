/// <reference path="./lib/fresh.d.ts" />

/**
 * Check Spelling: misspelled and repeated words underlined in the files
 * written to be read, with corrections offered.
 *
 * The checking is Harper's (https://writewithharper.com), a free spelling
 * and grammar checker for English that runs as a language server, so the
 * editor's own machinery shows it: its findings are diagnostics (the
 * underline, the count in the status bar, the Diagnostics panel), and its
 * corrections and "add to the dictionary" are code actions (Alt+.).
 *
 * This plugin is the switch. Turned on, it adds Harper as a second server
 * for each prose language in the user's settings, beside the one the
 * language has; turned off, it takes it out again. The setting is the
 * truth, so the choice outlives the session and Settings shows it. Before
 * turning it on, it looks for the program, and offers the ways to install
 * it when it isn't there (its site, and the command that probably installs
 * it, as for Markdown's renderers: `markdown_compose/install_methods.ts`),
 * rather than leave a server that fails to start.
 * When Harper fails to start all the same (on another computer, or once
 * uninstalled), the same help answers a click on the status bar's LSP
 * indicator, with a row to try again and one to stop checking; the
 * language's own install help (lsp_help.ts) is for its own server.
 */

import { installRows } from "./markdown_compose/install.ts";
import { installCommand } from "./markdown_compose/install_methods.ts";
import { machinePlatform, typeInTerminal } from "./markdown_compose/install_terminal.ts";
import { hasChecker, serverList, withChecker } from "./spell_check/servers.ts";

const editor = getEditor();

/** The languages spelling is checked in: those Harper reads as prose. */
const LANGUAGES = ["markdown", "text", "typst"];
const COMMAND = "harper-ls";
/** Its name among a language's servers. */
const NAME = "Harper";
const HARPER: FreshConfig.LspServerConfig = {
  command: COMMAND,
  args: ["--stdio"],
  enabled: true,
  auto_start: true,
  name: NAME,
  only_features: ["diagnostics", "code_action"],
};

/**
 * What Harper's findings mean, for the editor to draw them by.
 *
 * It reports every rule it has at the same severity, so severity cannot tell
 * a misspelling from a style suggestion. The editor knows nothing of Harper;
 * this says which codes mean what and how each is drawn. The first class
 * whose codes match wins, so the catch-all comes last.
 */
const HARPER_DIAGNOSTIC_CLASSES = [
  { codes: ["SpellCheck"], level: "error", face: "underline" },
  { level: "warning", face: "underline" },
];
/**
 * How Harper's corrections are offered in the menu Alt+. opens: each as the
 * word it puts in, under the misspelled word, then what to do with the word
 * instead. Harper titles them in sentences ("Replace with: “castle”", and
 * three "Add … to the … dictionary" rows); the editor knows none of its
 * commands, so this names the two worth a row, and the rest are left out.
 */
const HARPER_CODE_ACTION_MENU = {
  replacements_as_text: true,
  commands: {
    HarperIgnoreLint: editor.t("menu.ignore"),
    HarperAddToUserDict: editor.t("menu.add_to_dictionary"),
  },
};
/** The settings that hold these, keyed by the server's name (for diagnostics,
 * the `source` they carry). */
const HARPER_PRESENTATION: [string, unknown][] = [
  [`diagnostic_classes.${NAME}`, HARPER_DIAGNOSTIC_CLASSES],
  [`code_action_menus.${NAME}`, HARPER_CODE_ACTION_MENU],
];
/** The menu-context key the Edit menu's row is checked by. */
const CONTEXT = "spell-check";
const INSTALL_POPUP = "spell-check-install";
/** What the rows of the install popup on screen copy or type. */
let installTexts: string[] = [];

// The config is null until the editor has one, as when plugins load alone.
const serversOf = (language: string) => serverList(editor.getConfig()?.lsp?.[language]);

/** Whether spelling is checked: Harper is in the settings, enabled. */
function checking(): boolean {
  return LANGUAGES.some((l) => hasChecker(serversOf(l), COMMAND));
}

async function installed(): Promise<boolean> {
  try {
    return (await editor.runOnTarget(COMMAND, ["--version"])).code === 0;
  } catch {
    return false;
  }
}

/** Whether Harper, turned on, has failed to start since. */
let failed = false;

/** Starts Harper again, or stops it, in the languages of the files open
 * now; their other servers are left be. */
function restartForOpenFiles(): void {
  const open = new Set(editor.listBuffers().map((b) => b.language));
  for (const language of LANGUAGES) {
    if (open.has(language)) editor.restartLspForLanguage(language, NAME);
  }
}

function setChecking(on: boolean): void {
  for (const language of LANGUAGES) {
    editor.saveSetting(`lsp.${language}`, withChecker(serversOf(language), HARPER, on));
  }
  // Left in place when turned off: `saveSetting` cannot remove a key, and
  // what is said of a server that isn't there changes nothing.
  if (on) for (const [path, value] of HARPER_PRESENTATION) editor.saveSetting(path, value);
  editor.setContext(CONTEXT, on);
  failed = false;
  restartForOpenFiles();
  editor.setStatus(editor.t(on ? "status.on" : "status.off"));
}

/** The ways to install Harper: before it is turned on, or (`failed`) once
 * it has failed to start, with a row to try again and one to stop. The
 * command suggested is for the window's machine, where Harper runs. */
async function showInstallHelp(failedToStart: boolean): Promise<void> {
  const machine = await machinePlatform(editor, { kind: "window" });
  const install = installRows(
    [{ program: COMMAND, languages: LANGUAGES }],
    {
      copyUrl: (program, url) => editor.t("install.copy_url", { program, url }),
      maybe: (program, command) => editor.t("install.maybe", { program, command }),
      notOnPath: "",
    },
    (program) => installCommand(program, machine),
  );
  installTexts = install.texts;
  const message = [editor.t(failedToStart ? "failed.message" : "install.message")];
  if (install.rows.some((r) => r.id.startsWith("type:"))) message.push(editor.t("install.guess"));
  const rows = failedToStart
    ? [
        { id: "retry", label: editor.t("failed.retry") },
        { id: "stop", label: editor.t("failed.stop") },
      ]
    : [];
  editor.showActionPopup({
    id: INSTALL_POPUP,
    title: editor.t(failedToStart ? "failed.title" : "install.title"),
    message: message.join(" "),
    actions: [
      ...install.rows,
      ...rows,
      { id: "dismiss", label: editor.t("install.dismiss") },
    ],
  });
}

async function checkSpelling(): Promise<void> {
  if (checking()) {
    setChecking(false);
    return;
  }
  if (!(await installed())) {
    await showInstallHelp(false);
    return;
  }
  setChecking(true);
}

editor.on("lsp_server_error", (data) => {
  if (data.server_command !== COMMAND) return;
  failed = true;
  editor.setStatus(editor.t("failed.status"));
});

editor.on("lsp_status_clicked", (data) => {
  if (!checking() || !(failed || data.missing_servers.includes(COMMAND))) return;
  showInstallHelp(true).catch((e) => editor.error(`spell check: ${e}`));
});

editor.on("action_popup_result", (data) => {
  if (data.popup_id !== INSTALL_POPUP) return;
  if (data.action_id === "retry") {
    failed = false;
    restartForOpenFiles();
    return;
  }
  if (data.action_id === "stop") {
    setChecking(false);
    return;
  }
  const [kind, n] = data.action_id.split(":");
  const text = installTexts[Number(n)];
  if (text === undefined) return;
  if (kind === "copy") {
    editor.setClipboard(text);
    editor.setStatus(editor.t("install.copied", { command: text }));
  } else if (kind === "type") {
    // Where the window's terminals open: Harper runs there.
    void typeInTerminal(editor, text, false);
  }
});

registerHandler("spellCheckToggle", () => {
  checkSpelling().catch((e) => editor.error(`spell check: ${e}`));
});
editor.registerCommand("%cmd.check_spelling", "%cmd.check_spelling_desc", "spellCheckToggle", null);
// Turned on by a version that didn't yet have these settings: without the
// classes the findings are drawn as hints, which most themes make invisible.
// For the session, not saved: the user's file is only written when they switch
// it. (So a value added to the file by hand meanwhile applies from the next
// start.)
if (checking()) {
  const config = editor.getConfig();
  const missing = [!config?.diagnostic_classes?.[NAME], !config?.code_action_menus?.[NAME]];
  HARPER_PRESENTATION.forEach(([path, value], i) => {
    if (missing[i]) editor.setSetting(path, value);
  });
}
// Set before the row that reads it: the key is the plugin's own once set.
editor.setContext(CONTEXT, checking());
editor.addMenuItem({
  menu: "Edit",
  label: editor.t("cmd.check_spelling"),
  action: "spellCheckToggle",
  checkbox: CONTEXT,
});
