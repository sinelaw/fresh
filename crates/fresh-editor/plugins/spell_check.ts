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
 * it when it isn't there, rather than leave a server that fails to start.
 */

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
/** The menu-context key the Edit menu's row is checked by. */
const CONTEXT = "spell-check";
const INSTALL_POPUP = "spell-check-install";
const INSTALL = [
  { id: "copy_brew", value: "brew install harper" },
  { id: "copy_cargo", value: "cargo install harper-ls --locked" },
  { id: "copy_guide", value: "https://writewithharper.com/docs/integrations/language-server" },
];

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

function setChecking(on: boolean): void {
  for (const language of LANGUAGES) {
    editor.saveSetting(`lsp.${language}`, withChecker(serversOf(language), HARPER, on));
  }
  editor.setContext(CONTEXT, on);
  // The files open now are checked, or no longer, from now: Harper starts
  // for their languages, or stops, and their other servers are left be.
  const open = new Set(editor.listBuffers().map((b) => b.language));
  for (const language of LANGUAGES) {
    if (open.has(language)) editor.restartLspForLanguage(language, NAME);
  }
  editor.setStatus(editor.t(on ? "status.on" : "status.off"));
}

async function checkSpelling(): Promise<void> {
  if (checking()) {
    setChecking(false);
    return;
  }
  if (!(await installed())) {
    editor.showActionPopup({
      id: INSTALL_POPUP,
      title: editor.t("install.title"),
      message: editor.t("install.message"),
      actions: [
        ...INSTALL.map((c) => ({ id: c.id, label: editor.t("install.copy", { value: c.value }) })),
        { id: "dismiss", label: editor.t("install.dismiss") },
      ],
    });
    return;
  }
  setChecking(true);
}

editor.on("action_popup_result", (data) => {
  if (data.popup_id !== INSTALL_POPUP) return;
  const copy = INSTALL.find((c) => c.id === data.action_id);
  if (!copy) return;
  editor.setClipboard(copy.value);
  editor.setStatus(editor.t("install.copied", { value: copy.value }));
});

registerHandler("spellCheckToggle", () => {
  checkSpelling().catch((e) => editor.error(`spell check: ${e}`));
});
editor.registerCommand("%cmd.check_spelling", "%cmd.check_spelling_desc", "spellCheckToggle", null);
// Set before the row that reads it: the key is the plugin's own once set.
editor.setContext(CONTEXT, checking());
editor.addMenuItem({
  menu: "Edit",
  label: editor.t("cmd.check_spelling"),
  action: "spellCheckToggle",
  checkbox: CONTEXT,
});
