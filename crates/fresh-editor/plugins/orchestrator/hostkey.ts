/// <reference path="../lib/fresh.d.ts" />

// Trust on first use: when ssh does not know a host's key, show the
// fingerprints and ask before adding it to known_hosts.

import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, endRow, label, spacer } from "../lib/widgets.ts";
import { withAccel } from "./form_widgets.ts";
import { type HostKeyOffer, hostKeyOffer } from "./ssh.ts";

const editor = getEditor();

// The host-key question, while it is asked. Make one with
// `createHostKeyQuestion`; only this module reads or changes its fields.
export interface HostKeyQuestion {
  panel: FloatingWidgetPanel | null;
  asked: { offer: HostKeyOffer; settle: (trust: boolean) => void } | null;
}

export function createHostKeyQuestion(): HostKeyQuestion {
  return {
    panel: null,
    asked: null,
  };
}

// Put the fingerprint in front of the user and, if they accept, make ssh
// record the key. Resolves `true` once the host is trusted.
export async function offerHostKeyTrust(hk: HostKeyQuestion, argv: string[], target: string): Promise<boolean> {
  const offer = await hostKeyOffer(argv, target);
  if (!(await askHostKeyTrust(hk, offer))) return false;
  // The exit status is not the answer: host-key verification happens before
  // authentication, so a host that records its key and *then* rejects our
  // credentials has still been trusted — and the caller's real command is
  // about to report that authentication failure in its own words.
  await editor.spawnHostProcess("ssh", [
    "-o", "StrictHostKeyChecking=accept-new",
    ...argv,
    "true",
  ]);
  return true;
}

// The dialog itself: a centered, dimmed modal over whatever asked for it.
// Cancel sits first — the safe option in the first position, as the delete
// confirmation does — and Esc / click-outside is Cancel too.
const HOSTKEY_MODE = "orchestrator-hostkey";

function buildHostKeySpec(offer: HostKeyOffer): WidgetSpec {
  const dim = { fg: "ui.menu_disabled_fg" };
  const parts: WidgetSpec[] = [
    label(editor.t("hostkey.headline", { host: offer.target }), { wrap: true }),
    spacer(0),
    label([
      { text: `  ${editor.t("hostkey.field_where")}  `, style: dim },
      { text: offer.where, style: { bold: true } },
    ]),
  ];
  if (offer.fingerprints.length > 0) {
    for (const fp of offer.fingerprints) {
      parts.push(label([
        { text: `  ${editor.t("hostkey.field_key")}    `, style: dim },
        { text: fp, style: { bold: true } },
      ], { elide: "tail" }));
    }
  } else {
    parts.push(label(`  ${editor.t("hostkey.no_fingerprint")}`, {
      style: { ...dim, italic: true },
      wrap: true,
    }));
  }
  parts.push(
    spacer(0),
    label(
      offer.knownHosts
        ? editor.t("hostkey.records_in", { file: offer.knownHosts })
        : editor.t("hostkey.records"),
      { style: dim, wrap: true },
    ),
    label(editor.t("hostkey.warning"), {
      style: { fg: "diagnostic.error_fg" },
      wrap: true,
    }),
    spacer(0),
    endRow(
      withAccel(button(editor.t("hostkey.btn_cancel"), { key: "hostkey-cancel" }), "Esc"),
      spacer(2),
      button(editor.t("hostkey.btn_trust"), { intent: "primary", key: "hostkey-trust" }),
    ),
  );
  return col(...parts);
}

// Resolve the pending ask exactly once and tear the panel down. `unmount`
// is skipped when the host already did it (an Esc / click-outside `cancel`).
function settleHostKey(hk: HostKeyQuestion, trust: boolean, unmount: boolean): void {
  const st = hk.asked;
  if (unmount && hk.panel) hk.panel.unmount();
  hk.panel = null;
  hk.asked = null;
  if (st) st.settle(trust);
}

function askHostKeyTrust(hk: HostKeyQuestion, offer: HostKeyOffer): Promise<boolean> {
  // A second ask while one is open would strand the first promise; remote
  // creates are serialised (`pumpRemoteQueue`), so this is belt-and-braces.
  if (hk.asked) settleHostKey(hk, false, true);
  return new Promise<boolean>((resolve) => {
    hk.asked = { offer, settle: resolve };
    hk.panel = new FloatingWidgetPanel();
    hk.panel.mount(buildHostKeySpec(offer), {
      widthPct: 64,
      heightPct: 40,
      focusMarker: true,
      title: editor.t("hostkey.title"),
      closable: true,
      mode: HOSTKEY_MODE,
    });
    editor.floatingPanelControl(hk.panel.id(), "fullscreen", 1);
    // The safe option holds the keyboard, so Enter never trusts by reflex.
    hk.panel.setFocusKey("hostkey-cancel");
  });
}

function handleHostKeyEvent(hk: HostKeyQuestion, e: WidgetEvt): void {
  if (e.event_type === "cancel") {
    settleHostKey(hk, false, false);
    return;
  }
  if (e.event_type !== "activate") return;
  if (e.widget_key === "hostkey-trust") settleHostKey(hk, true, true);
  else if (e.widget_key === "hostkey-cancel") settleHostKey(hk, false, true);
}

// Hand `e` to the host-key question if it is that panel's; false when it is not.
export function routeHostKeyEvent(hk: HostKeyQuestion, e: WidgetEvt): boolean {
  if (!(hk.panel && hk.asked && e.panel_id === hk.panel.id())) return false;
  handleHostKeyEvent(hk, e);
  return true;
}

// The host-key question's mode; call once at startup.
export function registerHostKey(): void {
  editor.defineMode(HOSTKEY_MODE, [], true, true);
}
