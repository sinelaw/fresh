/// <reference path="../lib/fresh.d.ts" />

// Trust on first use: when ssh does not know a host's key, show the
// fingerprints and ask before adding it to known_hosts.

import { FloatingWidgetPanel, type WidgetEvt, type WidgetSpec, button, col, endRow, label, spacer } from "../lib/widgets.ts";
import { withAccel } from "./form_widgets.ts";
import { type HostKeyOffer, hostKeyOffer } from "./ssh.ts";

const editor = getEditor();

// Put the fingerprint in front of the user and, if they accept, make ssh
// record the key. Resolves `true` once the host is trusted.
export async function offerHostKeyTrust(argv: string[], target: string): Promise<boolean> {
  const offer = await hostKeyOffer(argv, target);
  if (!(await askHostKeyTrust(offer))) return false;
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
export const HOSTKEY_MODE = "orchestrator-hostkey";

let hostKeyPanel: FloatingWidgetPanel | null = null;

let hostKeyState: { offer: HostKeyOffer; settle: (trust: boolean) => void } | null = null;

export function buildHostKeySpec(offer: HostKeyOffer): WidgetSpec {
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
export function settleHostKey(trust: boolean, unmount: boolean): void {
  const st = hostKeyState;
  if (unmount && hostKeyPanel) hostKeyPanel.unmount();
  hostKeyPanel = null;
  hostKeyState = null;
  if (st) st.settle(trust);
}

export function askHostKeyTrust(offer: HostKeyOffer): Promise<boolean> {
  // A second ask while one is open would strand the first promise; remote
  // creates are serialised (`pumpRemoteQueue`), so this is belt-and-braces.
  if (hostKeyState) settleHostKey(false, true);
  return new Promise<boolean>((resolve) => {
    hostKeyState = { offer, settle: resolve };
    hostKeyPanel = new FloatingWidgetPanel();
    hostKeyPanel.mount(buildHostKeySpec(offer), {
      widthPct: 64,
      heightPct: 40,
      focusMarker: true,
      title: editor.t("hostkey.title"),
      closable: true,
      mode: HOSTKEY_MODE,
    });
    editor.floatingPanelControl(hostKeyPanel.id(), "fullscreen", 1);
    // The safe option holds the keyboard, so Enter never trusts by reflex.
    hostKeyPanel.setFocusKey("hostkey-cancel");
  });
}

editor.defineMode(HOSTKEY_MODE, [], true, true);

export function handleHostKeyEvent(e: WidgetEvt): void {
  if (e.event_type === "cancel") {
    settleHostKey(false, false);
    return;
  }
  if (e.event_type !== "activate") return;
  if (e.widget_key === "hostkey-trust") settleHostKey(true, true);
  else if (e.widget_key === "hostkey-cancel") settleHostKey(false, true);
}

// Hand `e` to the host-key question if it is that panel's; false when it is not.
export function routeHostKeyEvent(e: WidgetEvt): boolean {
  if (!(hostKeyPanel && hostKeyState && e.panel_id === hostKeyPanel.id())) return false;
  handleHostKeyEvent(e);
  return true;
}
