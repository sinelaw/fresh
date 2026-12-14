# Windows GUI: bringing `fresh --gui` up to the 2026 bar

Research and plan for making the Windows build of the Fresh GUI feel like the
best current Windows developer tools: VS Code, Zed for Windows (shipped
October 2025) and Windows Terminal. It complements
`crates/fresh-gui/PRODUCTIZATION_PLAN.md`, whose audit table (§0) is now out
of date: several of its Phase 1 items have landed. This document records what
is actually in the tree as of December 2026, what the reference apps do, and
the order to close the gaps in.

The first slice, the **integrated title bar**, is implemented alongside this
document (§4.1). It is tested on a real Windows desktop by
`.github/workflows/windows-gui-smoke.yml`.

---

## 1. Summary

| Area | Today | Target | Priority |
|---|---|---|---|
| Title bar | ~~System caption above an in-app menu row~~ Menu row (or, menu hidden, the tab row) **is** the caption, with the logo: Snap Layouts, self-drawn buttons, dark frame (this change) | Inactive dimming, centered title, Fluent glyphs, Windows 10 top border | Done; follow-ups *should* |
| Install | Bare `fresh-gui-<triple>.exe` / `.zip`, x64 only | Per-user Inno Setup installer (x64 + arm64), Start Menu entry with AUMID, optional PATH | **Must** |
| Auto-update | Engine is GUI-unaware: it would swap a GUI exe for the *terminal* build | GUI flavor in the engine; installer channel with background download and "Restart to update" | **Must** |
| Signing | Unsigned → SmartScreen and Smart App Control block it | Authenticode on every exe and installer (Artifact Signing or SignPath) | **Must** |
| Console/CLI | GUI subsystem + `AttachConsole` + `fresh-gui.com` shim | Keep the shim; add `consoleAllocationPolicy` once 24H2 is the floor | Should |
| Shell | Nothing | Polite file associations, "Open with Fresh", Jump List recents | Should |
| Single instance | Every launch is a new process | Named mutex + per-user pipe; hand files to the running window | Should |
| Text & input | One bundled font, no fallback; fixed px size | DPI-scaled font, DirectWrite fallback, IME cursor area | Should |
| Accessibility | None | AccessKit (UIA) for chrome, then the text area | Should (long-term must) |

---

## 2. Where the Windows GUI is today (verified in the tree)

Already done (not reflected in `PRODUCTIZATION_PLAN.md` §0):

- **Manifest** (`crates/fresh-gui/resources/windows/fresh.manifest`): Per-Monitor-V2 DPI
  awareness, UTF-8 active code page, `asInvoker`, Common Controls v6. This change adds
  `longPathAware`.
- **Resources** (`crates/fresh-editor/build.rs`): multi-size `.ico` and the version info block via
  `winresource`.
- **Identity** (`crates/fresh-gui/src/windows/identity.rs`, behind `platform.rs`): the `dev.getfresh.Fresh` AppUserModelID is set
  before the event loop, and the embedded HICON is applied to both `ICON_SMALL` and `ICON_BIG`.
- **Console** (`crates/fresh-editor/src/main.rs`): `windows_subsystem = "windows"` for GUI builds,
  re-attaching the parent console for CLI use. `gui-builds.yml` ships `fresh-gui.com` beside
  `fresh-gui.exe`, so `cmd`/PowerShell wait for it (#2965).

Gaps:

- **Distribution.** `gui-builds.yml` builds the Windows GUI for **x86_64 only**, while the terminal
  build already covers `aarch64-pc-windows-msvc`. It ships a raw `.exe` and a `.zip` with no
  installer, no Start Menu entry, no uninstall entry and no signature.
- **Self-update is wrong for the GUI.**
  - `fresh-update`'s self-contained path (`engine.rs`, `self_contained`) always downloads
    `fresh-editor-<triple>.zip`, extracts `fresh.exe` and writes it over `current_exe()`.
  - The GUI zip carries no receipt. Its provenance therefore comes from a receipt beside the exe or
    from the `%LOCALAPPDATA%\fresh\install-receipt.toml` fallback (`receipt.rs`, `candidate_paths`).
  - So if either of those exists (a terminal zip unpacked into the same folder, or a terminal
    install that wrote the data-dir receipt), "update" replaces `fresh-gui.exe` with the
    **terminal** build.
  - Without one, the GUI resolves to `Unknown` and cannot update at all.
- **Title bar.** The system caption sat above the editor's own menu row, spending a ~31 px row on
  a title the menu row already implies. (Fixed by this change.)
- **Text.** The font is the embedded JetBrains Mono at a fixed pixel size: no scaling with the
  monitor's DPI (`ScaleFactorChanged` is not handled) and no fallback for glyphs it lacks (CJK,
  emoji, Fluent icons).

---

## 3. What the reference apps do (2025–2026)

**VS Code**
- Per-user Inno Setup installer by default (`PrivilegesRequired=lowest`, into
  `%LOCALAPPDATA%\Programs`), plus system and zip builds for x64 and arm64. The zip does not
  auto-update.
- Updates: background download, swap after close via `inno_updater`, a Rust helper.
- Custom title bar holding the menu (`window.titleBarStyle: custom`).
- The `code` command is `bin\code.cmd` on the user PATH.

**Zed for Windows** (0.208.4, Oct 2025; arm64 since 0.211.4)
- Copies VS Code's model: per-user Inno installer and `winget install ZedIndustries.Zed`.
- Updates: the updater downloads the next installer and runs it with `/verysilent /update=true`,
  staging into `install\`. On quit, `auto_update_helper.exe` uses Restart Manager, swaps files
  with per-file retry and rollback, and relaunches.
- Its own GPUI window procedure provides the custom title bar with Snap Layouts.
- A sparse package exists only for the Windows 11 context menu.
- `bin\zed.exe` is a separate console CLI.

**Windows Terminal**
- MSIX via the Store, with Store updates.
- The `NonClientIslandWindow` is the canonical "remove only the top of the frame" implementation.

**WezTerm**
- `INTEGRATED_BUTTONS|RESIZE` puts caption buttons into its tab bar and returns `HTMAXBUTTON` on
  Windows 11.
- Update *checks* only; it never self-installs.

**Platform facts that shape the plan**
- **winit 0.30.13** (our version) has no hit-test hook. Issue rust-windowing/winit#3884
  (`HTMAXBUTTON` for Snap Layouts) is open, and maintainers point to subclassing.
- **winit 0.31** is still in beta (beta.5, Dec 2026) with nothing new for title bars. Stay on 0.30.
- **SmartScreen:** EV certificates no longer bypass it. OV and EV build reputation the same way,
  over weeks.
- **Smart App Control** blocks unsigned executables outright on machines where it is on.
- **Azure Trusted Signing** is now **Artifact Signing**, GA since Jan 2026, from $9.99/month.
  Individuals must be in the US or Canada; organizations in a wider list of countries. No EV.
  SignPath Foundation is free for OSS, but the publisher shown is "SignPath Foundation".
- **Full MSIX** is a poor fit for a dev tool:
  - the install directory is read-only, so it cannot self-update;
  - AppData writes are virtualized;
  - the command reaches PATH only through app execution aliases.
  A sparse package is worth it only for the Windows 11 context menu.
- **winget:**
  - `RequireExplicitUpgrade: true` marks a self-updating package, so it is excluded from
    `winget upgrade --all`.
  - winget itself does not auto-update apps.
  - The Windows Update app-orchestration platform (GA August 2026 for 24H2+) is an optional
    future channel.
- **`consoleAllocationPolicy`** (`detached`, Windows 11 24H2+): a console-subsystem exe launched
  from Explorer gets no console window, while one launched from a terminal still attaches. This
  is the long-term replacement for the `.com` shim.

---

## 4. Plan

### 4.1 Integrated title bar — *implemented in this change*

**What it does**
- The editor's menu row becomes the window caption on Windows.
  `crates/fresh-gui/src/windows/titlebar.rs` (layout and painting: the platform-neutral `titlebar.rs`) subclasses winit's HWND (`SetWindowSubclass`; winit stays
  `with_decorations(true)` and chains through `DefSubclassProc`).
- `WM_NCCALCSIZE` lets the default frame compute the side and bottom resize borders, so the DWM
  shadow, Aero Snap and rounded corners are kept, then puts the client top back at the window
  top. That removes the caption. A maximized window is inset by
  `SM_CYFRAME + SM_CXPADDEDBORDER` at the window's DPI so its first row stays on screen.
- `WM_NCHITTEST` keeps the system's answers for side and bottom borders, and otherwise returns:
  - `HTTOP` / `HTTOPLEFT` / `HTTOPRIGHT` in a frame-thick band at the top;
  - `HTMINBUTTON` / `HTMAXBUTTON` / `HTCLOSE` over the buttons;
  - `HTCAPTION` over the logo and over every run of the first row that is blank for at least
    four cells (one cell next to content stays clickable);
  - `HTCLIENT` elsewhere, so menu labels still open menus and tabs still switch.

  `HTMAXBUTTON` is what makes the **Windows 11 Snap Layouts** flyout appear.
- `WM_NCLBUTTONDOWN` / `WM_NCLBUTTONDBLCLK` on a button are swallowed, so `DefWindowProc` does
  not paint legacy buttons. `WM_NCLBUTTONUP` posts `WM_SYSCOMMAND` `SC_MINIMIZE` /
  `SC_MAXIMIZE` / `SC_RESTORE` / `SC_CLOSE`.
- Hover and press state come from `WM_NCMOUSEMOVE` / `WM_NCMOUSELEAVE` (`TrackMouseEvent`
  with `TME_NONCLIENT`) and is repainted.
- Double-click to maximize, right-click and Alt+Space for the system menu, and drag-to-snap all
  come from `HTCAPTION` for free.

**How the buttons are drawn**
- They are cells painted over the app's row 0 after it renders.
- Width is 46 logical px rounded to cells, minimum 3, using the menu row's own colors.
- Hover and press tint toward the foreground; close turns `#C42B1C` with a white glyph.
- Glyphs are `─ □ ▫ ✕`, limited to what the embedded JetBrains Mono has.
- The layout and painting code is platform-neutral and unit-tested on Linux.

**The logo**
- The real icon (`icon_256x256.png`), not cells: `logo::LogoPostProcessor` wraps
  the grid's blit (at first `ratatui-wgpu`'s default one) and draws one alpha-blended textured quad after it.
- It is area-resampled on the CPU to 80% of the row height and read texel-for-pixel, so it
  stays crisp at every DPI. The flat square behind the icon's rounded tile is flood-filled to
  transparent so it sits on any theme.

**What gives up the columns: the insets contract**
- Before each frame the GUI asks for `TitleBarInsets { left, right }` (logo, buttons) through
  `GuiApplication::set_title_bar_insets`; after rendering, `title_bar_kept` answers with a
  `TitleBarKept`: which were kept free, and the row-0 spans that must not drag. No right inset, no integration (system frame); no left inset, no logo.
- The editor decides in `view::shell::title_bar::place`, from what is on the first row:
  - the **menu bar** when shown: it starts and ends that many columns in. Shown only
    transiently (Alt with the bar hidden), it takes them only if the row under it could
    have, so opening a menu never switches the window between its two frames;
  - otherwise the **tab strips** of the grid's top-left and top-right panes (one pane can be
    both; a maximized pane is both), and the **sidebar's first header** on its side;
  - the **dock** always owns the left end, so there is no logo while it is shown;
  - a corner pane too narrow for its inset beside its □ × cluster and a few columns of tabs
    gives up nothing (sized with the layout's own `split_rect_ext`).
- That answer's `no_drag` names row-0 spans whose blank cells still take clicks (the dock,
  the sidebar header); they never become caption.
- Menu bar and tab bar both hidden, or a placeholder page: no strip can make room, so the
  window keeps its system caption.

**When it is on**
- Whenever the editor keeps the right inset free (above). Off in fullscreen and when the window
  is too narrow for the logo, the buttons and ten columns of content.
- `FRESH_GUI_SYSTEM_TITLE_BAR=1` opts out.

**Theme**
- `DWMWA_USE_IMMERSIVE_DARK_MODE` follows the editor theme
  (`GuiApplication::prefers_dark_chrome`), so the border, shadow and any system caption match it.

**Follow-ups, in order**
1. A `editor.gui_title_bar = "integrated" | "system"` setting replacing the env var. It needs a
   schema regeneration.
2. Collapse the menu to "≡" when it no longer fits between the insets (VS Code's behavior
   when narrow); today the labels clip at the buttons' edge.
3. Dim the caption when the window is inactive (`Focused(false)`). This is Windows 11 title bar
   guidance.
4. Show the file/workspace title centered in the drag area.
5. Real caption glyphs: load `SegoeIcons.ttf` (Windows 11) or `segmdl2.ttf` (Windows 10) from
   `C:\Windows\Fonts` at runtime as a fallback font, using U+E921/E922/E923/E8BB. This needs
   runtime font loading in the renderer (`fresh-gui/src/renderer`). The fonts are not redistributable, so never bundle them.
6. Windows 10's missing 1 px top border: Windows Terminal's
   `DwmExtendFrameIntoClientArea(top)` + alpha-0 row trick.
7. Leave 2 px at an auto-hide taskbar's edge when maximized (`SHAppBarMessage(ABM_GETAUTOHIDEBAREX)`),
   as Windows Terminal does.
8. Answer `WM_GETOBJECT(OBJID_TITLEBAR)` so UI Automation doesn't expose phantom system caption
   buttons, as GPUI does. Do this with the AccessKit work (§4.7).

**Known limitation:** the caption is one cell row tall (~17–20 px at 100%), not the 32 px of the
Windows guidance. The renderer (then `ratatui-wgpu`) cannot offset or pad the grid by a sub-cell amount. WezTerm's
integrated buttons have the same constraint.

### 4.2 Installer — **must**

Ship a **per-user Inno Setup installer**, exactly the model VS Code and Zed converged on:

- **Installer settings:**
  - `PrivilegesRequired=lowest`, installing into `%LOCALAPPDATA%\Programs\Fresh` (no UAC).
  - `ArchitecturesAllowed=x64compatible` or `arm64`. Plain `x64` refuses to run on Arm.
  - Inno Setup 7.1.x, with `SignedUninstaller=yes`.
- **Payload:** `fresh.exe` (GUI), `fresh.com` (console shim), `bin\fresh.cmd` plus a `bin\fresh`
  sh shim for Git Bash/WSL, and `install-receipt.toml` with `channel = "installer"`.
- **Tasks:**
  - Start Menu shortcut with the AUMID `dev.getfresh.Fresh` (`AppUserModelID:` on the
    `[Icons]` entry).
  - Optional user PATH (`ChangesEnvironment=yes`).
  - Optional file associations (§4.5).
  - Desktop icon off by default.
- **Uninstall entry:** in HKCU, with `DisplayVersion` rewritten on every self-update. Obsidian's
  stale DisplayVersion is a known winget breaker.
- **Builds:** add `aarch64-pc-windows-msvc` to `gui-builds.yml` (Tier 1 since Rust 1.91).
- **winget:** publish the installer as `InstallerType: inno`, `Scope: user`, with
  **`RequireExplicitUpgrade: true`**. Keep the zip manifest as the portable variant.
- MSI (WiX v7) only if enterprise users ask. cargo-wix still targets WiX v3.

### 4.3 Auto-update — **must**

Keep `fresh-update` as the engine. None of the alternatives verifies GitHub attestations, which
this engine does fail-closed:
- Velopack 1.2 needs .NET for `vpk`, and hash-verifies only.
- `tauri-plugin-updater` is tied to Tauri.
- `self_update` and axoupdater have no attestation checks.

A single-exe app also doesn't need Zed's multi-file swap helper. Changes:

1. **GUI flavor in the engine (fixes the bug in §2):**
   - `UpdateOptions` gains a flavor (`Terminal` | `Gui`), set by the editor from
     `cfg(feature = "gui")`.
   - For `Gui` on Windows, fetch `fresh-gui-<triple>.zip`, extract `fresh-gui.exe` and also swap
     the sibling `fresh-gui.com`.
   - The GUI zip gets its own receipt (`asset = "fresh-gui-<triple>.zip"`).
   - `verify-release-assets.sh` checks its checksum and attestation like the terminal archives.
2. **Installer channel:** self-contained. The engine does a background download, verifies the
   SHA-256 sidecar and attestation, renames the running exe aside, writes the new one, and
   updates the HKCU `DisplayVersion`. The app shows "Restart to update".
3. **Housekeeping and rollback:** delete `*.old` on the next launch, retrying while another
   instance holds it. Run a first-launch health check that restores `.old` if the new exe fails
   to reach its first frame.
4. **GUI UX:**
   - The existing update popup already drives `fresh --cmd update` as a child.
   - In the GUI, show a non-modal "Fresh X.Y is ready — Restart" notice instead of terminal
     output.
   - Add "Help → Check for Updates…".
   - Never prompt on a failed check.
5. **Optional:** check the new exe's Authenticode signature with `WinVerifyTrust` once releases
   are signed (§4.4), in addition to the attestation.

`winget`, `scoop` and `choco` installs keep deferring to their package manager. Self-updating them
would leave the manager's recorded version stale.

### 4.4 Code signing — **must**

Unsigned binaries hit the SmartScreen wall, and Smart App Control blocks them outright.

- **Artifact Signing** ($9.99/month) if the project can enroll: individuals in the US or Canada,
  or an organization in an eligible country.
- Otherwise **SignPath Foundation**: free for OSS, but the publisher shown is "SignPath
  Foundation".
- Sign `fresh.exe`, `fresh.com`, the installer and the uninstaller, and timestamp all of them.
- Expect weeks of SmartScreen reputation building either way; EV no longer shortcuts it.
- Never pack binaries with UPX. Submit Defender false positives through the WDSI developer
  portal.

### 4.5 Shell integration — *should*

**File associations.** Behind an opt-in installer task:
- `HKCU\Software\Classes\.<ext>\OpenWithProgids` pointing at per-extension `Fresh.<ext>`
  ProgIDs, each with an icon, the AUMID and `shell\open\command`.
- `Applications\fresh.exe\SupportedTypes`.
- `RegisteredApplications` + `Capabilities` so Fresh appears in Default apps.
- Never write `UserChoice`. Notify the shell with `SHChangeNotify(SHCNE_ASSOCCHANGED)`.

**"Open with Fresh".**
- Windows 10: classic `HKCU\Software\Classes\*\shell` and `Directory\shell` verbs.
- Windows 11 top-level menu: an `IExplorerCommand` DLL in a signed sparse package. Zed's
  `explorer_command_injector` crate is the template. Point the external location at a folder
  holding only the DLL, as VS Code does, so `fresh.exe` gets no package identity.

**Jump List.**
- `SHAddToRecentDocs` on open, which works once the ProgID exists.
- A "New Window" task via `ICustomDestinationList`.

### 4.6 Console and single instance — *should*

- **Console:** keep the `.com` shim for now. When Windows 11 24H2 becomes the floor, ship one
  console-subsystem exe with `<consoleAllocationPolicy>detached</consoleAllocationPolicy>`.
- **Single instance:**
  - A named mutex plus a per-user named pipe: put the user SID in the name, set
    `PIPE_REJECT_REMOTE_CLIENTS`, and use a user-only DACL.
  - A second launch sends its files and exits.
  - The launcher calls `AllowSetForegroundWindow(pid)` first, so the running window may come to
    the front.
  - The editor already has a local control socket for nested launches; reuse it if it can be
    made per-user and discoverable.

### 4.7 Text, input, accessibility — *should*

**HiDPI.** Handle `ScaleFactorChanged` by resizing the font to the monitor's scale; today the cell
size is fixed in pixels. This is `PRODUCTIZATION_PLAN.md` Phase 7.

**Font fallback.** Ask DirectWrite for the system fallback (`IDWriteFontFallback::MapCharacters`)
for glyphs JetBrains Mono lacks: CJK, Segoe UI Emoji, Segoe Fluent Icons.

**IME.**
- Call `set_ime_allowed(true)` and `set_ime_cursor_area` on every caret move.
- Test Japanese, Chinese and Korean IMEs, the Win+. emoji panel and Win+V clipboard history.

**System settings.** Follow high contrast (`SPI_GETHIGHCONTRAST`), caret blink time and animation
settings, and re-read them on `WM_SETTINGCHANGE`.

**Accessibility.**
- `accesskit_winit` 0.34 supports winit 0.30. Expose the menu, tabs and dialogs first, then the
  text area through the UIA Text pattern.
- `accesskit_windows` implements Text/TextRange but not TextEdit.

### 4.8 Smaller items

- **Native file dialogs:** `rfd`, parented to the window.
- **Drag and drop:** winit `DroppedFile`.
- **Portable mode:** a `data\` folder beside the exe keeps everything local (VS Code's
  convention).
- **Release hygiene:** `cargo-auditable` and a CycloneDX SBOM per release.

---

## 5. Roadmap

| Step | Contents | Unblocks |
|---|---|---|
| 1 *(this change)* | Integrated title bar, dark frame, `longPathAware`, Windows GUI smoke workflow | — |
| 2 | Engine GUI flavor + GUI zip receipt + release checks (§4.3.1), arm64 GUI build | Safe self-update for the GUI zip |
| 3 | Signing (§4.4) — owner action, multi-week lead time; start now | 4, sparse package |
| 4 | Inno installer + `installer` channel + winget `inno` manifest (§4.2, §4.3.2–4) | "Download, install, auto-update" |
| 5 | Title bar follow-ups 1–4, HiDPI font scaling, IME cursor area | Polish |
| 6 | File associations, single instance, Jump List, classic context menu | Shell-native |
| 7 | Windows 11 context menu (sparse package), AccessKit, DirectWrite fallback | Parity with VS Code/Zed |

---

## 6. Testing on Windows

**What CI checks.** `.github/workflows/windows-gui-smoke.yml` runs
`scripts/windows-gui-smoke.ps1` on `windows-latest` for pull requests that touch the GUI. It
launches `fresh --gui`, then:
- checks that the client area starts at the window top;
- reads `WM_NCHITTEST` answers down and across the menu row: `HTTOP` at the edge, `HTCAPTION` on
  the background, close/maximize/minimize from the right, `HTCLIENT` on "File";
- maximizes and restores through the caption button, checking the maximized first row is on
  screen and that there is no top resize edge while maximized;
- closes the editor through the close button;
- repeats with `FRESH_GUI_SYSTEM_TITLE_BAR=1` to check the system caption is back.

Screenshots and the editor's logs are uploaded as an artifact.

**What it can't check.** The Snap Layouts flyout itself (a shell UI on Windows 11 client SKUs),
Windows 10 visuals, mixed-DPI moves and Narrator. Check those by hand on a VM before a release.
Windows Sandbox's `wsb` CLI (24H2) can script a clean-install check once the installer exists.

---

## 7. Sources

- Snap Layouts for desktop apps: https://learn.microsoft.com/en-us/windows/apps/desktop/modernize/ui/apply-snap-layout-menu
- Custom window frame with DWM: https://learn.microsoft.com/en-us/windows/win32/dwm/customframe
- Title bar design: https://learn.microsoft.com/en-us/windows/apps/design/basics/titlebar-design
- DWM window attributes: https://learn.microsoft.com/en-us/windows/win32/api/dwmapi/ne-dwmapi-dwmwindowattribute
- winit Snap Layouts issue: https://github.com/rust-windowing/winit/issues/3884
- Windows Terminal frame: https://github.com/microsoft/terminal/blob/main/src/cascadia/WindowsTerminal/NonClientIslandWindow.cpp
- GPUI (Zed) Windows events: https://github.com/zed-industries/gpui/blob/main/crates/gpui_platform_windows/src/events.rs
- WezTerm Windows window: https://github.com/wezterm/wezterm/blob/main/window/src/os/windows/window.rs
- Zed installer and updater: https://raw.githubusercontent.com/zed-industries/zed/main/crates/zed/resources/windows/zed.iss, https://raw.githubusercontent.com/zed-industries/zed/main/crates/auto_update_helper/src/updater.rs
- VS Code on Windows: https://code.visualstudio.com/docs/setup/windows, https://github.com/microsoft/inno-updater
- Inno Setup 7: https://jrsoftware.org/files/is7-whatsnew.htm
- winget manifest (`RequireExplicitUpgrade`): https://raw.githubusercontent.com/microsoft/winget-pkgs/master/doc/manifest/schema/1.12.0/installer.md
- Windows app update orchestration: https://techcommunity.microsoft.com/blog/windows-itpro-blog/introducing-a-unified-future-for-app-updates-on-windows/4416354
- Artifact Signing: https://learn.microsoft.com/en-us/azure/artifact-signing/quickstart, https://learn.microsoft.com/en-us/azure/artifact-signing/faq
- SmartScreen reputation: https://learn.microsoft.com/en-us/windows/apps/package-and-deploy/smartscreen-reputation
- Smart App Control signing: https://learn.microsoft.com/en-us/windows/apps/develop/smart-app-control/code-signing-for-smart-app-control
- SignPath Foundation: https://signpath.org/terms
- MSIX distribution choices: https://learn.microsoft.com/en-us/windows/apps/package-and-deploy/choose-distribution-path
- Sparse packages: https://learn.microsoft.com/en-us/windows/apps/desktop/modernize/grant-identity-to-nonpackaged-apps
- File Explorer integration: https://learn.microsoft.com/en-us/windows/apps/desktop/modernize/integrate-packaged-app-with-file-explorer
- Console allocation policy: https://learn.microsoft.com/en-us/windows/console/console-allocation-policy
- Long paths: https://learn.microsoft.com/en-us/windows/win32/fileio/maximum-file-path-limitation
- AccessKit Windows adapter: https://docs.rs/crate/accesskit_windows/0.35.3/source/src/node.rs
- Velopack: https://docs.velopack.io/getting-started/rust
