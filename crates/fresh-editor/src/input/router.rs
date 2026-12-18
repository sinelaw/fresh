//! Editor-free decision core for key routing.
//!
//! This module holds the *decision* half of the input pipeline: pure
//! functions that take only the narrow inputs they need — the key event,
//! the [`KeybindingResolver`], and small read-only views of relevant
//! state — and return a decision value. They never see the `Editor`.
//!
//! The layering rule: `Editor` (in `app/input.rs`) is the high-level
//! imperative shell. It builds the views from live state, asks this
//! module what the key *means*, and then applies the effects the decision
//! names. Nothing in this module can mutate anything, which is what makes
//! each decision unit-testable without constructing an editor — see the
//! tests at the bottom of this file.
//!
//! The same split already exists for overlay focus (`app/overlay.rs`
//! builds a `Layer` list; pure functions decide precedence); this module
//! extends the pattern to key routing.

use crate::input::keybindings::{Action, Key, KeyContext, KeySeq, KeybindingResolver};
use crossterm::event::{KeyCode, KeyEvent, KeyModifiers};

/// Convert a crossterm `KeyEvent` into the `KeyEventPayload` shape
/// delivered to plugin `editor.getNextKey()` callers.
///
/// `key` matches the naming used by `defineMode` bindings:
///   - named keys are lowercase (`"escape"`, `"enter"`, `"tab"`,
///     `"space"`, `"backspace"`, arrows, `"f1"`–`"f12"`, …)
///   - printable characters are returned as-is (`"a"`, `"!"`, `" "`)
///   - unsupported / unknown keys yield an empty `key` string
pub fn key_event_to_payload(ev: &KeyEvent) -> fresh_core::api::KeyEventPayload {
    let key = match ev.code {
        KeyCode::Char(c) => c.to_string(),
        KeyCode::Esc => "escape".to_string(),
        KeyCode::Enter => "enter".to_string(),
        KeyCode::Tab => "tab".to_string(),
        KeyCode::BackTab => "backtab".to_string(),
        KeyCode::Backspace => "backspace".to_string(),
        KeyCode::Delete => "delete".to_string(),
        KeyCode::Left => "left".to_string(),
        KeyCode::Right => "right".to_string(),
        KeyCode::Up => "up".to_string(),
        KeyCode::Down => "down".to_string(),
        KeyCode::Home => "home".to_string(),
        KeyCode::End => "end".to_string(),
        KeyCode::PageUp => "pageup".to_string(),
        KeyCode::PageDown => "pagedown".to_string(),
        KeyCode::Insert => "insert".to_string(),
        KeyCode::F(n) => format!("f{}", n),
        _ => String::new(),
    };
    fresh_core::api::KeyEventPayload {
        key,
        ctrl: ev.modifiers.contains(KeyModifiers::CONTROL),
        alt: ev.modifiers.contains(KeyModifiers::ALT),
        shift: ev.modifiers.contains(KeyModifiers::SHIFT),
        meta: ev.modifiers.contains(KeyModifiers::SUPER),
    }
}

/// A `getNextKey` payload spelled as one chord string, `"x"`, `"ctrl+x"`,
/// `"ctrl+alt+escape"`: the form a macro step stores it in. The inverse of
/// [`next_key_payload`].
pub fn next_key_chord(payload: &fresh_core::api::KeyEventPayload) -> String {
    let mut chord = String::new();
    for (held, name) in [
        (payload.ctrl, "ctrl"),
        (payload.alt, "alt"),
        (payload.shift, "shift"),
        (payload.meta, "meta"),
    ] {
        if held {
            chord.push_str(name);
            chord.push('+');
        }
    }
    chord.push_str(&payload.key);
    chord
}

/// Read a chord written by [`next_key_chord`] back into a payload. What is
/// left once the modifier prefixes are taken off is the key, so a key that is
/// itself `+` survives (`"ctrl++"`).
pub fn next_key_payload(chord: &str) -> fresh_core::api::KeyEventPayload {
    let mut payload = fresh_core::api::KeyEventPayload {
        key: String::new(),
        ctrl: false,
        alt: false,
        shift: false,
        meta: false,
    };
    let mut rest = chord;
    loop {
        let flag = if let Some(r) = rest.strip_prefix("ctrl+") {
            rest = r;
            &mut payload.ctrl
        } else if let Some(r) = rest.strip_prefix("alt+") {
            rest = r;
            &mut payload.alt
        } else if let Some(r) = rest.strip_prefix("shift+") {
            rest = r;
            &mut payload.shift
        } else if let Some(r) = rest.strip_prefix("meta+") {
            rest = r;
            &mut payload.meta
        } else {
            break;
        };
        *flag = true;
    }
    payload.key = rest.to_string();
    payload
}

/// The chord built from what the key types on this layout, if the keymap
/// binds it. `None` when there is no distinct layout character, or when
/// nothing is bound to it and the physical chord should be used instead.
///
/// A chord is both a physical key plus modifiers (`Ctrl+Shift+7`) and the
/// character that key types (`&` on a US layout, `/` on a German one). The
/// parser reports both when they disagree — see
/// [`fresh_input_parser::KeyPress`] — because neither is right on its own.
/// **The keymap decides**: the layout reading is used only if something is
/// actually bound to it.
pub fn layout_reading(
    press: &fresh_input_parser::KeyPress,
    kb: &KeybindingResolver,
    context: KeyContext,
) -> Option<(KeyCode, KeyModifiers)> {
    let layout_char = match press.layout_char {
        Some(c) => c,
        // A Ctrl/Alt chord on a Hebrew or Arabic layout from a terminal that
        // reports no base-layout key: the key's US-layout letter, from the
        // standard layouts, so Ctrl+ש is Ctrl+A.
        None if press
            .modifiers
            .intersects(KeyModifiers::CONTROL | KeyModifiers::ALT) =>
        {
            match press.code {
                KeyCode::Char(c) if !c.is_ascii() => fresh_core::bidi::us_key_for(c)?,
                _ => return None,
            }
        }
        None => return None,
    };
    // Shift is spent producing the character, so it is not part of the
    // chord built from it: the German `/` is `ctrl+/`, not `ctrl+shift+/`.
    let modifiers = press.modifiers - KeyModifiers::SHIFT;
    let code = KeyCode::Char(layout_char);
    let action = kb.resolve(&KeyEvent::new(code, modifiers), context);
    // `InsertChar` is the resolver's "nothing bound, just type it" answer.
    // Typing is the physical key's job, not this reading's.
    match action {
        Action::None | Action::InsertChar(_) => None,
        _ => Some((code, modifiers)),
    }
}

/// The reading of a Ctrl+J the editor should act on: Enter, unless something
/// wants Ctrl+J itself. `None` keeps the key as it came. Ctrl+Alt+J, which
/// is ESC LF, is likewise Alt+Enter.
///
/// Only something *binding* the key keeps it
/// ([`KeybindingResolver::binds_key`]), not the keymap merely typing it: on
/// Windows Ctrl+Alt+<char> resolves to typed text, since crossterm and the
/// GUI report AltGr that way
/// ([`crate::input::keybindings::is_text_input_modifier`]). This reading is
/// only asked of keys the input parser produced (`Editor::handle_key_press`),
/// and there — Windows included, whose console is read in VT input mode —
/// AltGr text arrives as the character it types, so a Ctrl+Alt+J can only
/// be ESC LF.
///
/// Ctrl+J is LF. The parser reports a raw LF as Ctrl+J so a program in the
/// integrated terminal can tell it from Enter's CR (sinelaw/fresh#3169), but
/// to the editor it has always been a second Enter — a newline in the buffer,
/// confirm in a prompt — and no built-in keymap binds it. So it is read as
/// Enter except where it is going to a terminal's child (the `Terminal`
/// context forwards it as 0x0A), where it continues a chord, or where the
/// keymap or one of `modes` claims it: binds it (a `noop` too), or starts a
/// chord with it. `modes` are the ones the focused surface resolves keys
/// against (`Editor::focused_modes`): a mode the key never reaches — a
/// buffer's, under a prompt — has no say (sinelaw/fresh#3384). Asking only for a single-key action missed the last two:
/// a `noop` on Ctrl+J turned into Enter, and a `C-j …` chord could never
/// start because its first key arrived as Enter.
pub fn ctrl_j_reading(
    code: KeyCode,
    modifiers: KeyModifiers,
    kb: &KeybindingResolver,
    context: &KeyContext,
    chord_pending: bool,
    modes: &[&str],
) -> Option<(KeyCode, KeyModifiers)> {
    let ctrl = KeyModifiers::CONTROL;
    if code != KeyCode::Char('j') || (modifiers != ctrl && modifiers != ctrl | KeyModifiers::ALT) {
        return None;
    }
    if *context == KeyContext::Terminal || chord_pending {
        return None;
    }
    let event = KeyEvent::new(code, modifiers);
    let claimed = kb.binds_key(&event, context)
        || modes
            .iter()
            .any(|mode| kb.binds_key(&event, &KeyContext::Mode((*mode).to_string())));
    match claimed {
        true => None,
        false => Some((KeyCode::Enter, modifiers - ctrl)),
    }
}

/// Keybinding precedence for a key aimed at an *unfocused* popup: the
/// user's bound `popup_cancel` (default Esc) and `popup_focus` (default
/// Alt+T) keys must still take effect even though the popup isn't
/// claiming the keyboard.
///
/// `window_context` is the active window's own key context. `popup_focus`
/// lives in the Normal/FileExplorer context defaults (not Global) so a
/// user's own binding for the same key in those contexts wins at the same
/// precedence level. If the resolution there returns anything other than
/// `PopupFocus`, it's the user's override — let the normal dispatcher
/// handle it. Don't claim `popup_cancel` from Normal because Normal's
/// default `Esc` resolves to `remove_secondary_cursors`, which would
/// shadow the popup-dismiss intent here.
///
/// Callers are responsible for the state guards (a popup is visible and
/// unfocused, no higher modal owns the keyboard) — this function only
/// decides what the key *means* under those conditions.
pub fn unfocused_popup_action(
    window_context: KeyContext,
    kb: &KeybindingResolver,
    event: &KeyEvent,
) -> Option<Action> {
    let popup_focus_match = matches!(
        kb.resolve_in_context_only(event, window_context),
        Some(Action::PopupFocus),
    );
    if popup_focus_match {
        return Some(Action::PopupFocus);
    }

    // Fall back to the Popup context for `popup_cancel`. Esc (the default
    // `popup_cancel` binding) should still dismiss an unfocused popup even
    // though the popup itself isn't claiming the keyboard — that matches
    // every other popup-dismissal affordance in the editor.
    match kb.resolve_in_context_only(event, KeyContext::Popup) {
        Some(action @ (Action::PopupCancel | Action::PopupFocus)) => Some(action),
        _ => None,
    }
}

// **`completion_popup_action` went with the walk that called it.** It asked
// the keymap for the key as it arrived, from inside a stage the shell tree is
// offered the key before, so a binding it would have found could be swallowed
// ahead of it. `Editor::popup_keys` enumerates the same two actions out of the
// `completion` section instead and declares them on the open popup's layer.

/// Read-only view of the floating widget panel state that
/// [`widget_panel_key`] decides over. Built by the Editor from live
/// state; carries exactly what the decision needs and nothing else.
pub struct WidgetPanelView {
    /// The panel is non-modal — the left dock or a sidebar section: Esc
    /// blurs it and leaves it mounted, and an unbound shortcut blurs it and
    /// falls through to the editor. A centered modal cancels on Esc and
    /// swallows what it does not bind.
    pub non_modal: bool,
    /// The panel is mounted into a pane's buffer. Its widgets answer their
    /// keys like any panel's; everything they do not answer — Esc, an
    /// unbound chord, a function key — is the buffer's own route
    /// (`FallThrough`), because there is nothing to blur, cancel or
    /// swallow: the pane *is* the editor's content.
    pub pane: bool,
    /// The panel's currently focused widget key (previous render).
    pub focus_key: Option<String>,
    /// The focused widget is a Text input (clipboard chords belong to it).
    pub focused_widget_is_text: bool,
    /// The panel is a *page* (`WidgetPanelOptions::page`): a described
    /// document in a pane, over a mirror buffer whose caret is where the
    /// reader is.
    ///
    /// **A page binds no motion.** Its caret is the buffer's, so the arrows,
    /// the page keys and `Home`/`End` are the editor's own — resolved once,
    /// against the user's own keymap, by the machinery every other pane uses
    /// — and the page reads where the caret ended up (`page_follows_caret`).
    /// A page that named those keys itself re-implemented a fraction of that
    /// vocabulary and swallowed the rest: `Ctrl+PageDown` stopped switching
    /// tabs and `Ctrl+Up` stopped scrolling, because a claim is a claim
    /// whatever the modifier.
    ///
    /// A focused text field is the exception, and the reason is the same one:
    /// there the keys are the *field's*, and nothing above it wants them.
    pub page: bool,
}

/// What a key aimed at a floating widget panel means. The Editor executes
/// the named effect; `FallThrough` / `BlurUnconsumed` mean the key was
/// *not* consumed and continues down the normal dispatch pipeline.
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum WidgetKeyOutcome {
    /// Not the panel's at all: the key goes on to the editor's own
    /// keyboard unchanged. A pane-mounted panel's answer for what its
    /// widgets decline.
    FallThrough,
    /// Blur the panel and let the editor handle the key (a non-modal
    /// panel's Esc).
    Blur,
    /// Blur the panel and let the editor handle the key (dock-style
    /// unhandled shortcut: e.g. Ctrl+P should still open the palette).
    BlurUnconsumed,
    /// Esc default: fire a `cancel` widget_event at the focused widget,
    /// then unmount the panel.
    CancelAndUnmount,
    SmartKey(KeySeq),
    /// Feed a printable character to the focused TextInput.
    TextChar(char),
    /// Clipboard / selection chord for the focused Text widget.
    Paste,
    Copy,
    Cut,
    SelectAll,
    /// Consumed with no effect — the modal owns the input channel.
    Swallow,
}

/// Decide what a keystroke aimed at a mounted floating widget panel
/// means. Pure: reads the [`WidgetPanelView`] and the keymap, mutates
/// nothing. See the outcome variants for the effect vocabulary.
///
/// **This is a translation, not the order of precedence.** It names the
/// generic vocabulary every panel shares — the widget keys the kinds answer,
/// the characters a field types, and what an unbound chord does to a modal
/// versus a non-modal panel. `Editor::dispatch_widget_panel_key` then offers
/// the key to the focused control, then to the panel's plugin mode, and only
/// then applies the outcome named here.
pub fn widget_panel_key(
    view: &WidgetPanelView,
    kb: &KeybindingResolver,
    code: KeyCode,
    modifiers: KeyModifiers,
) -> WidgetKeyOutcome {
    use WidgetKeyOutcome::*;

    if code == KeyCode::Esc {
        // A pane's panel has nothing to leave: Esc is the buffer's.
        if view.pane {
            return FallThrough;
        }
        // A non-modal panel stays mounted: Esc leaves it.
        if view.non_modal {
            return Blur;
        }
        return CancelAndUnmount;
    }

    // **Reading, not editing a field**: a page whose caret is the buffer's,
    // with no text widget holding the keyboard. Every motion key belongs to
    // the editor there. See [`WidgetPanelView::page`].
    let reader = view.page && !view.focused_widget_is_text;

    // A modifier the vocabulary has no meaning for is masked off: the kinds
    // decline what they do not recognise, and the key would be swallowed.
    // `view::settings::live::key_name` masks the same way.
    const CARET: KeyModifiers = KeyModifiers::CONTROL.union(KeyModifiers::SHIFT);
    let widget_key = match code {
        KeyCode::Tab => Some(modifiers & KeyModifiers::SHIFT),
        KeyCode::BackTab | KeyCode::Enter => Some(KeyModifiers::NONE),
        // Ctrl deletes a word rather than a character (`Text::on_key`).
        KeyCode::Backspace | KeyCode::Delete => Some(modifiers & KeyModifiers::CONTROL),
        KeyCode::PageUp | KeyCode::PageDown if !reader => Some(KeyModifiers::NONE),
        KeyCode::Home
        | KeyCode::End
        | KeyCode::Left
        | KeyCode::Right
        | KeyCode::Up
        | KeyCode::Down
            if !reader =>
        {
            Some(modifiers & CARET)
        }
        _ => None,
    };
    if let Some(mods) = widget_key {
        return SmartKey(KeySeq::one(Key::new(code, mods)));
    }

    if let KeyCode::Char(c) = code {
        // Ctrl/Alt-modified chords with no mode binding: a centered
        // modal swallows them (it must not leak keys to global bindings
        // like Ctrl-P). The non-modal dock does the opposite — an
        // unhandled shortcut returns focus to the editor (blur) and
        // falls through so the editor handles it.
        if modifiers.intersects(KeyModifiers::CONTROL | KeyModifiers::ALT) {
            // Clipboard chords on a focused Text field belong to the
            // field, not the editor: Ctrl+V must paste into the field
            // (and Ctrl+A / Ctrl+C / Ctrl+X select/copy/cut its own
            // text). Resolve against the Normal context — the same
            // lookup the buffer-mounted widget routing uses.
            if view.focused_widget_is_text {
                let key_event = KeyEvent::new(code, modifiers);
                match kb.resolve(&key_event, KeyContext::Normal) {
                    Action::Paste => return Paste,
                    Action::Copy => return Copy,
                    Action::Cut => return Cut,
                    Action::SelectAll => return SelectAll,
                    _ => {}
                }
            }
            if view.pane {
                return FallThrough;
            }
            if view.non_modal {
                return BlurUnconsumed;
            }
            return Swallow;
        }
        let ch = if modifiers.contains(KeyModifiers::SHIFT) {
            c.to_uppercase().next().unwrap_or(c)
        } else {
            c
        };
        // Space is a special case on a focused Toggle / Button: the
        // convention is "Space activates the focused control", not
        // "insert a literal space". The smart-key dispatcher still
        // inserts " " as a char for a focused Text widget, so typing
        // spaces into text fields keeps working.
        if ch == ' ' {
            return SmartKey(KeySeq::one(Key::new(
                KeyCode::Char(' '),
                KeyModifiers::NONE,
            )));
        }
        return TextChar(ch);
    }

    // Any other keystroke (function keys, unhandled keycodes, …) is
    // swallowed — the modal is the exclusive owner of the input channel
    // until it unmounts. A pane's panel owns no channel: the key is the
    // buffer's.
    if view.pane {
        return FallThrough;
    }
    Swallow
}

/// Whether `key` — the widget-vocabulary key [`widget_panel_key`] named for
/// `code` + `modifiers` — is that key exactly, with no modifier masked off.
///
/// Only an exact key is offered to the focused control ahead of the panel's
/// mode: Ctrl+Enter reaches the vocabulary as Enter, and a text area handed
/// it first would type a newline where the plugin bound "submit". Shift on
/// `BackTab` is the one drop that loses nothing — the code already says it.
pub fn widget_key_is_exact(key: &KeySeq, code: KeyCode, modifiers: KeyModifiers) -> bool {
    let Some(k) = key.single() else {
        return false;
    };
    let dropped = modifiers.difference(k.mods());
    dropped.is_empty() || (code == KeyCode::BackTab && dropped == KeyModifiers::SHIFT)
}

/// Read-only view for [`should_dismiss_transient_popup`]: the state of the
/// topmost visible popup.
pub struct TransientPopupView {
    /// The popup is transient (hover, signature help) — dismissed on any
    /// key press rather than owning the keyboard.
    pub is_transient: bool,
    /// The popup currently has a text selection.
    pub has_selection: bool,
}

/// Whether a key press should dismiss the transient popup on screen.
///
/// Fires for both focused and unfocused popups: an unfocused hover popup
/// that floats over the buffer must still vanish when the user starts
/// typing — otherwise it lingers indefinitely because no key event
/// reaches it. Two exceptions:
///   - Ctrl+C while the popup has a selection (let the user copy first);
///   - the key resolves to `popup_focus` — the user is *transferring*
///     focus to the popup, and dismissing it first would close it before
///     its handler ever sees the focus action.
pub fn should_dismiss_transient_popup(
    view: &TransientPopupView,
    kb: &KeybindingResolver,
    context: KeyContext,
    event: &KeyEvent,
) -> bool {
    if !view.is_transient {
        return false;
    }
    let is_copy_key =
        event.code == KeyCode::Char('c') && event.modifiers.contains(KeyModifiers::CONTROL);
    if view.has_selection && is_copy_key {
        return false;
    }
    !matches!(kb.resolve(event, context), Action::PopupFocus)
}

/// Read-only view for [`mode_key_disposition`]: the mode-related state a
/// key is judged against while the editor buffer has focus.
pub struct ModeKeyView {
    /// The effective mode (buffer-local if present, else the window's
    /// editor mode, else the input mode) — virtual buffer modes must not be
    /// hijacked by either.
    pub effective_mode: Option<String>,
    /// The effective mode declares `allow_text_input` (e.g.
    /// search-replace-list): character keys are captured, other unbound
    /// keys are blocked.
    pub allows_text_input: bool,
    /// The read-only flag of the mode beneath the buffer's — the window's
    /// editor mode, else the editor-wide input mode — when one is active
    /// (e.g. vi-normal blocks all unbound keys when read-only).
    pub global_mode_read_only: Option<bool>,
}

/// What a key means under the active editor mode. The shell clears the
/// window's chord state whenever the disposition is anything but
/// [`ModeKeyDisposition::ChordPending`] (clearing an empty state is a
/// no-op, so this matches the abandoned-chord semantics).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ModeKeyDisposition {
    /// A mode chord completed or a mode binding resolved — run it.
    Run(Action),
    /// The key extends a pending chord — push it and wait.
    ChordPending,
    /// A text-input mode captures this character. Dispatched through
    /// the typed `dispatch_mode_text_input` lane (mode + char as
    /// structured fields); the legacy `mode_text_input@<mode>:<ch>`
    /// action-name encoding survives only for user keymaps that bound
    /// the string form, behind a deprecation warning.
    TextInput(char),
    /// A navigation key forwarded despite the text-input mode block: it
    /// resolves in the `Normal` context to the buffer's own motion.
    Forward(Action),
    /// Consumed with no effect (unbound key in a text-input or
    /// read-only mode).
    Block,
    /// No mode claims the key — continue down the pipeline.
    FallThrough,
}

/// The character this key event types, if it types one.
///
/// One definition for both places a mode can capture text, because two
/// hand-rolled copies of "is this typing" is how they drift. It defers
/// the modifier question to [`crate::input::keybindings::is_text_input_modifier`],
/// which is the editor's own answer and knows the case a bare
/// `!intersects(CONTROL | ALT)` gets wrong: on Windows crossterm reports
/// AltGr as Ctrl+Alt, so excluding Ctrl+Alt excludes `@ [ ] { }` on
/// German, French and Italian layouts — the characters those keyboards
/// need most.
fn typed_char(event: &KeyEvent) -> Option<char> {
    let KeyCode::Char(c) = event.code else {
        return None;
    };
    if !crate::input::keybindings::is_text_input_modifier(event.modifiers) {
        return None;
    }
    Some(if event.modifiers.contains(KeyModifiers::SHIFT) {
        c.to_uppercase().next().unwrap_or(c)
    } else {
        c
    })
}

/// Decide what a key means while an editor mode is active. Pure: the
/// same chord / binding / capture precedence the mode stage of
/// `Editor::handle_key` has always applied, minus the state mutations —
/// the shell applies those based on the returned disposition.
///
/// `chord_state` is the window's pending chord prefix.
pub fn mode_key_disposition(
    view: &ModeKeyView,
    chord_state: &[(KeyCode, KeyModifiers)],
    kb: &KeybindingResolver,
    event: &KeyEvent,
) -> ModeKeyDisposition {
    use crate::input::keybindings::ChordResolution;

    // **A focused text field's keys never reach here.** A panel's widgets
    // answer their keys through the widget router (`widget_panel_key`)
    // before the buffer's route is asked, and the panel's own keymap
    // (`view::shell::panel::Keymap`) lets a printable key through to a
    // focused field ahead of the mode's bindings. What arrives at this
    // stage is a key no widget took.
    if let Some(mode_name) = &view.effective_mode {
        let mode_ctx = KeyContext::Mode(mode_name.clone());
        match kb.resolve_chord(chord_state, event, mode_ctx.clone()) {
            ChordResolution::Complete(action) => return ModeKeyDisposition::Run(action),
            ChordResolution::Partial => return ModeKeyDisposition::ChordPending,
            ChordResolution::NoMatch => {}
        }
        // A chord is in flight: the mode's ui-fallthrough single-key
        // resolution must not claim the next key before the Normal-
        // context chord it extends has had its say. Without this, a plugin
        // mode (e.g. a non-read-only window mode) made C-x C-c abandon the pending C-x
        // and run the whitelisted Copy action instead ("Copied line"),
        // breaking every keymap chord whose second key resolves to a
        // ui-fallthrough action. Resolve the in-flight chord against
        // Normal first; only a NoMatch lets the mode's own single-key
        // stage run.
        if !chord_state.is_empty() {
            match kb.resolve_chord(chord_state, event, KeyContext::Normal) {
                ChordResolution::Complete(action) => return ModeKeyDisposition::Run(action),
                ChordResolution::Partial => return ModeKeyDisposition::ChordPending,
                ChordResolution::NoMatch => {}
            }
        }
        // Mode single-key resolution (custom > keymap > plugin defaults)
        //
        // **A `global` entry is not the mode's to claim** when the mode lets
        // unbound keys through to the buffer (issue #3858). The mode's chain
        // ends in `Global` like every chain, so without this a global menu
        // mnemonic (`Alt+F` → File menu) was claimed here and the buffer's
        // own `Normal` binding for the same key (`Alt+F` → word right on the
        // macOS keymap) never got a say — inverting the "global is the root
        // fallback, never a trump" rule (#2941) across the two stages. The
        // next stage resolves the buffer's context with `Global` still at the
        // end of its chain, so the global entry runs there when nothing more
        // specific claims the key. Modes that own the keyboard (text input,
        // read-only) block unbound keys below, so for them the global entry
        // still runs here, as before. In a composite buffer the deferred key
        // reaches the composite router (plain j/k/Tab/BackTab) before the
        // `CompositeBuffer` resolution — intended: the buffer's own surface
        // outranks a global entry there too.
        let mode_owns_keyboard = view.allows_text_input || view.global_mode_read_only == Some(true);
        if !mode_owns_keyboard && kb.resolves_via_global(event, &mode_ctx) {
            return ModeKeyDisposition::FallThrough;
        }
        let resolved = kb.resolve(event, mode_ctx);
        if resolved != Action::None {
            return ModeKeyDisposition::Run(resolved);
        }
    }

    // Handle unbound keys for modes that want to capture input.
    //
    // Buffer-local modes with allow_text_input (e.g. search-replace-list)
    // capture character keys and block other unbound keys. Buffer-local
    // modes WITHOUT allow_text_input (e.g. diff-view) let unbound keys
    // fall through to normal keybinding handling so that Ctrl+C, arrows,
    // etc. still work.
    if view.effective_mode.is_some() && view.allows_text_input {
        if let Some(ch) = typed_char(event) {
            return ModeKeyDisposition::TextInput(ch);
        }
        // Navigation is not the mode's to swallow.
        //
        // A mode declaring `allow_text_input` owns the keyboard, and
        // everything it did not name was blocked here. That made every
        // such page re-declare the whole navigation set — arrows, page
        // keys, Home/End — and hand each one back to the host through a
        // plugin handler, which is a lot of plumbing to arrive at the
        // behaviour the host already implements. The welcome screen had
        // nine such handlers; before they were written, Home and End
        // simply did nothing on it.
        //
        // So navigation resolves the way it would anywhere else: to the
        // focused text widget when there is one, and to the buffer
        // otherwise. Character keys are still captured above, and every
        // other unbound key is still blocked — a focused search field
        // must not let Ctrl+O through.
        // Plain navigation only. Shift+nav with no focused widget stays
        // blocked, as it was: extending a *buffer* selection is not what
        // a page like this is for, and widening that here would be a
        // behaviour change to every `allow_text_input` mode rather than
        // a fix to the one thing that was broken.
        let plain = !event
            .modifiers
            .intersects(KeyModifiers::SHIFT | KeyModifiers::ALT | KeyModifiers::CONTROL);
        // **Control is not plain.** It used to be — `plain` excluded only
        // Shift and Alt — and with a non-text widget focused (a results tree,
        // say) `Ctrl+Left` fell through here, resolved to `move_word_left`,
        // and moved the *panel document's* own cursor: a cursor nothing
        // draws, whose line and column the status bar then reported changing
        // under a keystroke that visibly did nothing at all. A focused field
        // gets its word-wise motion from `widget_panel_key`, which names the
        // chord `C-Left` for the kind to answer.
        let ctrl = event.modifiers.contains(KeyModifiers::CONTROL);
        let nav = matches!(
            event.code,
            KeyCode::Left
                | KeyCode::Right
                | KeyCode::Up
                | KeyCode::Down
                | KeyCode::Home
                | KeyCode::End
        );
        // **`Ctrl`+the page keys are not navigation-in-a-document.** They are
        // `prev_buffer` / `next_buffer` — switching tabs, which a reader
        // expects to work from anywhere, panel included.
        let page = matches!(event.code, KeyCode::PageUp | KeyCode::PageDown);
        if (plain && (nav || page)) || (ctrl && page) {
            let action = kb.resolve(event, KeyContext::Normal);
            if action != Action::None {
                return ModeKeyDisposition::Forward(action);
            }
        }

        return ModeKeyDisposition::Block;
    }

    // Global editor modes (e.g. vi-normal) block all unbound keys when
    // read-only.
    if view.global_mode_read_only == Some(true) {
        return ModeKeyDisposition::Block;
    }
    ModeKeyDisposition::FallThrough
}

/// Chord-then-single-key resolution against one context: the last stage
/// of the pipeline. `Chord` and `Resolved` are distinct because the
/// shell treats them differently (only a single-key resolution cancels
/// in-flight LSP requests).
#[derive(Debug, Clone, PartialEq, Eq)]
pub enum ChordDisposition {
    /// A chord sequence completed — run its action.
    Chord(Action),
    /// The key extends a pending chord — push it and wait.
    Pending,
    /// No chord matched — single-key resolution produced this action
    /// (possibly `Action::None`).
    Resolved(Action),
}

/// Resolve a key against `context`, chords first. The shell clears the
/// chord state on anything but [`ChordDisposition::Pending`] (an
/// abandoned prefix must not poison the next key).
pub fn chord_or_key(
    chord_state: &[(KeyCode, KeyModifiers)],
    kb: &KeybindingResolver,
    event: &KeyEvent,
    context: KeyContext,
) -> ChordDisposition {
    use crate::input::keybindings::ChordResolution;
    match kb.resolve_chord(chord_state, event, context.clone()) {
        ChordResolution::Complete(action) => ChordDisposition::Chord(action),
        ChordResolution::Partial => ChordDisposition::Pending,
        ChordResolution::NoMatch => ChordDisposition::Resolved(kb.resolve(event, context)),
    }
}

/// Whether performing `action` should cancel in-flight LSP requests.
/// Stale completions must not pop up after the user has moved on — but
/// the LSP actions themselves (and no-ops) obviously keep their own
/// requests alive.
pub fn cancels_pending_lsp(action: &Action) -> bool {
    !matches!(
        action,
        Action::LspCompletion
            | Action::LspGotoDefinition
            | Action::LspReferences
            | Action::LspImplementation
            | Action::LspHover
            | Action::CompletionAccept
            | Action::InsertTab
            | Action::None
    )
}

#[cfg(test)]
mod tests {

    #[test]
    fn a_next_key_chord_reads_back_as_the_same_payload() {
        let cases = [
            ("x", false, false, false, false),
            ("ctrl+x", true, false, false, false),
            ("ctrl+alt+shift+meta+escape", true, true, true, true),
            ("ctrl++", true, false, false, false),
            ("+", false, false, false, false),
        ];
        for (chord, ctrl, alt, shift, meta) in cases {
            let payload = next_key_payload(chord);
            assert_eq!(
                (payload.ctrl, payload.alt, payload.shift, payload.meta),
                (ctrl, alt, shift, meta),
                "{chord}"
            );
            assert_eq!(next_key_chord(&payload), chord);
        }
        assert_eq!(next_key_payload("ctrl++").key, "+");
    }

    use super::*;
    use crate::config::Config;

    /// A config pinned to the `default` keymap.
    ///
    /// These tests assert *keymap semantics* (what the router does with a
    /// chord the keymap binds to Copy/SelectAll/…), not host-OS defaults:
    /// `Config::default()` selects the `macos` keymap on macOS, where e.g.
    /// Ctrl+A is Home rather than SelectAll — deliberate on that platform,
    /// but it would make these assertions test the host instead of the
    /// router. Same pinning convention as the keybinding-resolver tests.
    fn config() -> Config {
        Config {
            active_keybinding_map: "default".into(),
            ..Config::default()
        }
    }

    fn resolver() -> KeybindingResolver {
        KeybindingResolver::new(&config())
    }

    fn event(code: KeyCode, modifiers: KeyModifiers) -> KeyEvent {
        KeyEvent::new(code, modifiers)
    }

    // `completion_action_requires_completion_popup` went with the function.
    // The gating it pinned — the `completion` section's bindings apply only
    // when the popup holding the keyboard is a completion list — is
    // `Editor::popup_keys`'s, which reads the *kind* to decide which sections
    // to enumerate, and `view::shell::popup::a_bound_key_runs_its_editor_action`
    // is where a bound key is shown reaching the popup.

    #[test]
    fn unfocused_popup_esc_resolves_to_cancel() {
        let kb = resolver();
        let esc = event(KeyCode::Esc, KeyModifiers::NONE);
        // Esc is popup_cancel in the Popup context; Normal's own Esc
        // (remove_secondary_cursors) must not shadow it.
        assert_eq!(
            unfocused_popup_action(KeyContext::Normal, &kb, &esc),
            Some(Action::PopupCancel)
        );
        // A key bound to neither popup_focus nor popup_cancel falls
        // through to the buffer.
        let char_a = event(KeyCode::Char('a'), KeyModifiers::NONE);
        assert_eq!(
            unfocused_popup_action(KeyContext::Normal, &kb, &char_a),
            None
        );
    }

    /// An unbound Ctrl+J is read as Enter, except where it goes to a
    /// terminal's child or something binds it.
    #[test]
    fn ctrl_j_reads_as_enter_unless_terminal_or_bound() {
        let (j, ctrl) = (KeyCode::Char('j'), KeyModifiers::CONTROL);
        let enter = Some((KeyCode::Enter, KeyModifiers::NONE));
        let mut kb = resolver();
        for context in [KeyContext::Normal, KeyContext::Prompt, KeyContext::Popup] {
            assert_eq!(ctrl_j_reading(j, ctrl, &kb, &context, false, &[]), enter);
        }
        // The terminal forwards it to its child as LF (0x0A).
        assert_eq!(
            ctrl_j_reading(j, ctrl, &kb, &KeyContext::Terminal, false, &[]),
            None
        );
        // The second key of a chord in progress.
        assert_eq!(
            ctrl_j_reading(j, ctrl, &kb, &KeyContext::Normal, true, &[]),
            None
        );
        // Ctrl+Alt+J (ESC LF) is Alt+Enter, Windows included: there the
        // keymap would type it (Ctrl+Alt is AltGr to it), which is not a
        // binding.
        for context in [KeyContext::Normal, KeyContext::Prompt] {
            assert_eq!(
                ctrl_j_reading(j, ctrl | KeyModifiers::ALT, &kb, &context, false, &[]),
                Some((KeyCode::Enter, KeyModifiers::ALT))
            );
        }
        // Only Ctrl+J itself.
        for (code, mods) in [
            (j, KeyModifiers::NONE),
            (j, ctrl | KeyModifiers::SHIFT),
            (KeyCode::Char('k'), ctrl),
        ] {
            assert_eq!(
                ctrl_j_reading(code, mods, &kb, &KeyContext::Normal, false, &[]),
                None
            );
        }
        // A mode chord that starts with it holds it for the chord.
        let chord_mode = KeyContext::Mode("chorded".to_string());
        kb.load_plugin_chord_default(
            chord_mode,
            vec![(j, ctrl), (KeyCode::Char('k'), ctrl)],
            Action::SelectAll,
        );
        assert_eq!(
            ctrl_j_reading(j, ctrl, &kb, &KeyContext::Normal, false, &["chorded"]),
            None
        );
        // So does a `noop` that disables it.
        let quiet = KeyContext::Mode("quiet".to_string());
        kb.load_plugin_default(quiet, j, ctrl, Action::None);
        assert_eq!(
            ctrl_j_reading(j, ctrl, &kb, &KeyContext::Normal, false, &["quiet"]),
            None
        );
        // A mode that binds it (merge_conflict's `C-j`) keeps it.
        let mode = KeyContext::Mode("merge-conflict".to_string());
        kb.load_plugin_default(mode, j, ctrl, Action::MoveDown);
        assert_eq!(
            ctrl_j_reading(
                j,
                ctrl,
                &kb,
                &KeyContext::Normal,
                false,
                &["merge-conflict"]
            ),
            None
        );
        assert_eq!(
            ctrl_j_reading(j, ctrl, &kb, &KeyContext::Normal, false, &["other"]),
            enter
        );
    }

    #[test]
    fn layout_reading_only_when_bound() {
        let kb = resolver();
        // German layout: Ctrl+Shift+7 types `/` → the layout reading is
        // ctrl+/, which the default map binds (toggle_comment), so it wins.
        let press = fresh_input_parser::KeyPress::with_layout_char(
            event(
                KeyCode::Char('7'),
                KeyModifiers::CONTROL | KeyModifiers::SHIFT,
            ),
            Some('/'),
        );
        assert_eq!(
            layout_reading(&press, &kb, KeyContext::Normal),
            Some((KeyCode::Char('/'), KeyModifiers::CONTROL))
        );
        // No distinct layout character → no layout reading.
        let plain =
            fresh_input_parser::KeyPress::new(event(KeyCode::Char('a'), KeyModifiers::NONE));
        assert_eq!(layout_reading(&plain, &kb, KeyContext::Normal), None);
    }

    /// Esc leaves a non-modal panel mounted and blurs it; on a centered
    /// modal it cancels and unmounts. A panel's own Esc — the dock's
    /// "back to the list from the filter" — is its keymap's, on the tree,
    /// and never reaches here.
    #[test]
    fn esc_blurs_a_non_modal_panel_and_cancels_a_modal() {
        let kb = resolver();
        let view = |non_modal: bool| WidgetPanelView {
            non_modal,
            pane: false,
            focus_key: Some("sessions".to_string()),
            focused_widget_is_text: false,
            page: false,
        };
        assert_eq!(
            widget_panel_key(&view(true), &kb, KeyCode::Esc, KeyModifiers::NONE),
            WidgetKeyOutcome::Blur
        );
        assert_eq!(
            widget_panel_key(&view(false), &kb, KeyCode::Esc, KeyModifiers::NONE),
            WidgetKeyOutcome::CancelAndUnmount
        );
    }

    #[test]
    fn modal_swallows_chords_a_non_modal_panel_blurs_through() {
        let kb = resolver();
        let mk = |non_modal| WidgetPanelView {
            non_modal,
            pane: false,
            focus_key: None,
            focused_widget_is_text: false,
            page: false,
        };
        let ctrl_p = (KeyCode::Char('p'), KeyModifiers::CONTROL);
        // A centered modal must not leak Ctrl+P to the palette…
        assert_eq!(
            widget_panel_key(&mk(false), &kb, ctrl_p.0, ctrl_p.1),
            WidgetKeyOutcome::Swallow
        );
        // …the non-modal dock blurs and lets the editor have it.
        assert_eq!(
            widget_panel_key(&mk(true), &kb, ctrl_p.0, ctrl_p.1),
            WidgetKeyOutcome::BlurUnconsumed
        );
    }

    /// A modifier the vocabulary has no meaning for is masked off.
    #[test]
    fn a_key_carries_only_the_modifiers_its_vocabulary_distinguishes() {
        let kb = resolver();
        let view = WidgetPanelView {
            non_modal: true,
            pane: true,
            focus_key: Some("lst".to_string()),
            focused_widget_is_text: false,
            page: false,
        };
        let press = |code, mods| match widget_panel_key(&view, &kb, code, mods) {
            WidgetKeyOutcome::SmartKey(seq) => seq.single().expect("one press"),
            other => panic!("{code:?} + {mods:?} was {other:?}"),
        };
        for code in [
            KeyCode::Left,
            KeyCode::Right,
            KeyCode::Up,
            KeyCode::Down,
            KeyCode::Home,
            KeyCode::End,
            KeyCode::Enter,
            KeyCode::PageUp,
            KeyCode::PageDown,
            KeyCode::Backspace,
            KeyCode::Delete,
        ] {
            assert_eq!(
                press(code, KeyModifiers::ALT),
                Key::new(code, KeyModifiers::NONE),
                "Alt+{code:?} should reach the kinds unmodified"
            );
        }
        assert_eq!(
            press(KeyCode::PageUp, KeyModifiers::SHIFT),
            Key::new(KeyCode::PageUp, KeyModifiers::NONE)
        );
        assert_eq!(
            press(KeyCode::Enter, KeyModifiers::CONTROL | KeyModifiers::SHIFT),
            Key::new(KeyCode::Enter, KeyModifiers::NONE)
        );
        assert_eq!(
            press(
                KeyCode::Backspace,
                KeyModifiers::CONTROL | KeyModifiers::ALT
            ),
            Key::new(KeyCode::Backspace, KeyModifiers::CONTROL)
        );
        assert_eq!(
            press(KeyCode::Left, KeyModifiers::CONTROL | KeyModifiers::ALT),
            Key::new(KeyCode::Left, KeyModifiers::CONTROL)
        );
    }

    /// A pane-mounted panel's widgets answer their keys like the dock's;
    /// what they decline is the buffer's own route, with nothing to blur,
    /// cancel or swallow.
    #[test]
    fn a_panes_panel_hands_what_its_widgets_decline_to_the_buffer() {
        let kb = resolver();
        let view = WidgetPanelView {
            non_modal: true,
            pane: true,
            focus_key: Some("lst".to_string()),
            focused_widget_is_text: false,
            page: false,
        };
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Down, KeyModifiers::NONE),
            WidgetKeyOutcome::SmartKey(KeySeq::one(Key::new(KeyCode::Down, KeyModifiers::NONE)))
        );
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Right, KeyModifiers::SHIFT),
            WidgetKeyOutcome::SmartKey(KeySeq::one(Key::new(KeyCode::Right, KeyModifiers::SHIFT))),
            "a caret key carries its modifiers to the kind"
        );
        assert_eq!(
            widget_panel_key(
                &view,
                &kb,
                KeyCode::Left,
                KeyModifiers::CONTROL | KeyModifiers::SHIFT
            ),
            WidgetKeyOutcome::SmartKey(KeySeq::one(Key::new(
                KeyCode::Left,
                KeyModifiers::CONTROL | KeyModifiers::SHIFT
            )))
        );
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Esc, KeyModifiers::NONE),
            WidgetKeyOutcome::FallThrough
        );
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Char('p'), KeyModifiers::CONTROL),
            WidgetKeyOutcome::FallThrough
        );
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::F(2), KeyModifiers::NONE),
            WidgetKeyOutcome::FallThrough
        );
    }

    /// Issue #3858: a window editor mode must not claim a *global* binding
    /// (a menu mnemonic) ahead of the buffer's own `Normal` binding for the
    /// same key. On the macOS keymap `Alt+F` is `move_word_right` in
    /// `normal` and `menu_open File` in `global`; with a mode such as the
    /// old `markdown-source` active the mode stage used to return the menu.
    #[test]
    fn window_mode_does_not_claim_a_global_mnemonic_over_normal() {
        let kb = KeybindingResolver::new(&Config {
            active_keybinding_map: "macos".into(),
            ..Config::default()
        });
        let alt_f = event(KeyCode::Char('f'), KeyModifiers::ALT);
        // The buffer's own resolution is the word motion.
        assert_eq!(
            kb.resolve(&alt_f, KeyContext::Normal),
            Action::MoveWordRight
        );
        let view = ModeKeyView {
            effective_mode: Some("some-window-mode".to_string()),
            allows_text_input: false,
            global_mode_read_only: Some(false),
        };
        assert_eq!(
            mode_key_disposition(&view, &[], &kb, &alt_f),
            ModeKeyDisposition::FallThrough,
            "the global menu mnemonic must defer to the Normal stage"
        );
        // A mnemonic with no Normal binding still reaches its global entry:
        // the mode stage defers, and the Normal stage's chain ends in Global.
        let alt_v = event(KeyCode::Char('v'), KeyModifiers::ALT);
        assert_eq!(
            mode_key_disposition(&view, &[], &kb, &alt_v),
            ModeKeyDisposition::FallThrough
        );
        assert!(matches!(
            kb.resolve(&alt_v, KeyContext::Normal),
            Action::MenuOpen(_)
        ));
    }

    /// The other side of #3858: a mode that owns the keyboard (text input)
    /// blocks keys it does not handle, so a global binding must still run
    /// from the mode stage or it would become unreachable.
    #[test]
    fn text_input_mode_still_runs_global_bindings() {
        let kb = resolver();
        let view = ModeKeyView {
            effective_mode: Some("search-replace-list".to_string()),
            allows_text_input: true,
            global_mode_read_only: None,
        };
        assert!(matches!(
            mode_key_disposition(
                &view,
                &[],
                &kb,
                &event(KeyCode::Char('f'), KeyModifiers::ALT)
            ),
            ModeKeyDisposition::Run(Action::MenuOpen(_))
        ));
    }

    #[test]
    fn text_input_mode_captures_plain_chars_and_blocks_chords() {
        let kb = resolver();
        let view = ModeKeyView {
            effective_mode: Some("search-replace-list".to_string()),
            allows_text_input: true,
            global_mode_read_only: None,
        };
        // Plain characters feed the mode's text input (Shift upcases).
        assert_eq!(
            mode_key_disposition(
                &view,
                &[],
                &kb,
                &event(KeyCode::Char('a'), KeyModifiers::NONE)
            ),
            ModeKeyDisposition::TextInput('a')
        );
        assert_eq!(
            mode_key_disposition(
                &view,
                &[],
                &kb,
                &event(KeyCode::Char('a'), KeyModifiers::SHIFT)
            ),
            ModeKeyDisposition::TextInput('A')
        );
        // Chords and unbound named keys are blocked: a focused field's
        // clipboard chords never reach the mode (the widget router takes
        // them), and a page with no field must not let Ctrl+O through.
        assert_eq!(
            mode_key_disposition(
                &view,
                &[],
                &kb,
                &event(KeyCode::Char('c'), KeyModifiers::CONTROL)
            ),
            ModeKeyDisposition::Block
        );
        assert_eq!(
            mode_key_disposition(
                &view,
                &[],
                &kb,
                &event(KeyCode::Char('o'), KeyModifiers::CONTROL)
            ),
            ModeKeyDisposition::Block
        );
    }

    #[test]
    /// Ctrl+nav must not reach the buffer from a text-input mode.
    ///
    /// It used to count as "plain" — `plain` excluded only Shift and Alt — so
    /// `Ctrl+Left` in a mode like search-replace fell through to
    /// `kb.resolve(…, Normal)`, resolved to `move_word_left`, and moved the
    /// *panel document's* own cursor: a cursor nothing draws, whose line and
    /// column the status bar then reported changing under a keystroke that
    /// visibly did nothing at all. A focused field gets its word-wise motion
    /// from `widget_panel_key` instead, which names the chord for the kind.
    fn text_input_mode_keeps_ctrl_nav_off_the_buffer() {
        let kb = resolver();
        let view = ModeKeyView {
            effective_mode: Some("search-replace-list".to_string()),
            allows_text_input: true,
            global_mode_read_only: None,
        };
        for code in [
            KeyCode::Left,
            KeyCode::Right,
            KeyCode::Up,
            KeyCode::Down,
            KeyCode::Home,
            KeyCode::End,
        ] {
            assert_eq!(
                mode_key_disposition(&view, &[], &kb, &event(code, KeyModifiers::CONTROL)),
                ModeKeyDisposition::Block,
                "Ctrl+{code:?} must not reach the buffer from a text-input mode"
            );
        }
        // Plain navigation still forwards, which is what this arm exists for.
        assert!(matches!(
            mode_key_disposition(&view, &[], &kb, &event(KeyCode::Down, KeyModifiers::NONE)),
            ModeKeyDisposition::Forward(_)
        ));
        // And the page keys keep their Control: `Ctrl+PageUp` is
        // `prev_buffer` — switching tabs, not moving a cursor — and a reader
        // expects that from a panel too.
        let page_up = mode_key_disposition(
            &view,
            &[],
            &kb,
            &event(KeyCode::PageUp, KeyModifiers::CONTROL),
        );
        assert!(
            matches!(
                page_up,
                ModeKeyDisposition::Run(Action::PrevBuffer)
                    | ModeKeyDisposition::Forward(Action::PrevBuffer)
            ),
            "Ctrl+PageUp switches buffers and must keep doing so, but resolved to {page_up:?}"
        );
    }

    /// The word-wise half of the same chord: a focused field is reached
    /// through the panel's own key vocabulary, where `C-Left` names it.
    #[test]
    fn a_focused_field_still_gets_its_word_wise_motion() {
        let kb = resolver();
        let view = WidgetPanelView {
            non_modal: true,
            pane: true,
            focus_key: Some("search".to_string()),
            focused_widget_is_text: true,
            page: false,
        };
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Left, KeyModifiers::CONTROL),
            WidgetKeyOutcome::SmartKey(KeySeq::one(Key::new(KeyCode::Left, KeyModifiers::CONTROL)))
        );
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Right, KeyModifiers::CONTROL),
            WidgetKeyOutcome::SmartKey(KeySeq::one(Key::new(
                KeyCode::Right,
                KeyModifiers::CONTROL
            )))
        );
    }

    #[test]
    fn read_only_global_mode_blocks_unbound_keys() {
        let kb = resolver();
        let mk = |read_only| ModeKeyView {
            effective_mode: Some("vi-normal".to_string()),
            allows_text_input: false,
            global_mode_read_only: Some(read_only),
        };
        // An unbound function key: read-only blocks, editable falls through.
        let f9 = event(KeyCode::F(9), KeyModifiers::NONE);
        assert_eq!(
            mode_key_disposition(&mk(true), &[], &kb, &f9),
            ModeKeyDisposition::Block
        );
        assert_eq!(
            mode_key_disposition(&mk(false), &[], &kb, &f9),
            ModeKeyDisposition::FallThrough
        );
    }

    #[test]
    fn an_in_flight_chord_outranks_a_modes_single_key_fallthrough() {
        // A buffer-local mode resolves single keys through the
        // ui-fallthrough whitelist, which must not claim the second key of
        // a chord already in flight — mode chords never match a Normal
        // sequence, so nothing else would hold the prefix.
        let mut config = config();
        config.keybindings.push(crate::config::Keybinding {
            key: String::new(),
            modifiers: Vec::new(),
            keys: vec![
                crate::config::KeyPress {
                    key: "x".to_string(),
                    modifiers: vec!["ctrl".to_string()],
                },
                crate::config::KeyPress {
                    key: "q".to_string(),
                    modifiers: vec!["ctrl".to_string()],
                },
            ],
            chord: String::new(),
            action: "select_all".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("normal".to_string()),
        });
        let kb = KeybindingResolver::new(&config);
        let view = ModeKeyView {
            effective_mode: Some("test-window-mode".to_string()),
            allows_text_input: false,
            global_mode_read_only: None,
        };
        let ctrl_q = event(KeyCode::Char('q'), KeyModifiers::CONTROL);
        let ctrl_b = event(KeyCode::Char('b'), KeyModifiers::CONTROL);
        let pending_ctrl_x = [(KeyCode::Char('x'), KeyModifiers::CONTROL)];
        // On its own, Ctrl+Q is still the mode's whitelisted fallthrough.
        assert_eq!(
            mode_key_disposition(&view, &[], &kb, &ctrl_q),
            ModeKeyDisposition::Run(Action::Quit)
        );
        // After Ctrl+X, the same key completes the chord instead.
        assert_eq!(
            mode_key_disposition(&view, &pending_ctrl_x, &kb, &ctrl_q),
            ModeKeyDisposition::Run(Action::SelectAll)
        );
        // A key that extends no chord still gets the mode's fallthrough.
        assert_eq!(
            mode_key_disposition(&view, &pending_ctrl_x, &kb, &ctrl_b),
            ModeKeyDisposition::Run(Action::ToggleFileExplorer)
        );
    }

    #[test]
    fn mode_bindings_win_over_capture() {
        // A `defineMode`-style binding (config `when: "mode:NAME"`) must
        // resolve ahead of the text-input capture.
        let mut config = config();
        config.keybindings.push(crate::config::Keybinding {
            key: "enter".to_string(),
            modifiers: Vec::new(),
            keys: Vec::new(),
            chord: String::new(),
            action: "save".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("mode:form".to_string()),
        });
        let kb = KeybindingResolver::new(&config);
        let view = ModeKeyView {
            effective_mode: Some("form".to_string()),
            allows_text_input: true,
            global_mode_read_only: None,
        };
        assert_eq!(
            mode_key_disposition(&view, &[], &kb, &event(KeyCode::Enter, KeyModifiers::NONE)),
            ModeKeyDisposition::Run(Action::Save)
        );
    }

    #[test]
    fn chord_or_key_walks_a_two_key_sequence() {
        let mut config = config();
        config.keybindings.push(crate::config::Keybinding {
            key: String::new(),
            modifiers: Vec::new(),
            keys: vec![
                crate::config::KeyPress {
                    key: "x".to_string(),
                    modifiers: vec!["ctrl".to_string()],
                },
                crate::config::KeyPress {
                    key: "s".to_string(),
                    modifiers: vec!["ctrl".to_string()],
                },
            ],
            chord: String::new(),
            action: "save".to_string(),
            args: std::collections::HashMap::new(),
            when: Some("normal".to_string()),
        });
        let kb = KeybindingResolver::new(&config);
        let ctrl_x = event(KeyCode::Char('x'), KeyModifiers::CONTROL);
        let ctrl_s = event(KeyCode::Char('s'), KeyModifiers::CONTROL);
        // First key: a pending prefix — the shell pushes it.
        assert_eq!(
            chord_or_key(&[], &kb, &ctrl_x, KeyContext::Normal),
            ChordDisposition::Pending
        );
        // Second key completes the chord.
        assert_eq!(
            chord_or_key(
                &[(KeyCode::Char('x'), KeyModifiers::CONTROL)],
                &kb,
                &ctrl_s,
                KeyContext::Normal
            ),
            ChordDisposition::Chord(Action::Save)
        );
        // No chord in flight: a plain character resolves to typing it.
        assert_eq!(
            chord_or_key(
                &[],
                &kb,
                &event(KeyCode::Char('a'), KeyModifiers::NONE),
                KeyContext::Normal
            ),
            ChordDisposition::Resolved(Action::InsertChar('a'))
        );
    }

    #[test]
    fn transient_popup_dismissal_exceptions() {
        let kb = resolver();
        let transient = |has_selection| TransientPopupView {
            is_transient: true,
            has_selection,
        };
        let char_a = event(KeyCode::Char('a'), KeyModifiers::NONE);
        let ctrl_c = event(KeyCode::Char('c'), KeyModifiers::CONTROL);
        // Any ordinary key dismisses a transient popup…
        assert!(should_dismiss_transient_popup(
            &transient(false),
            &kb,
            KeyContext::Normal,
            &char_a
        ));
        // …except Ctrl+C while it has a selection (let the user copy)…
        assert!(!should_dismiss_transient_popup(
            &transient(true),
            &kb,
            KeyContext::Normal,
            &ctrl_c
        ));
        // (without a selection Ctrl+C dismisses like any other key)
        assert!(should_dismiss_transient_popup(
            &transient(false),
            &kb,
            KeyContext::Normal,
            &ctrl_c
        ));
        // …and a non-transient popup is never dismissed this way.
        assert!(!should_dismiss_transient_popup(
            &TransientPopupView {
                is_transient: false,
                has_selection: false
            },
            &kb,
            KeyContext::Normal,
            &char_a
        ));
    }

    #[test]
    fn lsp_cancellation_spares_lsp_actions() {
        assert!(cancels_pending_lsp(&Action::Save));
        assert!(cancels_pending_lsp(&Action::InsertChar('x')));
        assert!(!cancels_pending_lsp(&Action::LspHover));
        assert!(!cancels_pending_lsp(&Action::CompletionAccept));
        assert!(!cancels_pending_lsp(&Action::InsertTab));
        assert!(!cancels_pending_lsp(&Action::None));
    }

    #[test]
    fn clipboard_chords_reach_a_focused_text_widget() {
        let kb = resolver();
        let view = WidgetPanelView {
            non_modal: false,
            pane: false,
            focus_key: Some("path".to_string()),
            focused_widget_is_text: true,
            page: false,
        };
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Char('v'), KeyModifiers::CONTROL),
            WidgetKeyOutcome::Paste
        );
        assert_eq!(
            widget_panel_key(&view, &kb, KeyCode::Char('a'), KeyModifiers::CONTROL),
            WidgetKeyOutcome::SelectAll
        );
    }
}
