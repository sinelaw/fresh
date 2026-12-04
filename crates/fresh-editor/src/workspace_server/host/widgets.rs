//! Plugin widget panels, laid out for a client that runs the editor's
//! plugins but draws no tree of its own (the web client).
//!
//! **The editor's panels, not a second implementation of them.** A panel
//! here is described by the same function the terminal editor describes a
//! pane-mounted panel with (`splits::panel_content`, over
//! [`pane_panel_interior`]), laid out by the same library, and answered by
//! the same behaviour: [`ServerPanel`] implements [`PanelHost`], so a key, a
//! press, a focus move or a plugin's mutation does to the panel exactly what
//! it does in the terminal. What the client gets back is the panel folded
//! into cells ([`msg::WidgetFrame`]) and the `widget_event`s the panel's
//! plugin hears; what it sends is the pointer and the keys, in cells and in
//! the editor's key notation.
//!
//! **One thread.** A laid-out tree is not `Send` (its handles are `Rc`s), so
//! every panel the server hosts lives on one thread of its own, and each
//! operation is a job sent to it.
//!
//! **Four places, each described as the editor describes it.** A panel is
//! mounted into a pane (`mountWidgetPanel`: the pane's content,
//! `splits::panel_content`), is a sidebar section's body
//! (`mountSidebarSection`: `sidebar::panel_body` with `Slot::Sidebar`, the
//! press on its dead space that focuses it, and the keyboard a section takes
//! and gives up, told to its plugin as `focus` and `blur` exactly as the
//! editor tells it), is a prompt's toolbar (`setPromptToolbar`:
//! `overlay_prompt::toolbar_panel` with `Slot::PromptToolbar`, as many rows
//! tall as its controls wrap onto), or floats (`mountFloatingWidget`: a
//! centred or anchored box is the editor's `panel::layer_for` over the
//! client's page, its ring, title, `[×]`, scrim, fill and margins included,
//! and the box's place in the page is the layout's answer, sent with the
//! frame; a docked one is `dock::dock`, its column the client's). Where the
//! client puts the section, the toolbar or the dock's column, and a
//! section's header and close button, are the client's; what they are, and
//! where a floating box goes in the page, is this.
//!
//! **Keys are read as the editor reads them.** A pane's panel reads a key
//! against its buffer's plugin mode first, with the editor's
//! [`KeybindingResolver`] holding the modes the client's plugins defined
//! (`widget.mode`): a chord's keys are held here one at a time, and the
//! command a key or chord resolves to is named in the frame for the client
//! to run (`action`), with the chord typed so far (`chord`).
//!
//! **Drags are the editor's** ([`crate::app::panel_drag`]): a tree's
//! `draggable` rows, a board's `draggable` cards and a tree's move preview
//! are decided by the same code the editor runs, from the pointer the client
//! forwards. The board's motion and the preview play on this host's clock:
//! a frame that owes another says when (`wake`), and the client asks for it
//! (`widget.tick`).
//!
//! **A page is read as the editor reads one** ([`PageReader`]): a pane's
//! panel mounted with `page` has a window of its own over all of its
//! content, and with `focusFollowsCursor` a reader the keyboard follows. In
//! the editor the reader follows the caret of the buffer the page is
//! mirrored into; here that buffer is the client's (a plugin's buffer is
//! local to it), so its rows are sent (`WidgetFrame::mirror`), its caret is
//! moved by the client's own motions and told (`widget.read`), and a move of
//! the reader the page makes (a Tab onto a control, a press, a sweep) is
//! sent back for the caret (`WidgetFrame::reader`). The page keys move its
//! window too, as the editor's action dispatch has them.
//!
//! **What this host does not do, it refuses** (`unsupported`), at mount
//! rather than halfway through a gesture: a place other than those four, a
//! page anywhere but a pane, and a window embed (an editor window this host
//! has none of).

use crate::app::board_motion::BoardMotions as _;
use crate::app::page_reader::PageReader;
use crate::app::panel_drag::WidgetDrags as _;
use crate::app::panel_host::{pane_panel_interior, PaneInteriorHost, PanelHost, PanelKeyRest};
use crate::app::shell_host::ShellPalette;
use crate::app::tree_move_preview::TreeMovePreviews as _;
use crate::config::Config;
use crate::input::keybindings::KeybindingResolver;
use crate::model::event::{BufferId, LeafId, SplitId};
use crate::view::shell::msg::{UiFact, UiMsg};
use crate::view::shell::panel::MarkdownInk;
use crate::view::shell::widgets::{Projections, Slot};
use crate::view::theme::Theme;
use crate::widgets::{PanelKey, WidgetRegistry};
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use fresh_core::api::WidgetSpec;
use std::collections::HashMap;
use std::rc::Rc;
use std::sync::{mpsc, Arc, Mutex, RwLock};

/// The pane a hosted panel is described into. Each panel has a tree of its
/// own, so one leaf id serves them all.
const LEAF: LeafId = LeafId(SplitId(0));

/// The section index a hosted section is described at, for the same reason.
const SECTION: usize = 0;

/// What a hosted panel is, and so how the editor describes it.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Place {
    /// Mounted into a pane (`mountWidgetPanel`): its keyboard is its pane's.
    Pane,
    /// A sidebar section's body (`mountSidebarSection`): it holds the
    /// keyboard while it is focused, as a section does.
    Section,
    /// A plugin's toolbar under its prompt's input (`setPromptToolbar`):
    /// as tall as its controls lay out, up to its box (the rows its frame
    /// has).
    Toolbar,
    /// A floating panel (`mountFloatingWidget`): centred, anchored or
    /// docked as its [`Float`] says; its box is the client's page, and the
    /// panel is placed in it as the editor places one in its frame.
    Floating,
}

impl Place {
    /// The place a mount names: "pane" (or nothing), "section", "toolbar"
    /// and "floating".
    fn named(place: &str) -> Result<Place> {
        match place {
            "" | "pane" => Ok(Place::Pane),
            "section" => Ok(Place::Section),
            "toolbar" => Ok(Place::Toolbar),
            "floating" => Ok(Place::Floating),
            other => Err(err(
                Code::Unsupported,
                format!(
                    "a widget panel placed {other:?} is not hosted here: only a pane's \
                     panel, a sidebar section, a prompt's toolbar and a floating panel are"
                ),
            )),
        }
    }

    /// The slot the editor describes a panel in this place with (a docked
    /// floating panel's is the dock's: [`ServerPanel::slot`]).
    fn slot(self) -> Slot {
        match self {
            Place::Pane => Slot::Pane(LEAF),
            Place::Section => Slot::Sidebar(SECTION),
            Place::Toolbar => Slot::PromptToolbar,
            Place::Floating => Slot::Floating,
        }
    }
}

/// Where a floating panel's box goes, as the editor's `PanelPlacement`
/// says (a sidebar section is a place of its own here).
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum FloatSpot {
    /// Centred, `width_pct` wide and as tall as its rows (or
    /// `height_pct`, filling): modal, what is behind it dimmed.
    Centered,
    /// A content-sized popup at a cell of the page, closed by a press away
    /// from it.
    Anchored { x: u16, y: u16 },
    /// The left dock: the whole of the client's column, non-modal.
    Dock,
}

/// A floating panel's facts: the editor's `FloatingWidgetState`, less what
/// the tree keeps (its hovers) and what is the client's (the dock's width).
#[derive(Debug, Clone)]
struct Float {
    spot: FloatSpot,
    width_pct: u8,
    height_pct: u8,
    title: Option<String>,
    closable: bool,
    fullscreen: bool,
    fill: bool,
    frameless: bool,
    focus_marker: bool,
    label_align: fresh_core::api::LabelAlign,
    /// The pointer is over the dock's column (`UiFact::DockHover`): its
    /// overlay bars show, as the editor's `scrollbar_zone_hovered`.
    hovered: bool,
}

impl Float {
    /// A floating panel as `mountFloatingWidget` mounts it
    /// (`Editor::handle_mount_floating_widget`): centred unless docked, the
    /// title and `[×]` a centred panel's only.
    fn mounted(m: &msg::WidgetFloat) -> Float {
        Float {
            spot: match m.dock {
                true => FloatSpot::Dock,
                false => FloatSpot::Centered,
            },
            width_pct: m.width_pct.clamp(1, 100),
            height_pct: m.height_pct.clamp(1, 100),
            title: if m.dock { None } else { m.title.clone() },
            closable: !m.dock && m.closable,
            fullscreen: false,
            fill: false,
            frameless: false,
            focus_marker: m.focus_marker,
            label_align: m.label_align,
            hovered: false,
        }
    }
}

/// How many settles one operation runs before it stops asking: a settle
/// applies what the last frame queued (a focus the tree decided) and lays
/// the panel out again, and each one is a fact the panel had not yet heard.
const SETTLES: usize = 8;

type Job = Box<dyn FnOnce(&mut Panels) + Send>;

/// A client's keymap: the editor's, with the plugin modes the client
/// defined (`widget.mode`) loaded into it as the editor loads them. Every
/// panel of the client reads its keys against it.
struct ClientKeys {
    resolver: Arc<RwLock<KeybindingResolver>>,
    /// The modes defined, to load again into a keymap made afresh (a mount
    /// reads the configuration again).
    modes: Vec<msg::WidgetMode>,
}

impl ClientKeys {
    fn new(config: &Config, modes: Vec<msg::WidgetMode>) -> Self {
        let mut resolver = KeybindingResolver::new(config);
        for m in &modes {
            define(&mut resolver, m);
        }
        ClientKeys {
            resolver: Arc::new(RwLock::new(resolver)),
            modes,
        }
    }
}

/// Mode `m` loaded into `resolver`, as the editor's `defineMode` loads it.
fn define(resolver: &mut KeybindingResolver, m: &msg::WidgetMode) {
    resolver.define_plugin_mode(
        &m.name,
        &m.bindings,
        &m.shortcuts,
        &m.scoped,
        m.inherit_normal_bindings,
    );
}

/// The panels, by client, plugin and panel id, and each client's keymap;
/// and each client's file browser (`super::file_browser`), which lives on
/// this thread for the same reason.
#[derive(Default)]
pub(super) struct Panels {
    panels: HashMap<(u64, String, u64), ServerPanel>,
    keys: HashMap<u64, ClientKeys>,
    pub(super) browsers: HashMap<u64, super::file_browser::HostedBrowser>,
}

impl Panels {
    /// `client`'s keymap made afresh from `config`, its modes loaded again,
    /// and given to every panel of the client.
    fn rekey(&mut self, client: u64, config: &Config) -> Arc<RwLock<KeybindingResolver>> {
        let modes = self
            .keys
            .remove(&client)
            .map(|k| k.modes)
            .unwrap_or_default();
        let keys = ClientKeys::new(config, modes);
        let resolver = keys.resolver.clone();
        self.keys.insert(client, keys);
        for ((c, _, _), p) in self.panels.iter_mut() {
            if *c == client {
                p.resolver = resolver.clone();
                p.stale = true;
            }
        }
        resolver
    }
}

/// Every panel the server hosts, on the thread that owns them.
#[derive(Default)]
pub struct Widgets {
    jobs: Mutex<Option<mpsc::Sender<Job>>>,
}

impl Widgets {
    /// Run `f` on the panels' thread and wait for its answer. The thread
    /// starts with the first job.
    pub(super) fn run<R: Send + 'static>(
        &self,
        f: impl FnOnce(&mut Panels) -> Result<R> + Send + 'static,
    ) -> Result<R> {
        let (tx, rx) = mpsc::sync_channel(1);
        let job: Job = Box::new(move |panels| {
            let _gone = tx.send(f(panels));
        });
        let mut jobs = self.jobs.lock().unwrap();
        let sender = match jobs.as_ref() {
            Some(s) => s.clone(),
            None => {
                let (s, r) = mpsc::channel::<Job>();
                std::thread::Builder::new()
                    .name("widget-panels".into())
                    .spawn(move || {
                        let mut panels = Panels::default();
                        while let Ok(job) = r.recv() {
                            job(&mut panels);
                        }
                    })?;
                *jobs = Some(s.clone());
                s
            }
        };
        if sender.send(job).is_err() {
            // The thread is gone (a panel's job panicked), and the panels
            // with it: the next operation starts a new one.
            *jobs = None;
            return Err(err(Code::Failed, "the widget panels' thread stopped"));
        }
        drop(jobs);
        rx.recv()
            .map_err(|_| err(Code::Failed, "the widget panels' thread stopped"))?
    }

    /// One of `client`'s panels, and its frame after `f`. A panel its frame
    /// closed (a centred panel's Esc or `[×]`, a press away from an
    /// anchored one) goes, as the editor unmounts it.
    fn with(
        &self,
        client: u64,
        plugin: String,
        panel: u64,
        f: impl FnOnce(&mut ServerPanel) -> Result<msg::WidgetFrame> + Send + 'static,
    ) -> Result<msg::WidgetFrame> {
        self.run(move |panels| {
            let id = (client, plugin.clone(), panel);
            let Some(p) = panels.panels.get_mut(&id) else {
                return Err(err(
                    Code::NotFound,
                    format!("no widget panel {panel} of plugin {plugin}: mount it first"),
                ));
            };
            let frame = f(p)?;
            if frame.closed {
                panels.panels.remove(&id);
            }
            Ok(frame)
        })
    }

    /// `widget.mount`: a new panel, in theme `theme`, its keys read against
    /// `config`'s keymap. Mounting a panel already mounted starts it again.
    pub fn mount(
        &self,
        client: u64,
        r: msg::WidgetMount,
        theme: Theme,
        config: Arc<Config>,
    ) -> Result<msg::WidgetFrame> {
        let place = Place::named(&r.place)?;
        if place != Place::Pane && (r.options.page() || r.options.focus_follows_cursor()) {
            return Err(err(
                Code::Unsupported,
                "a page (`page`, `focusFollowsCursor`) is a pane's panel: its reader follows \
                 the caret of the buffer it is mounted into",
            ));
        }
        let float = match (place, &r.floating) {
            (Place::Floating, Some(f)) => Some(f.clone()),
            (Place::Floating, None) => {
                return Err(err(
                    Code::BadRequest,
                    "a floating panel needs its `floating` arguments",
                ))
            }
            (_, Some(_)) => {
                return Err(err(
                    Code::BadRequest,
                    "`floating` arguments are a floating panel's only",
                ))
            }
            (_, None) => None,
        };
        refuse_spec(&r.spec)?;
        if r.width == 0 || r.height == 0 {
            return Err(err(Code::BadRequest, "a panel needs a width and a height"));
        }
        self.run(move |panels| {
            let resolver = panels.rekey(client, &config);
            let key = PanelKey::new(r.plugin.clone(), r.panel);
            let mut p = ServerPanel::new(
                key.clone(),
                theme,
                resolver,
                (r.width, r.height),
                place,
                config.editor.animations,
            );
            // A floating panel holds the keyboard unless it starts blurred,
            // and reads its keys against the mode it was mounted with.
            if let Some(f) = float {
                p.float = Some(Float::mounted(&f));
                p.focused = !f.start_blurred;
                p.mode = f.mode.unwrap_or_default();
            }
            p.compose = r.compose;
            p.mount_widget_panel(key, BufferId(0), r.spec, &r.options);
            // A page's window is the tree's; this is the host's handle on
            // it, born with the panel, as the editor's is.
            if r.options.page() {
                p.page = Some(fresh_ui::behavior::Anchor::new());
            }
            let frame = p.answer();
            panels.panels.insert((client, r.plugin, r.panel), p);
            frame
        })
    }

    /// `widget.mode`: a plugin mode `client`'s panels read their keys
    /// against, in place of one of the same name; `config` is the editor's
    /// keymap it goes into, for a client with no panel yet.
    pub fn mode(&self, client: u64, m: msg::WidgetMode, config: Arc<Config>) -> Result<()> {
        if m.name.is_empty() {
            return Err(err(Code::BadRequest, "a mode needs a name"));
        }
        self.run(move |panels| {
            let keys = panels
                .keys
                .entry(client)
                .or_insert_with(|| ClientKeys::new(&config, Vec::new()));
            define(
                &mut keys.resolver.write().unwrap_or_else(|e| e.into_inner()),
                &m,
            );
            keys.modes.retain(|d| d.name != m.name);
            keys.modes.push(m);
            for ((c, _, _), p) in panels.panels.iter_mut() {
                if *c == client {
                    p.stale = true;
                }
            }
            Ok(())
        })
    }

    /// `widget.update`: the panel's spec replaced, its state carried over.
    pub fn update(&self, client: u64, r: msg::WidgetUpdate) -> Result<msg::WidgetFrame> {
        refuse_spec(&r.spec)?;
        self.with(client, r.plugin, r.panel, move |p| {
            p.settle();
            let key = p.key.clone();
            p.update_widget_panel(&key, r.spec);
            p.answer()
        })
    }

    /// `widget.unmount`.
    pub fn unmount(&self, client: u64, r: msg::WidgetUnmount) -> Result<()> {
        self.run(
            move |panels| match panels.panels.remove(&(client, r.plugin.clone(), r.panel)) {
                Some(_) => Ok(()),
                None => Err(err(
                    Code::NotFound,
                    format!("no widget panel {} of plugin {}", r.panel, r.plugin),
                )),
            },
        )
    }

    /// `widget.mutate`.
    pub fn mutate(&self, client: u64, r: msg::WidgetMutate) -> Result<msg::WidgetFrame> {
        self.with(client, r.plugin, r.panel, move |p| {
            p.settle();
            let key = p.key.clone();
            p.handle_widget_mutate(&key, r.mutation);
            p.answer()
        })
    }

    /// `widget.command`.
    pub fn command(&self, client: u64, r: msg::WidgetCommand) -> Result<msg::WidgetFrame> {
        self.with(client, r.plugin, r.panel, move |p| {
            p.settle();
            let key = p.key.clone();
            p.handle_widget_command(&key, r.action);
            p.answer()
        })
    }

    /// `widget.tick`: the panel again, once what was moving in it (a move
    /// preview, a board's gaps) owes a frame (`WidgetFrame::wake`).
    pub fn tick(&self, client: u64, r: msg::WidgetTick) -> Result<msg::WidgetFrame> {
        self.with(client, r.plugin, r.panel, move |p| {
            p.stale = true;
            p.answer()
        })
    }

    /// `widget.resize`.
    pub fn resize(&self, client: u64, r: msg::WidgetResize) -> Result<msg::WidgetFrame> {
        if r.width == 0 || r.height == 0 {
            return Err(err(Code::BadRequest, "a panel needs a width and a height"));
        }
        self.with(client, r.plugin, r.panel, move |p| {
            p.size = (r.width, r.height);
            p.compose = r.compose;
            p.stale = true;
            p.answer()
        })
    }

    /// `widget.theme`: every panel of `client` in `theme` from now on.
    pub fn theme(&self, client: u64, theme: Theme) -> Result<msg::WidgetFrames> {
        let theme = Arc::new(theme);
        self.run(move |panels| {
            let mut frames = Vec::new();
            for ((c, _, _), p) in panels.panels.iter_mut() {
                if *c != client {
                    continue;
                }
                p.ink.theme = theme.clone();
                p.stale = true;
                frames.push(p.answer()?);
            }
            Ok(msg::WidgetFrames { frames })
        })
    }

    /// `widget.pointer`.
    pub fn pointer(&self, client: u64, r: msg::WidgetPointer) -> Result<msg::WidgetFrame> {
        let input = pointer_input(&r.input)?;
        self.with(client, r.plugin, r.panel, move |p| {
            p.dispatch(input);
            p.answer()
        })
    }

    /// `widget.key`: one key in the editor's notation. The keys of a chord
    /// come one at a time: the panel holds the chord's keys as the editor's
    /// window does, and resolves them against its mode with the editor's
    /// keymap.
    pub fn key(&self, client: u64, r: msg::WidgetKey) -> Result<msg::WidgetFrame> {
        let Some(seq) = crate::input::keybindings::parse_key_seq(&r.key) else {
            return Err(err(Code::BadRequest, format!("not a key: {:?}", r.key)));
        };
        let Some(key) = seq.single() else {
            return Err(err(
                Code::Unsupported,
                format!(
                    "{:?} is a chord: send its keys one at a time, as they are typed",
                    r.key
                ),
            ));
        };
        let (mut code, modifiers) = (key.code(), key.mods());
        // A key that typed a character gives the widgets that character (a
        // capital, a shifted symbol), as the terminal reports it.
        let mut typed = r.text.chars();
        if let (crossterm::event::KeyCode::Char(_), Some(c), None) =
            (code, typed.next(), typed.next())
        {
            code = crossterm::event::KeyCode::Char(c);
        }
        self.with(client, r.plugin, r.panel, move |p| {
            let Some(ui_code) = crate::view::shell::input::key_code(code) else {
                // A key the tree has no word for reaches no widget.
                let mut frame = p.answer()?;
                frame.consumed = false;
                return Ok(frame);
            };
            // A floating panel's mode is its own, from its mount.
            if p.place != Place::Floating {
                p.set_mode(r.mode);
            }
            p.key_now = Some((code, modifiers));
            let claimed = p.dispatch(fresh_ui::Input::Key(fresh_ui::KeyPress {
                code: ui_code,
                mods: crate::view::shell::input::mods(modifiers),
            }));
            p.key_now = None;
            // The panel's answer when the key reached its route; the tree's
            // claim when a node took it first.
            let mut consumed = p.out.consumed.take().unwrap_or(claimed);
            // A key the page left is the editor's action, and the few whose
            // subject is a page's window move it, as the editor's action
            // dispatch has them (`Editor::page_takes_action`): the caret's
            // own move, if any, is the client's.
            if !consumed && p.page.is_some() {
                let action = p
                    .resolver
                    .read()
                    .unwrap_or_else(|e| e.into_inner())
                    .resolve(
                        &crossterm::event::KeyEvent::new(code, modifiers),
                        crate::input::keybindings::KeyContext::Normal,
                    );
                let key = p.key.clone();
                consumed = p.page_window_action(&key, &action);
            }
            let mut frame = p.answer()?;
            frame.consumed = consumed;
            Ok(frame)
        })
    }

    /// `widget.text`: text into the focused field.
    pub fn text(&self, client: u64, r: msg::WidgetText) -> Result<msg::WidgetFrame> {
        self.with(client, r.plugin, r.panel, move |p| {
            p.settle();
            let key = p.key.clone();
            let text = r.text.replace("\r\n", "\n").replace('\r', "\n");
            let consumed = p.handle_widget_insert_str(&key, &text);
            let mut frame = p.answer()?;
            frame.consumed = consumed;
            Ok(frame)
        })
    }

    /// `widget.toggle`: the control under `key` activated by name.
    pub fn toggle(&self, client: u64, r: msg::WidgetToggle) -> Result<msg::WidgetFrame> {
        self.with(client, r.plugin, r.panel, move |p| {
            p.settle();
            let key = p.key.clone();
            p.toggle_widget(&key, &r.key);
            p.answer()
        })
    }

    /// `widget.focus`: a section or a floating panel takes the keyboard or
    /// gives it up. A pane's panel has its pane's keyboard, which is the
    /// client's to move.
    pub fn focus(&self, client: u64, r: msg::WidgetFocus) -> Result<msg::WidgetFrame> {
        self.with(client, r.plugin, r.panel, move |p| {
            if !matches!(p.place, Place::Section | Place::Floating) {
                return Err(err(
                    Code::Unsupported,
                    "widget.focus: a pane's panel holds the keyboard by its pane's focus",
                ));
            }
            p.settle();
            match r.focused {
                true => p.take_keyboard(),
                false => p.give_up_keyboard(serde_json::json!({})),
            }
            p.answer()
        })
    }

    /// `widget.floating`: a floating panel moved or restyled, as the
    /// editor's `handle_floating_panel_control` applies the op.
    pub fn floating(&self, client: u64, r: msg::WidgetFloating) -> Result<msg::WidgetFrame> {
        let (plugin, panel) = (r.plugin.clone(), r.panel);
        self.with(client, plugin, panel, move |p| {
            if p.float.is_none() {
                return Err(err(
                    Code::Unsupported,
                    format!(
                        "widget.floating({:?}): panel {} of plugin {} is not a floating panel",
                        r.control, r.panel, r.plugin
                    ),
                ));
            }
            p.settle();
            p.float_op(&r.control, r.arg)?;
            p.answer()
        })
    }

    /// `widget.read`: where the caret of a page's buffer is now (the client
    /// moved it): the page's reader follows it, as the editor's follows its
    /// mirror buffer's (`Editor::page_follows_caret`), and the selection it
    /// ends is washed over the page.
    pub fn read(&self, client: u64, r: msg::WidgetRead) -> Result<msg::WidgetFrame> {
        self.with(client, r.plugin.clone(), r.panel, move |p| {
            if p.page.is_none() {
                return Err(err(
                    Code::Unsupported,
                    format!(
                        "widget.read: panel {} of plugin {} is not a page",
                        r.panel, r.plugin
                    ),
                ));
            }
            p.settle();
            let line = |row: usize| p.mirror.get(row).cloned().unwrap_or_default();
            let row = r.at[0] as usize;
            let at = (row, r.at[1] as usize);
            let mut selection = Vec::new();
            if let Some(anchor) = r.anchor.map(|a| (a[0] as usize, a[1] as usize)) {
                if anchor != at {
                    crate::app::page_reader::selection_bands(
                        line,
                        anchor.min(at),
                        anchor.max(at),
                        crate::app::page_reader::MAX_SELECTION_BANDS,
                        &mut selection,
                    );
                }
            }
            let col = crate::app::page_reader::display_col_of(&line(row), at.1);
            if p.selection != selection {
                p.selection = selection;
                p.stale = true;
            }
            let key = p.key.clone();
            p.page_reader_at(&key, (r.at[0], col));
            p.answer()
        })
    }

    /// `widget.close`: a section closed by its user. Its plugin hears
    /// `cancel`, as the editor's `close_sidebar_section` tells it, and the
    /// panel goes.
    pub fn close(&self, client: u64, r: msg::WidgetClose) -> Result<msg::WidgetFrame> {
        self.run(move |panels| {
            let id = (client, r.plugin.clone(), r.panel);
            let Some(p) = panels.panels.get_mut(&id) else {
                return Err(err(
                    Code::NotFound,
                    format!("no widget panel {} of plugin {}", r.panel, r.plugin),
                ));
            };
            if p.place != Place::Section {
                return Err(err(
                    Code::Unsupported,
                    "widget.close: a pane's panel goes with its buffer (widget.unmount)",
                ));
            }
            p.settle();
            p.cancel();
            let frame = p.answer();
            panels.panels.remove(&id);
            frame
        })
    }

    /// A client went: its panels go with it.
    pub fn drop_client(&self, client: u64) {
        if self.jobs.lock().unwrap().is_none() {
            return;
        }
        let _gone = self.run(move |panels| {
            panels.panels.retain(|(c, _, _), _| *c != client);
            panels.keys.remove(&client);
            panels.browsers.remove(&client);
            Ok(())
        });
    }
}

/// The parts of a spec this host does not draw, refused before it is
/// mounted.
fn refuse_spec(spec: &WidgetSpec) -> Result<()> {
    if let WidgetSpec::WindowEmbed { .. } = spec {
        return Err(err(
            Code::Unsupported,
            "a window embed shows an editor window, which a widget panel here has none of",
        ));
    }
    spec.children().try_for_each(refuse_spec)
}

/// The library's input for a pointer event on the wire.
pub(super) fn pointer_input(p: &msg::PointerInput) -> Result<fresh_ui::Input> {
    let pos = fresh_ui::Point { x: p.x, y: p.y };
    let mods = fresh_ui::Mods {
        ctrl: p.ctrl,
        alt: p.alt,
        shift: p.shift,
    };
    let button = || match p.button.as_str() {
        "" | "left" => Ok(fresh_ui::MouseButton::Left),
        "right" => Ok(fresh_ui::MouseButton::Right),
        "middle" => Ok(fresh_ui::MouseButton::Middle),
        b => Err(err(Code::BadRequest, format!("no such button: {b:?}"))),
    };
    Ok(match p.kind.as_str() {
        "press" => fresh_ui::Input::Press {
            pos,
            button: button()?,
            mods,
            clicks: p.clicks.max(1),
        },
        "release" => fresh_ui::Input::Release {
            pos,
            button: button()?,
            mods,
        },
        "move" => fresh_ui::Input::Move { pos, mods },
        "wheel" => fresh_ui::Input::Wheel {
            pos,
            delta: p.delta,
            axis: match p.axis.as_str() {
                "" | "vertical" => fresh_ui::Axis::Vertical,
                "horizontal" => fresh_ui::Axis::Horizontal,
                a => return Err(err(Code::BadRequest, format!("no such axis: {a:?}"))),
            },
            mods,
        },
        k => {
            return Err(err(
                Code::BadRequest,
                format!("no such pointer event: {k:?}"),
            ))
        }
    })
}

/// What an operation did besides change the panel: what the client is told.
#[derive(Default)]
struct Out {
    events: Vec<msg::WidgetEventOut>,
    clipboard: Option<String>,
    paste: bool,
    /// The panel's route answered the key (`UiFact::PanelKey`).
    consumed: Option<bool>,
    /// The command the panel's mode bound the key (or a chord) to.
    action: Option<String>,
    pressed: Option<[u16; 2]>,
    /// A section took (`true`) or gave up the keyboard.
    keyboard: Option<bool>,
    /// The panel is gone: a section's `cancel`.
    closed: bool,
    /// A fact this host does not apply: the operation is refused.
    refused: Option<String>,
}

/// One hosted panel: a registry holding only it, and the tree it is laid out
/// in.
struct ServerPanel {
    key: PanelKey,
    registry: WidgetRegistry,
    /// `None` only while a provided method has it out
    /// ([`PanelHost::take_panel_ui`]).
    ui: Option<fresh_ui::Ui<UiMsg>>,
    projections: Rc<Projections>,
    reveal: Rc<fresh_ui::behavior::anchor::Anchor>,
    ink: MarkdownInk,
    /// The panel's box, in cells.
    size: (u16, u16),
    /// What the description reads changed since the last frame.
    stale: bool,
    prose_drag: Option<(PanelKey, String)>,
    out: Out,
    /// The plugin mode of the buffer the panel is mounted into ("" for
    /// none), as the client last said.
    mode: String,
    /// The keys of a chord of that mode typed so far (the editor keeps them
    /// on the window: `Window::chord_state`).
    chord: Vec<(crossterm::event::KeyCode, crossterm::event::KeyModifiers)>,
    /// The key being routed, for `UiFact::PanelKey`.
    key_now: Option<(crossterm::event::KeyCode, crossterm::event::KeyModifiers)>,
    /// The client's keymap (the editor's, with its plugin modes), which the
    /// panel's keys are read against.
    resolver: Arc<RwLock<KeybindingResolver>>,
    /// What the panel is: a pane's, or a sidebar section.
    place: Place,
    /// A tree row held by the pointer, a board card held or still moving,
    /// and the move previews playing in its trees (`app::panel_drag`).
    widget_drag: Option<crate::app::panel_drag::WidgetDrag>,
    board_motion: Option<crate::app::board_motion::BoardMotion>,
    tree_move_previews: Vec<crate::app::tree_move_preview::TreeMovePreview>,
    /// Whether motions play (`editor.animations`).
    animations: bool,
    /// How long until what is moving owes the next frame, in ms, as of the
    /// last answer.
    wake: Option<u32>,
    /// For a section: whether it holds the keyboard (the editor's
    /// `FloatingWidgetState::focused`). A section mounts without it; the
    /// client gives it (`widget.focus`) or a press on it takes it. A
    /// floating panel's too, given at mount unless it starts blurred.
    focused: bool,
    /// A floating panel's placement and frame (`None` for every other
    /// place).
    float: Option<Float>,
    /// For a pane's panel: the column its buffer is composed into.
    compose: Option<u16>,
    /// For a page: its window ([`PageReader::page_anchor`]), its reader, and
    /// the selection of its buffer as bands of display columns.
    page: Option<Rc<fresh_ui::behavior::Anchor>>,
    reading: Option<(u32, u16)>,
    selection: Vec<(u32, u16, u16)>,
    /// For a page: the rows last sent (`WidgetFrame::mirror`), whether the
    /// tree was laid out since, where its reader moved for its buffer's
    /// caret (and whether the selection goes with it), and whether a press
    /// on it holds the pointer for a sweep.
    mirror: Vec<String>,
    relaid: bool,
    seat: Option<((u32, u16), bool)>,
    sweeping: bool,
}

impl ServerPanel {
    fn new(
        key: PanelKey,
        theme: Theme,
        resolver: Arc<RwLock<KeybindingResolver>>,
        size: (u16, u16),
        place: Place,
        animations: bool,
    ) -> Self {
        ServerPanel {
            widget_drag: None,
            board_motion: None,
            tree_move_previews: Vec::new(),
            animations,
            wake: None,
            key,
            place,
            focused: false,
            float: None,
            compose: None,
            page: None,
            reading: None,
            selection: Vec::new(),
            mirror: Vec::new(),
            relaid: false,
            seat: None,
            sweeping: false,
            registry: WidgetRegistry::new(),
            ui: Some(fresh_ui::Ui::new()),
            projections: Rc::new(Projections::kept()),
            reveal: Rc::new(Default::default()),
            ink: MarkdownInk {
                theme: Arc::new(theme),
                grammars: crate::workspace_server::host::languages::grammars(),
            },
            size,
            stale: true,
            prose_drag: None,
            out: Out::default(),
            mode: String::new(),
            chord: Vec::new(),
            key_now: None,
            resolver,
        }
    }

    /// The slot the editor describes the panel in: its place's, or the
    /// dock's for a docked floating panel.
    fn slot(&self) -> Slot {
        match (self.place, self.float.as_ref().map(|f| f.spot)) {
            (Place::Floating, Some(FloatSpot::Dock)) => Slot::Dock,
            (place, _) => place.slot(),
        }
    }

    /// A floating panel's op (`floatingPanelControl`), applied as the
    /// editor's `handle_floating_panel_control` applies it: moving the
    /// panel (to the dock, the centre, a cell) gives it the keyboard;
    /// `blur` tells its plugin as the editor's `blur_floating_panel` does.
    fn float_op(&mut self, op: &str, arg: f64) -> Result<()> {
        let Some(f) = self.float.as_mut() else {
            return Ok(());
        };
        let mut focus = false;
        match op {
            "dock" => {
                f.spot = FloatSpot::Dock;
                focus = true;
            }
            "center" => {
                f.spot = FloatSpot::Centered;
                focus = true;
            }
            // The cell is packed into the one number as `y << 16 | x`.
            "anchor" => {
                let packed = arg.max(0.0) as u64;
                f.spot = FloatSpot::Anchored {
                    x: (packed & 0xFFFF) as u16,
                    y: ((packed >> 16) & 0xFFFF) as u16,
                };
                f.fullscreen = false;
                f.fill = false;
                focus = true;
            }
            "fullscreen" => f.fullscreen = arg != 0.0,
            "fill" => f.fill = arg != 0.0,
            "frameless" => f.frameless = arg != 0.0,
            "focus" => focus = true,
            "blur" => self.give_up_keyboard(serde_json::json!({})),
            other => {
                return Err(err(
                    Code::Unsupported,
                    format!("widget.floating: {other:?} is not an op a floating panel here takes"),
                ))
            }
        }
        // The editor sets the flag and tells the plugin nothing; the
        // client is told, to move its focus to match.
        if focus && !self.focused {
            self.focused = true;
            self.out.keyboard = Some(true);
        }
        self.stale = true;
        Ok(())
    }

    /// A floating panel's box in its page, as the layout placed it: the
    /// frame's for a centred or anchored one, the whole column for the
    /// dock.
    fn float_box(&self, ui: &fresh_ui::Ui<UiMsg>) -> (u16, u16, u16, u16) {
        let (w, h) = self.size;
        if self.slot() == Slot::Dock {
            return (0, 0, w, h);
        }
        let Some(id) = ui.find_by_key(&crate::view::shell::panel::key()) else {
            return (0, 0, 0, 0);
        };
        let r = ui.rect_of(id);
        let x = r.x.clamp(0, w as i32) as u16;
        let y = r.y.clamp(0, h as i32) as u16;
        (x, y, r.w.min(w - x), r.h.min(h - y))
    }

    /// The panel's buffer is in plugin mode `mode` ("" for none): a chord
    /// of another mode is over.
    fn set_mode(&mut self, mode: String) {
        if self.mode != mode {
            self.mode = mode;
            self.chord.clear();
            self.stale = true;
        }
    }

    /// The keymap the panel's keys resolve against once its focused control
    /// passed them, and that its interior's capture leg takes shortcuts and
    /// a chord's next key by: its buffer's mode, as the editor's
    /// `panel_keymap` gives a pane's panel; a floating panel's own, from its
    /// mount. A section has none, as in the editor.
    fn keymap(&self) -> Option<crate::view::shell::panel::Keymap> {
        if self.mode.is_empty() || !matches!(self.place, Place::Pane | Place::Floating) {
            return None;
        }
        Some(crate::view::shell::panel::Keymap {
            mode: self.mode.clone(),
            resolver: self.resolver.clone(),
            chord: self.chord.clone(),
        })
    }

    /// The mode's binding ran: the client runs its command, and any chord
    /// is over.
    fn run_mode_action(&mut self, action: crate::input::keybindings::Action) {
        self.chord_over();
        self.out.action = Some(action.to_action_str());
    }

    /// A key of a chord the mode binds: held for the next.
    fn chord_goes_on(
        &mut self,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) {
        self.chord.push((code, modifiers));
        // The interior's keymap reads the chord: the next key's capture leg
        // must see it.
        self.stale = true;
    }

    fn chord_over(&mut self) {
        if !self.chord.is_empty() {
            self.chord.clear();
            self.stale = true;
        }
    }

    /// Bring the tree up to the panel's facts: apply what the last frame
    /// queued, and lay it out again while anything is owed.
    fn settle(&mut self) {
        for _ in 0..SETTLES {
            self.lay_out_if_stale();
            let msgs = match self.ui.as_mut() {
                Some(ui) => ui.take_messages(),
                None => return,
            };
            if msgs.is_empty() {
                return;
            }
            self.apply_ui_messages(msgs);
        }
    }

    /// Route `input` over the settled tree and apply what it produced:
    /// whether a node claimed it.
    fn dispatch(&mut self, input: fresh_ui::Input) -> bool {
        self.settle();
        let Some(mut ui) = self.ui.take() else {
            return false;
        };
        let pointer = !matches!(input, fresh_ui::Input::Key(_));
        let d = ui.dispatch(input);
        let settled = ui.take_messages();
        if ui.needs_frame() {
            self.stale = true;
        }
        let dragging = ui.dragging();
        self.ui = Some(ui);
        let mut msgs = d.msgs;
        msgs.extend(settled);
        self.apply_ui_messages(msgs);
        // **A drag ends when the tree's does**, after its drop was applied,
        // as in the editor's pointer path: where a held drag is now is told
        // once for the whole event.
        if pointer {
            match dragging {
                true => self.flush_widget_drag(),
                false => self.end_widget_drag(),
            }
        }
        d.claimed
    }

    /// What is still moving — a move preview typing, a board's gaps — is
    /// stepped on the host's clock; how long until it next owes a frame.
    fn step_motion(&mut self) -> Option<u32> {
        self.step_tree_move_previews();
        self.step_board_motion();
        let next = [
            self.tree_move_previews_deadline(),
            self.board_motion_deadline(),
        ]
        .into_iter()
        .flatten()
        .min()?;
        let wait = next.saturating_duration_since(std::time::Instant::now());
        Some(wait.as_millis().clamp(1, u32::MAX as u128) as u32)
    }

    /// The panel, settled and folded, and what the operation did.
    fn answer(&mut self) -> Result<msg::WidgetFrame> {
        self.wake = self.step_motion();
        if self.wake.is_some() {
            self.stale = true;
        }
        self.settle();
        let out = std::mem::take(&mut self.out);
        if let Some(why) = out.refused {
            return Err(err(Code::Unsupported, why));
        }
        let (mirror, reader) = self.page_report();
        let (rows, cursor, at) = self.paint();
        Ok(msg::WidgetFrame {
            mirror,
            reader,
            at,
            scrim: self
                .float
                .as_ref()
                .is_some_and(|f| f.spot == FloatSpot::Centered),
            wake: self.wake,
            plugin: self.key.plugin.clone(),
            panel: self.key.id,
            rows,
            cursor,
            focus_key: self
                .registry
                .focus_key(&self.key)
                .unwrap_or_default()
                .to_string(),
            events: out.events,
            clipboard: out.clipboard,
            paste: out.paste,
            consumed: out.consumed.unwrap_or(false),
            action: out.action,
            chord: self
                .chord
                .iter()
                .map(|(c, m)| crate::input::keybindings::format_keybinding(c, m))
                .collect::<Vec<_>>()
                .join(" "),
            pressed: out.pressed,
            keyboard: out.keyboard,
            closed: out.closed,
        })
    }

    /// For a page: its rows, when the tree was laid out since they were last
    /// sent and they changed (`app::pane_mirror`'s, the editor's page's
    /// buffer); and where its reader moved, in those rows.
    fn page_report(&mut self) -> (Option<Vec<String>>, Option<msg::WidgetReader>) {
        if self.page.is_none() {
            return (None, None);
        }
        let mut sent = None;
        if std::mem::take(&mut self.relaid) {
            let vp = self.page_viewport(&self.key);
            let rows = self.ui.as_mut().and_then(|ui| {
                let root = ui.find_by_key(&crate::view::shell::splits::content_key(LEAF))?;
                Some(crate::app::pane_mirror::mirror_of(ui, root, vp).rows)
            });
            if let Some(rows) = rows.filter(|r| *r != self.mirror) {
                self.mirror = rows.clone();
                sent = Some(rows);
            }
        }
        let reader = self.seat.take().map(|((row, col), extend)| {
            let line = self
                .mirror
                .get(row as usize)
                .map(String::as_str)
                .unwrap_or("");
            let byte = crate::app::page_reader::byte_at_display_col(line, col);
            msg::WidgetReader {
                at: [row, byte as u32],
                extend,
            }
        });
        (sent, reader)
    }

    /// A section takes the keyboard: the plugin hears `focus`, as the
    /// editor's `refocus_floating_panel` tells it. Nothing changes, and
    /// nothing is told, when it has it already.
    fn take_keyboard(&mut self) {
        if self.focused {
            return;
        }
        self.focused = true;
        self.stale = true;
        self.out.keyboard = Some(true);
        let key = self.key.clone();
        let widget_key = self.focus_key_now();
        self.emit_widget_event(
            &key,
            widget_key,
            "focus".into(),
            serde_json::json!({ "previous": "(re-focus)" }),
        );
    }

    /// A section gives the keyboard up: the plugin hears `blur` with
    /// `payload`, as the editor's `blur_floating_panel` tells it.
    fn give_up_keyboard(&mut self, payload: serde_json::Value) {
        if !self.focused {
            return;
        }
        self.focused = false;
        self.stale = true;
        self.out.keyboard = Some(false);
        let key = self.key.clone();
        let widget_key = self.focus_key_now();
        self.emit_widget_event(&key, widget_key, "blur".into(), payload);
    }

    /// The panel closed under its plugin: it hears `cancel`, and the panel
    /// goes.
    fn cancel(&mut self) {
        let key = self.key.clone();
        let widget_key = self.focus_key_now();
        self.emit_widget_event(&key, widget_key, "cancel".into(), serde_json::json!({}));
        self.out.closed = true;
    }

    fn focus_key_now(&self) -> String {
        self.registry
            .focus_key(&self.key)
            .unwrap_or_default()
            .to_string()
    }

    /// The last frame folded into cells, by the same fold and palette the
    /// terminal paints with, grouped into runs of one style; and, for a
    /// floating panel, where its box is in the page (only the box's cells
    /// are sent: the rest of the page is not the panel's).
    #[allow(clippy::type_complexity)]
    fn paint(&self) -> (Vec<Vec<msg::WidgetRun>>, Option<[u16; 2]>, Option<[u16; 2]>) {
        use ratatui::buffer::Buffer;
        use ratatui::layout::Rect;
        let Some(ui) = self.ui.as_ref() else {
            return (Vec::new(), None, None);
        };
        let (page_w, box_h) = self.size;
        // A toolbar is as tall as its controls laid out; the rest of its box
        // is not its. A floating panel's box is where the layout put it.
        let (x0, y0, w, h) = match self.place {
            Place::Toolbar => (
                0,
                0,
                page_w,
                ui.find_by_key(&crate::view::shell::panel::interior_key(self.slot()))
                    .map(|id| ui.rect_of(id).h.min(box_h))
                    .unwrap_or(0),
            ),
            Place::Floating => self.float_box(ui),
            Place::Pane | Place::Section => (0, 0, page_w, box_h),
        };
        let mut buf = Buffer::empty(Rect::new(0, 0, page_w, box_h));
        let palette = ShellPalette::new(self.ink.theme.clone());
        let spec = ui.spec();
        crate::view::shell::fold::fold(
            spec,
            &mut buf,
            &palette,
            &mut crate::view::shell::fold::SkipHosts,
        );
        let rows = (y0..y0 + h).map(|y| runs(&buf, y, x0, w)).collect();
        let cursor = spec
            .cursor
            .as_ref()
            .filter(|c| c.visible)
            .map(|c| (c.pos.x - x0 as i32, c.pos.y - y0 as i32))
            .filter(|(x, y)| (0..w as i32).contains(x) && (0..h as i32).contains(y))
            .map(|(x, y)| [x as u16, y as u16]);
        let at = (self.place == Place::Floating).then_some([x0, y0]);
        (rows, cursor, at)
    }

    /// One fact the tree raised, applied as the editor applies it for a
    /// pane-mounted panel.
    fn apply_fact(&mut self, fact: UiFact) {
        let key = self.key.clone();
        // A tree drawn with a move preview's empty row in it reports indexes
        // counting that row; the plugin's rows do not.
        let Some(fact) = self.unspliced(fact) else {
            return;
        };
        match fact {
            // A row or a card dragged: what it means is the editor's
            // (`app::panel_drag`), and what it leads to — the press as the
            // click it was, a row's hover — is applied as any fact is.
            fact @ (UiFact::WidgetDragStart { .. }
            | UiFact::WidgetDragOver { .. }
            | UiFact::WidgetDragLeave { .. }
            | UiFact::WidgetDrop { .. }) => {
                if let Some(next) = self.widget_drag_fact(fact) {
                    self.apply_fact(next);
                }
            }
            UiFact::WidgetHit {
                event,
                byte,
                clicks,
                ..
            } => self.widget_pressed(&key, &event, byte, clicks),
            UiFact::WidgetFocus { widget, .. } => self.focus_landed(&key, widget),
            UiFact::WidgetPan { widget, delta, .. } => {
                self.pan_widget_by_key(&key, &widget, delta);
            }
            UiFact::WidgetHover {
                widget,
                item,
                entered,
                ..
            } => self.hover_memo(&key, widget, item, entered),
            UiFact::WidgetProsePress {
                widget, byte, mods, ..
            } => self.prose_pressed(&key, widget, byte, mods.shift),
            UiFact::WidgetProseDrag {
                widget,
                byte,
                above,
                ..
            } => self.prose_dragged(&widget, byte, above),
            UiFact::WidgetProseRelease { .. } => self.prose_released(),
            UiFact::PanelKey(_) => {
                let Some((code, modifiers)) = self.key_now else {
                    return;
                };
                let pane = matches!(self.place, Place::Pane | Place::Toolbar);
                // Only a centred or anchored floating panel is modal: its
                // Esc cancels it, as the editor's does.
                let modal = self
                    .float
                    .as_ref()
                    .is_some_and(|f| f.spot != FloatSpot::Dock);
                let taken = match self.route_panel_key(&key, !modal, pane, code, modifiers) {
                    PanelKeyRest::Taken => true,
                    PanelKeyRest::Declined => false,
                    // A section leaves on Esc and on a key it passes on, as
                    // the editor's `dispatch_widget_panel_key` has it; a
                    // pane's panel is never asked to.
                    PanelKeyRest::Blur if !pane => {
                        self.give_up_keyboard(serde_json::json!({}));
                        true
                    }
                    PanelKeyRest::BlurUnconsumed if !pane => {
                        self.give_up_keyboard(serde_json::json!({ "passed_on": true }));
                        false
                    }
                    // A modal panel's Esc: its plugin hears `cancel` and
                    // the panel goes, as the editor's
                    // `dispatch_widget_panel_key` has it.
                    PanelKeyRest::CancelAndUnmount if modal => {
                        self.cancel();
                        true
                    }
                    // Only a modal panel cancels on a key; were another
                    // asked to, the key would be the client's, as a
                    // declined one is.
                    PanelKeyRest::Blur
                    | PanelKeyRest::BlurUnconsumed
                    | PanelKeyRest::CancelAndUnmount => false,
                };
                self.out.consumed = Some(taken);
            }
            // A shortcut, or a key going on with a chord, the interior's
            // keymap took ahead of the focused control.
            UiFact::ChordPending { code, modifiers } => self.chord_goes_on(code, modifiers),
            UiFact::ChordAbandoned => self.chord_over(),
            // A key a toolbar control leaves to the prompt's input (one that
            // types or steps the results): the client's.
            UiFact::PromptKey => self.out.consumed = Some(false),
            // A press on a section's dead space: it takes the keyboard, as
            // the editor's `focus_sidebar_section` gives it.
            UiFact::SectionFocus { .. } => self.take_keyboard(),
            // A floating panel's `[×]`, or a press away from an anchored
            // one: its plugin hears `cancel` and it goes, as the editor's
            // `dismiss_floating_panel_with_cancel` has it.
            UiFact::PanelClosed if self.place == Place::Floating => self.cancel(),
            // A press on the dock's column (a right one too: it focuses the
            // dock before the menu its widget raises), as the editor's
            // `refocus_floating_panel` gives it the keyboard.
            UiFact::DockFocus | UiFact::DockContext { .. } if self.slot() == Slot::Dock => {
                self.take_keyboard()
            }
            UiFact::DockHover(over) if self.slot() == Slot::Dock => {
                if let Some(f) = self.float.as_mut() {
                    f.hovered = over;
                }
                self.stale = true;
            }
            // The dock's width grip: the column is the client's, which sizes
            // it with its own sash.
            UiFact::DockResizeBegin
            | UiFact::Hover(_)
            | UiFact::GripDrag { .. }
            | UiFact::GripRelease { .. }
                if self.slot() == Slot::Dock => {}
            // A press no widget took: the panel's own surface. The client
            // focuses what holds the panel. On a page whose focus follows its
            // reader it is where the reader now is, and holds the pointer
            // for a sweep, as the editor's `press_moved_the_page_reader`.
            UiFact::PaneContentPress { x, y, .. } => {
                if self.page_pressed_at(&key, x, y) {
                    self.sweeping = true;
                }
                self.out.pressed = Some([x, y]);
            }
            // The sweep the press armed: the selection grows to the pointer.
            UiFact::PaneContentDrag { x, y, .. } if self.sweeping => self.page_swept_to(&key, x, y),
            UiFact::PaneContentRelease { .. } => self.sweeping = false,
            // A panel that is not a page captures no sweep, and a pane's
            // keyboard is the tree's focus: the editor does nothing with
            // these for a pane-mounted panel either.
            UiFact::PaneContentDrag { .. } | UiFact::PanelKeyboard { .. } => {}
            // What the editor ignores for a pane-mounted panel: its wheel is
            // its viewports' own, it raises no context menu, and it has no
            // pop-over or overlay.
            UiFact::WidgetWheel { .. }
            | UiFact::WidgetContext { .. }
            | UiFact::WidgetPopupHover { .. }
            | UiFact::WidgetPopupDismiss { .. }
            | UiFact::WidgetOverlayDismiss { .. } => {}
            other => self.refuse(format!("a widget panel here does not apply {other:?}")),
        }
    }

    fn refuse(&mut self, why: String) {
        self.out.refused.get_or_insert(why);
    }
}

/// Row `y` of `buf`, the `w` cells from `x0`, as runs of one style. A wide
/// glyph's continuation cells are part of the glyph, not text of their own.
pub(super) fn runs(buf: &ratatui::buffer::Buffer, y: u16, x0: u16, w: u16) -> Vec<msg::WidgetRun> {
    use ratatui::style::Modifier;
    use unicode_width::UnicodeWidthStr;
    let mut out: Vec<msg::WidgetRun> = Vec::new();
    let mut x = x0;
    while x < x0 + w {
        let Some(cell) = buf.cell((x, y)) else {
            break;
        };
        let symbol = cell.symbol();
        x += (symbol.width() as u16).max(1);
        let m = cell.modifier;
        let style = msg::WidgetRun {
            text: String::new(),
            fg: colour(cell.fg),
            bg: colour(cell.bg),
            bold: m.contains(Modifier::BOLD),
            dim: m.contains(Modifier::DIM),
            italic: m.contains(Modifier::ITALIC),
            underline: m.contains(Modifier::UNDERLINED),
            reversed: m.contains(Modifier::REVERSED),
            strike: m.contains(Modifier::CROSSED_OUT),
        };
        match out.last_mut() {
            Some(last) if same_style(last, &style) => last.text.push_str(symbol),
            _ => out.push(msg::WidgetRun {
                text: symbol.to_string(),
                ..style
            }),
        }
    }
    out
}

/// A floating panel over a page `w` × `h` cells, described as the editor
/// describes it in its frame (`Editor::panel_description` and
/// `panel_interior`): the facts its interior is given (its keyboard, its
/// marker gutter, its labels, its rows' budget, the dock's overlay bars), and
/// then the dock's column, or the centred or anchored box as a layer over
/// the page (`panel::layer_for`), which places it.
fn floating_root(
    f: &Float,
    mut interior: crate::view::shell::panel::Interior,
    focused: bool,
    (w, h): (u16, u16),
) -> fresh_ui::Node<UiMsg> {
    use crate::view::shell::panel::{self, Panel, Spot};
    let docked = f.spot == FloatSpot::Dock;
    interior.keyboard = focused;
    interior.marker_gutter = f.focus_marker;
    interior.label_align = f.label_align;
    interior.avail_height = Some(panel::floating_inner_height(
        h,
        (!docked).then_some(f.height_pct),
    ));
    let spot = match f.spot {
        FloatSpot::Dock => {
            interior.scrollbar_reveal = Some(f.hovered);
            return crate::view::shell::dock::dock(Some(interior), false, focused, false);
        }
        FloatSpot::Centered => Spot::Centered {
            width_pct: f.width_pct,
        },
        FloatSpot::Anchored { x, y } => Spot::Anchored { x, y },
    };
    let centred = f.spot == FloatSpot::Centered;
    let p = Panel {
        spot,
        title: f.title.clone(),
        closable: f.closable,
        focused,
        fullscreen: f.fullscreen,
        fill_height_pct: (f.fill && centred).then_some(f.height_pct),
        frameless: (f.frameless && centred).then(|| crate::app::render::frameless_margin(w, h)),
        interior,
    };
    // The page under the layer: the whole of it is the chrome a panel that
    // is not full-screen is placed within (the client's page has no dock
    // column of the editor's beside it).
    fresh_ui::row()
        .children([fresh_ui::col()
            .flex(1)
            .key(crate::view::shell::frame::chrome_key())])
        .child(panel::layer_for(&p))
}

fn same_style(a: &msg::WidgetRun, b: &msg::WidgetRun) -> bool {
    a.fg == b.fg
        && a.bg == b.bg
        && a.bold == b.bold
        && a.dim == b.dim
        && a.italic == b.italic
        && a.underline == b.underline
        && a.reversed == b.reversed
        && a.strike == b.strike
}

/// A cell's colour as `#rrggbb`; `None` for the ground's own (`Reset`).
pub(crate) fn colour(c: ratatui::style::Color) -> Option<String> {
    use fresh_editor_core::color_support::{painted_rgb, ColorCapability};
    if c == ratatui::style::Color::Reset {
        return None;
    }
    let (r, g, b) = painted_rgb(c, ColorCapability::TrueColor)
        .or_else(|| fresh_editor_core::theme::color_to_rgb(c))?;
    Some(format!("#{r:02x}{g:02x}{b:02x}"))
}

impl crate::app::panel_drag::DragHost for ServerPanel {
    fn widget_drag(&self) -> Option<&crate::app::panel_drag::WidgetDrag> {
        self.widget_drag.as_ref()
    }
    fn widget_drag_mut(&mut self) -> &mut Option<crate::app::panel_drag::WidgetDrag> {
        &mut self.widget_drag
    }
    fn board_motion(&self) -> Option<&crate::app::board_motion::BoardMotion> {
        self.board_motion.as_ref()
    }
    fn board_motion_mut(&mut self) -> &mut Option<crate::app::board_motion::BoardMotion> {
        &mut self.board_motion
    }
    fn tree_move_previews(&self) -> &[crate::app::tree_move_preview::TreeMovePreview] {
        &self.tree_move_previews
    }
    fn tree_move_previews_mut(
        &mut self,
    ) -> &mut Vec<crate::app::tree_move_preview::TreeMovePreview> {
        &mut self.tree_move_previews
    }
    fn drag_now(&self) -> std::time::Instant {
        std::time::Instant::now()
    }
    fn animations(&self) -> bool {
        self.animations
    }
    fn panel_of_slot(&self, slot: &Slot) -> Option<PanelKey> {
        (*slot == self.slot()).then(|| self.key.clone())
    }
}

/// A page here reads the caret of its client's buffer (`widget.read`), and
/// tells the client where to seat it (`WidgetFrame::reader`).
impl PageReader for ServerPanel {
    fn page_anchor(&self, _: &PanelKey) -> Option<Rc<fresh_ui::behavior::Anchor>> {
        self.page.clone()
    }
    fn page_reading(&self, _: &PanelKey) -> Option<(u32, u16)> {
        self.reading
    }
    fn set_page_reading(&mut self, _: &PanelKey, at: (u32, u16)) {
        self.reading = Some(at);
    }
    fn seat_page_caret(&mut self, _: &PanelKey, at: (u32, u16), extend: bool) {
        self.seat = Some((at, extend));
    }
}

impl PanelHost for ServerPanel {
    fn widget_registry(&self) -> &WidgetRegistry {
        &self.registry
    }
    fn widget_registry_mut(&mut self) -> &mut WidgetRegistry {
        &mut self.registry
    }
    fn panel_ui(&self, _: &PanelKey) -> Option<&fresh_ui::Ui<UiMsg>> {
        self.ui.as_ref()
    }
    fn take_panel_ui(&mut self, _: &PanelKey) -> Option<fresh_ui::Ui<UiMsg>> {
        self.ui.take()
    }
    fn restore_panel_ui(&mut self, _: &PanelKey, ui: fresh_ui::Ui<UiMsg>) {
        self.ui = Some(ui);
    }
    fn panel_root(&self, ui: &fresh_ui::Ui<UiMsg>, _: &PanelKey) -> Option<fresh_ui::ElementId> {
        ui.find_by_key(&crate::view::shell::panel::interior_key(self.slot()))
    }
    fn panel_interior(
        &self,
        ui: &fresh_ui::Ui<UiMsg>,
        _: &PanelKey,
    ) -> Option<fresh_ui::ElementId> {
        ui.find_by_key(&crate::view::shell::panel::interior_key(self.slot()))
    }
    /// A pane's panel has no keyboard layer of its own: its keys arrive by
    /// the pane's focus, as the editor's do. A section's keyboard is its
    /// interior, and a floating panel's, as the editor's are.
    fn keyboard_interior(
        &self,
        ui: &fresh_ui::Ui<UiMsg>,
        _: &PanelKey,
    ) -> Option<fresh_ui::ElementId> {
        match self.place {
            Place::Pane | Place::Toolbar => None,
            Place::Section | Place::Floating => {
                ui.find_by_key(&crate::view::shell::panel::interior_key(self.slot()))
            }
        }
    }
    fn lay_out_if_stale(&mut self) {
        let owed = self.stale || self.ui.as_ref().is_some_and(|ui| ui.needs_frame());
        if !owed || self.ui.is_none() {
            return;
        }
        let host = PaneInteriorHost {
            projections: self.projections.clone(),
            reveal: self.reveal.clone(),
            markdown: self.ink.clone(),
            page: self.page.clone(),
            reading: self.reading,
            selection: self.selection.clone(),
            compose: self.compose,
            keymap: self.keymap(),
        };
        let Some(mut interior) = pane_panel_interior(&self.registry, &self.key, host) else {
            return;
        };
        // A move preview playing in one of its trees, or a board card held
        // or moving, is drawn into a copy of the spec, as the editor draws a
        // panel's (`Editor::panel_interior`).
        if !self.tree_move_previews.is_empty() || self.board_motion.is_some() {
            let (spec, states) = self.with_tree_move_previews(
                &self.key,
                interior.spec.clone(),
                (*interior.states).clone(),
            );
            interior.spec = self.with_board_motion(&self.key, spec);
            interior.states = Rc::new(states);
        }
        let (w, h) = self.size;
        let root = match self.place {
            Place::Pane => crate::view::shell::splits::panel_content(LEAF, interior, true),
            // A section's body as the editor's column describes it, with the
            // facts the editor's `panel_interior` gives a section: its
            // keyboard, and its rows as its row budget.
            Place::Section => {
                interior.keyboard = self.focused;
                interior.avail_height = Some(u32::from(h).max(1));
                crate::view::shell::sidebar::focus_on_press(
                    SECTION,
                    crate::view::shell::sidebar::panel_body(SECTION, &interior),
                )
            }
            // The toolbar as the editor's prompt card holds it, at the top
            // of its box and as tall as it lays out.
            Place::Toolbar => fresh_ui::col().child(
                crate::view::shell::overlay_prompt::toolbar_panel(interior)
                    .h(fresh_ui::Sizing::Auto),
            ),
            Place::Floating => match self.float.as_ref() {
                Some(f) => floating_root(f, interior, self.focused, (w, h)),
                None => return,
            },
        };
        if let Some(ui) = self.ui.as_mut() {
            ui.frame(root, fresh_ui::Size::new(w, h));
        }
        self.stale = false;
        self.relaid = true;
    }
    fn mark_description_stale(&mut self) {
        self.stale = true;
    }
    fn apply_ui_messages(&mut self, msgs: Vec<UiMsg>) {
        for m in msgs {
            match m {
                UiMsg::Ui(fact) => self.apply_fact(fact),
                // Only a panel's mode keymap raises an action: a shortcut, or
                // the chord it ended.
                UiMsg::Action(a) => self.run_mode_action(a),
            }
        }
    }
    fn panel_markdown_ink(&self) -> MarkdownInk {
        self.ink.clone()
    }
    fn prose_reveal(&self, _: &PanelKey) -> Rc<fresh_ui::behavior::anchor::Anchor> {
        self.reveal.clone()
    }
    fn emit_widget_event(
        &mut self,
        panel_key: &PanelKey,
        widget_key: String,
        event_type: String,
        payload: serde_json::Value,
    ) {
        let focus_key = self
            .registry
            .focus_key(panel_key)
            .unwrap_or_default()
            .to_string();
        self.out.events.push(msg::WidgetEventOut {
            widget_key,
            event_type,
            payload,
            focus_key,
        });
    }
    fn copy_to_clipboard(&mut self, text: String) {
        self.out.clipboard = Some(text);
    }
    /// A pane's panel's bars are ordinary bars, always shown
    /// (`scrollbar_reveal` is `None`): there is no overlay bar to flash.
    fn flash_scrollbar(&mut self, _: &PanelKey) {}
    /// On a `focusFollowsCursor` page the reader follows focus, as the
    /// editor's does (`PageReader`).
    fn focus_decided(&mut self, panel_key: &PanelKey, new_key: &str) {
        self.seat_reading_row_on_focused_widget(panel_key, new_key);
    }
    fn focus_set_by_plugin(&mut self, panel_key: &PanelKey, widget_key: &str) {
        self.seat_reading_row_on_focused_widget(panel_key, widget_key);
    }
    fn focus_ring_seed(&self, panel_key: &PanelKey, forward: bool) -> Option<String> {
        self.page_ring_seed(panel_key, forward)
    }
    fn spec_replaced(&mut self, _: &PanelKey, spec: &WidgetSpec) {
        self.projections.retain_trees_of(spec);
    }
    fn start_move_preview(
        &mut self,
        panel_key: &PanelKey,
        widget_key: String,
        source_key: String,
        after_key: Option<String>,
        label: String,
    ) {
        self.start_tree_move_preview(panel_key, widget_key, source_key, after_key, label);
    }
    fn end_move_preview(&mut self, panel_key: &PanelKey, widget_key: &str, commit: bool) {
        self.end_tree_move_preview(panel_key, widget_key, commit);
    }
    fn panel_key_meaning(
        &self,
        view: &crate::input::router::WidgetPanelView,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> crate::input::router::WidgetKeyOutcome {
        let resolver = self.resolver.read().unwrap_or_else(|e| e.into_inner());
        crate::input::router::widget_panel_key(view, &resolver, code, modifiers)
    }
    /// A key the focused control passed, resolved against the panel's mode
    /// as the editor's `editor_panel_mode_key` resolves it; the command it
    /// runs is the client's to run (`WidgetFrame::action`).
    fn panel_mode_key(
        &mut self,
        panel_key: &PanelKey,
        code: crossterm::event::KeyCode,
        modifiers: crossterm::event::KeyModifiers,
    ) -> bool {
        use crate::view::shell::panel::Bound;
        let Some(keymap) = self.keymap() else {
            return false;
        };
        let focus_now = self
            .registry
            .focus_key(panel_key)
            .unwrap_or_default()
            .to_string();
        let ev = crossterm::event::KeyEvent::new(code, modifiers);
        match keymap.resolve_passed(&ev, &focus_now) {
            Bound::Run(action) => {
                self.run_mode_action(action);
                true
            }
            Bound::Pending => {
                self.chord_goes_on(code, modifiers);
                true
            }
            Bound::None => {
                self.chord_over();
                false
            }
        }
    }
    /// The clipboard is the client's: it is asked for (`WidgetFrame::paste`)
    /// and arrives as `widget.text`.
    fn paste_into_panel(&mut self, _: &PanelKey) {
        self.out.paste = true;
    }
    fn prose_drag_mut(&mut self) -> &mut Option<(PanelKey, String)> {
        &mut self.prose_drag
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    fn button(key: &str) -> WidgetSpec {
        WidgetSpec::Button {
            label: key.into(),
            focused: false,
            intent: Default::default(),
            key: Some(key.into()),
            disabled: false,
            focusable: true,
            bare: false,
            full_width: false,
            hover_style: None,
            style: None,
        }
    }

    fn list_of(n: usize) -> WidgetSpec {
        serde_json::from_value(serde_json::json!({
            "kind": "list",
            "key": "rows",
            "items": (0..n).map(|i| serde_json::json!({"text": format!("row {i}")})).collect::<Vec<_>>(),
            "itemKeys": (0..n).map(|i| format!("r{i}")).collect::<Vec<_>>(),
        }))
        .expect("a list spec")
    }

    fn col(children: Vec<WidgetSpec>) -> WidgetSpec {
        serde_json::from_value(serde_json::json!({
            "kind": "col",
            "children": children,
        }))
        .expect("a column spec")
    }

    fn mount(w: &Widgets, spec: WidgetSpec) -> msg::WidgetFrame {
        w.mount(
            1,
            msg::WidgetMount {
                plugin: "p".into(),
                panel: 7,
                spec,
                options: Default::default(),
                width: 30,
                height: 8,
                theme: "dark".into(),
                place: String::new(),
                floating: None,
                compose: None,
            },
            Theme::load_builtin("dark").expect("the dark theme"),
            Arc::new(Config::default()),
        )
        .expect("mounted")
    }

    fn text_of(f: &msg::WidgetFrame) -> String {
        f.rows
            .iter()
            .map(|r| r.iter().map(|run| run.text.as_str()).collect::<String>())
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// Where `needle` is drawn in the frame, as a cell.
    fn find(f: &msg::WidgetFrame, needle: &str) -> (i32, i32) {
        for (y, row) in f.rows.iter().enumerate() {
            let line: String = row.iter().map(|r| r.text.as_str()).collect();
            if let Some(b) = line.find(needle) {
                return (line[..b].chars().count() as i32, y as i32);
            }
        }
        panic!("{needle:?} is not drawn:\n{}", text_of(f));
    }

    #[test]
    fn a_mounted_panel_is_drawn_as_the_editor_draws_it() {
        let w = Widgets::default();
        let f = mount(&w, col(vec![button("Save"), list_of(3)]));
        let text = text_of(&f);
        assert!(text.contains("Save"), "{text}");
        assert!(text.contains("row 0"), "{text}");
        assert_eq!(f.rows.len(), 8);
        assert_eq!((f.plugin.as_str(), f.panel), ("p", 7));
    }

    #[test]
    fn a_press_on_a_button_is_the_plugins_event() {
        let w = Widgets::default();
        let f = mount(&w, col(vec![button("Save"), list_of(3)]));
        let (x, y) = find(&f, "Save");
        let press = |kind: &str| msg::WidgetPointer {
            plugin: "p".into(),
            panel: 7,
            input: msg::PointerInput {
                kind: kind.into(),
                x,
                y,
                clicks: 1,
                ..Default::default()
            },
        };
        let mut events = w.pointer(1, press("press")).expect("pressed").events;
        events.extend(w.pointer(1, press("release")).expect("released").events);
        assert!(
            events
                .iter()
                .any(|e| e.widget_key == "Save" && e.event_type == "activate"),
            "{events:?}"
        );
    }

    #[test]
    fn a_key_on_the_focused_list_moves_its_selection() {
        let w = Widgets::default();
        mount(&w, list_of(3));
        let f = w
            .key(
                1,
                msg::WidgetKey {
                    plugin: "p".into(),
                    panel: 7,
                    key: "Down".into(),
                    mode: String::new(),
                    text: String::new(),
                },
            )
            .expect("keyed");
        assert!(f.consumed);
        assert!(
            f.events
                .iter()
                .any(|e| e.widget_key == "rows" && e.event_type == "select"),
            "{:?}",
            f.events
        );
    }

    #[test]
    fn an_unmounted_panel_is_gone() {
        let w = Widgets::default();
        mount(&w, button("Save"));
        w.unmount(
            1,
            msg::WidgetUnmount {
                plugin: "p".into(),
                panel: 7,
            },
        )
        .expect("unmounted");
        let gone = w.update(
            1,
            msg::WidgetUpdate {
                plugin: "p".into(),
                panel: 7,
                spec: button("Save"),
            },
        );
        assert!(gone.is_err());
    }

    #[test]
    fn a_client_that_goes_takes_its_panels() {
        let w = Widgets::default();
        mount(&w, button("Save"));
        w.drop_client(1);
        let gone = w.resize(
            1,
            msg::WidgetResize {
                plugin: "p".into(),
                panel: 7,
                width: 10,
                height: 2,
                compose: None,
            },
        );
        assert!(gone.is_err());
    }

    /// A page as the welcome screen mounts one (`page`, `focusFollowsCursor`)
    /// in a pane 30 × 8: twelve rows of prose, a `Save` button, and twelve
    /// rows more, so its window has somewhere to scroll.
    fn mount_page(w: &Widgets, place: &str) -> Result<msg::WidgetFrame> {
        let prose = |from: usize| -> WidgetSpec {
            serde_json::from_value(serde_json::json!({
                "kind": "raw",
                "entries": (from..from + 12)
                    .map(|i| serde_json::json!({"text": format!("line {i}")}))
                    .collect::<Vec<_>>(),
            }))
            .expect("a raw spec")
        };
        let options: fresh_core::api::WidgetPanelOptions = serde_json::from_value(
            serde_json::json!({"page": true, "focusFollowsCursor": true, "autoFocusFirst": false}),
        )
        .expect("page options");
        w.mount(
            1,
            msg::WidgetMount {
                plugin: "p".into(),
                panel: 7,
                spec: col(vec![prose(0), button("Save"), prose(12)]),
                options,
                width: 30,
                height: 8,
                theme: "dark".into(),
                place: place.into(),
                floating: None,
                compose: None,
            },
            Theme::load_builtin("dark").expect("the dark theme"),
            Arc::new(Config::default()),
        )
    }

    /// The caret of the page's buffer reported at `[row, byte]`.
    fn read_at(w: &Widgets, at: [u32; 2], anchor: Option<[u32; 2]>) -> msg::WidgetFrame {
        w.read(
            1,
            msg::WidgetRead {
                plugin: "p".into(),
                panel: 7,
                at,
                anchor,
            },
        )
        .expect("read")
    }

    /// Where `needle` is in the page's rows, as `[row, byte]`.
    fn in_mirror(rows: &[String], needle: &str) -> [u32; 2] {
        rows.iter()
            .enumerate()
            .find_map(|(y, r)| r.find(needle).map(|b| [y as u32, b as u32]))
            .unwrap_or_else(|| panic!("{needle:?} is not in the page's rows: {rows:?}"))
    }

    #[test]
    fn a_page_is_mirrored_whole_and_its_reader_follows_the_reported_caret() {
        let w = Widgets::default();
        let f = mount_page(&w, "").expect("a page is hosted in a pane");
        let rows = f.mirror.expect("its rows, as its buffer's lines");
        assert!(
            rows.len() > 24,
            "every row of the page, not its window's: {rows:?}"
        );
        assert_eq!(rows[0].trim(), "line 0");
        assert_eq!(f.focus_key, "", "nothing focused at rest");
        let save = in_mirror(&rows, "Save");
        // The caret onto the button's row and column: the window brings it
        // into view and the keyboard points at it.
        let f = read_at(&w, save, None);
        assert_eq!(f.focus_key, "Save");
        assert!(text_of(&f).contains("Save"), "{}", text_of(&f));
        assert!(!text_of(&f).contains("line 0"), "{}", text_of(&f));
        assert!(f.reader.is_none(), "the client's own move is not sent back");
        assert!(
            f.mirror.is_none(),
            "rows that did not change are not sent again"
        );
        // On prose, nothing is focused: the reader is not on a control.
        let f = read_at(&w, [0, 0], None);
        assert_eq!(f.focus_key, "");
        assert!(text_of(&f).contains("line 0"), "{}", text_of(&f));
    }

    #[test]
    fn a_tab_on_a_page_seats_its_reader_on_the_control_it_focuses() {
        let w = Widgets::default();
        let rows = mount_page(&w, "").expect("mounted").mirror.expect("rows");
        let save = in_mirror(&rows, "Save");
        let f = mode_key(&w, "Tab", "");
        assert_eq!(f.focus_key, "Save");
        let reader = f.reader.expect("the reader moved onto the button");
        assert_eq!(reader.at[0], save[0], "{reader:?}");
        assert!(!reader.extend);
    }

    #[test]
    fn a_page_key_moves_the_pages_window_and_leaves_the_caret_to_the_client() {
        let w = Widgets::default();
        mount_page(&w, "").expect("mounted");
        let f = mode_key(&w, "PageDown", "");
        assert!(!f.consumed, "the caret's move is the client's");
        assert!(!text_of(&f).contains("line 0"), "{}", text_of(&f));
    }

    #[test]
    fn a_press_on_a_page_moves_its_reader_and_a_drag_sweeps_from_it() {
        let w = Widgets::default();
        let f = mount_page(&w, "").expect("mounted");
        let rows = f.mirror.clone().expect("rows");
        let [row, byte] = in_mirror(&rows, "line 2");
        let (x, y) = find(&f, "line 2");
        let f = pointer_at(&w, "press", (x + 2, y));
        let reader = f.reader.expect("the press seats the caret");
        assert_eq!((reader.at, reader.extend), ([row, byte + 2], false));
        assert_eq!(f.focus_key, "", "prose: nothing focused");
        let f = pointer_at(&w, "move", (x + 1, y + 1));
        let reader = f.reader.expect("the drag sweeps");
        assert_eq!((reader.at, reader.extend), ([row + 1, byte + 1], true));
        pointer_at(&w, "release", (x + 1, y + 1));
    }

    #[test]
    fn a_page_anywhere_but_a_pane_is_refused() {
        let w = Widgets::default();
        let e = mount_page(&w, "section").expect_err("a section is no page");
        assert_eq!(
            crate::workspace_server::host::error::code_of(&e),
            Code::Unsupported
        );
    }

    /// A contents tree as `markdown_toc` mounts it: one row per heading.
    fn outline(titles: &[&str]) -> WidgetSpec {
        serde_json::from_value(serde_json::json!({
            "kind": "tree",
            "key": "toc",
            "nodes": titles.iter().map(|t| serde_json::json!({
                "text": {"text": t},
                "depth": 0,
                "hasChildren": false,
            })).collect::<Vec<_>>(),
            "itemKeys": (0..titles.len()).map(|i| i.to_string()).collect::<Vec<_>>(),
            "selectedIndex": -1,
            "expandedKeys": [],
            "checkable": false,
            "itemHeight": 1,
            "cardBorders": false,
            "toggleOnClick": false,
            "indentCols": 1,
        }))
        .expect("a tree spec")
    }

    fn mount_section(w: &Widgets, spec: WidgetSpec) -> msg::WidgetFrame {
        w.mount(
            1,
            msg::WidgetMount {
                plugin: "p".into(),
                panel: 1,
                spec,
                options: Default::default(),
                width: 24,
                height: 6,
                theme: "dark".into(),
                place: "section".into(),
                floating: None,
                compose: None,
            },
            Theme::load_builtin("dark").expect("the dark theme"),
            Arc::new(Config::default()),
        )
        .expect("mounted as a section")
    }

    fn focus(w: &Widgets, focused: bool) -> msg::WidgetFrame {
        w.focus(
            1,
            msg::WidgetFocus {
                plugin: "p".into(),
                panel: 1,
                focused,
            },
        )
        .expect("focus")
    }

    fn section_key(w: &Widgets, key: &str) -> msg::WidgetFrame {
        w.key(
            1,
            msg::WidgetKey {
                plugin: "p".into(),
                panel: 1,
                key: key.into(),
                mode: String::new(),
                text: String::new(),
            },
        )
        .expect("keyed")
    }

    fn heard(f: &msg::WidgetFrame, event_type: &str) -> bool {
        f.events.iter().any(|e| e.event_type == event_type)
    }

    #[test]
    fn a_section_is_drawn_as_the_editor_draws_a_sidebar_section() {
        let w = Widgets::default();
        let f = mount_section(&w, outline(&["Title", "Second"]));
        let text = text_of(&f);
        assert!(text.contains("Title"), "{text}");
        assert!(text.contains("Second"), "{text}");
        assert_eq!(f.rows.len(), 6);
        // Mounted without the keyboard, and nothing said about it.
        assert_eq!(f.keyboard, None);
        assert!(f.events.is_empty(), "{:?}", f.events);
    }

    #[test]
    fn a_section_takes_the_keyboard_once_and_its_plugin_hears_focus() {
        let w = Widgets::default();
        mount_section(&w, outline(&["Title", "Second"]));
        let f = focus(&w, true);
        assert!(heard(&f, "focus"), "{:?}", f.events);
        assert_eq!(f.keyboard, Some(true));
        // Taking what it has changes nothing, and says nothing.
        let again = focus(&w, true);
        assert!(again.events.is_empty(), "{:?}", again.events);
        assert_eq!(again.keyboard, None);
        let f = focus(&w, false);
        assert!(heard(&f, "blur"), "{:?}", f.events);
        assert_eq!(f.keyboard, Some(false));
    }

    #[test]
    fn a_focused_section_browses_with_the_arrows_and_leaves_on_esc() {
        let w = Widgets::default();
        mount_section(&w, outline(&["Title", "Second", "Third"]));
        focus(&w, true);
        let down = section_key(&w, "Down");
        assert!(down.consumed);
        // An arrow's `select` is untagged: only a click says `via`.
        let select = down
            .events
            .iter()
            .find(|e| e.widget_key == "toc" && e.event_type == "select")
            .unwrap_or_else(|| panic!("no select: {:?}", down.events));
        assert!(select.payload.get("via").is_none(), "{select:?}");
        // Esc gives the keyboard up, as a section's does in the editor.
        let esc = section_key(&w, "Esc");
        assert!(esc.consumed);
        assert!(heard(&esc, "blur"), "{:?}", esc.events);
        assert_eq!(esc.keyboard, Some(false));
    }

    #[test]
    fn a_press_on_a_sections_row_is_a_click_select() {
        let w = Widgets::default();
        let f = mount_section(&w, outline(&["Title", "Second"]));
        let (x, y) = find(&f, "Second");
        let press = |kind: &str| msg::WidgetPointer {
            plugin: "p".into(),
            panel: 1,
            input: msg::PointerInput {
                kind: kind.into(),
                x,
                y,
                clicks: 1,
                ..Default::default()
            },
        };
        let mut events = w.pointer(1, press("press")).expect("pressed").events;
        events.extend(w.pointer(1, press("release")).expect("released").events);
        let select = events
            .iter()
            .find(|e| e.event_type == "select")
            .unwrap_or_else(|| panic!("no select: {events:?}"));
        assert_eq!(select.payload.get("via"), Some(&serde_json::json!("click")));
        assert_eq!(select.payload.get("index"), Some(&serde_json::json!(1)));
    }

    #[test]
    fn a_closed_section_is_its_plugins_cancel_and_goes() {
        let w = Widgets::default();
        mount_section(&w, outline(&["Title"]));
        let f = w
            .close(
                1,
                msg::WidgetClose {
                    plugin: "p".into(),
                    panel: 1,
                },
            )
            .expect("closed");
        assert!(heard(&f, "cancel"), "{:?}", f.events);
        assert!(f.closed);
        let gone = w.focus(
            1,
            msg::WidgetFocus {
                plugin: "p".into(),
                panel: 1,
                focused: true,
            },
        );
        assert_eq!(
            crate::workspace_server::host::error::code_of(&gone.expect_err("gone")),
            Code::NotFound
        );
    }

    #[test]
    fn a_panes_panel_has_no_keyboard_or_close_of_its_own() {
        let w = Widgets::default();
        mount(&w, button("Save"));
        let focus = w.focus(
            1,
            msg::WidgetFocus {
                plugin: "p".into(),
                panel: 7,
                focused: true,
            },
        );
        assert_eq!(
            crate::workspace_server::host::error::code_of(&focus.expect_err("refused")),
            Code::Unsupported
        );
        let close = w.close(
            1,
            msg::WidgetClose {
                plugin: "p".into(),
                panel: 7,
            },
        );
        assert_eq!(
            crate::workspace_server::host::error::code_of(&close.expect_err("refused")),
            Code::Unsupported
        );
    }

    #[test]
    fn a_place_not_hosted_is_refused_by_name() {
        let w = Widgets::default();
        let refused = w.mount(
            1,
            msg::WidgetMount {
                plugin: "p".into(),
                panel: 7,
                spec: button("Save"),
                options: Default::default(),
                width: 30,
                height: 8,
                theme: "dark".into(),
                place: "window".into(),
                floating: None,
                compose: None,
            },
            Theme::load_builtin("dark").expect("the dark theme"),
            Arc::new(Config::default()),
        );
        let e = refused.expect_err("a panel placed in a window is not hosted");
        assert_eq!(
            crate::workspace_server::host::error::code_of(&e),
            Code::Unsupported
        );
        assert!(e.to_string().contains("window"), "{e}");
    }

    fn mode_key(w: &Widgets, key: &str, mode: &str) -> msg::WidgetFrame {
        w.key(
            1,
            msg::WidgetKey {
                plugin: "p".into(),
                panel: 7,
                key: key.into(),
                mode: mode.into(),
                text: String::new(),
            },
        )
        .expect("keyed")
    }

    fn define_mode(w: &Widgets, bindings: &[(&str, &str)], shortcuts: &[&str]) {
        w.mode(
            1,
            msg::WidgetMode {
                name: "m".into(),
                bindings: bindings
                    .iter()
                    .map(|(k, c)| (k.to_string(), c.to_string()))
                    .collect(),
                shortcuts: shortcuts.iter().map(|k| k.to_string()).collect(),
                ..Default::default()
            },
            Arc::new(Config::default()),
        )
        .expect("defined");
    }

    #[test]
    fn a_chord_of_the_panels_mode_is_held_key_by_key_and_runs_its_command() {
        let w = Widgets::default();
        define_mode(&w, &[("z a", "collapse_all"), ("q", "quit_panel")], &[]);
        mount(&w, button("Save"));
        let z = mode_key(&w, "z", "m");
        assert!(z.consumed, "the chord's first key is the mode's");
        assert_eq!(z.action, None);
        // The chord as the editor shows a key (`format_keybinding`).
        assert_eq!(z.chord, "Z");
        let a = mode_key(&w, "a", "m");
        assert!(a.consumed);
        assert_eq!(a.action.as_deref(), Some("collapse_all"));
        assert_eq!(a.chord, "", "the chord is over");
        // A single key of the mode, which the focused button leaves.
        let q = mode_key(&w, "q", "m");
        assert_eq!(q.action.as_deref(), Some("quit_panel"));
    }

    /// A key that ends no chord abandons it (the keymap's capture leg
    /// reports `ChordAbandoned` and lets the key go on), and the key is then
    /// routed as any other, by the editor's `route_panel_key`: a printable
    /// one is the pane's panel's even when nothing takes it (the router's
    /// "the field declined the character and no binding wanted it"), as the
    /// editor's `dispatch_pane_panel_key` answers; a modified one falls
    /// through to the buffer, which here is the client.
    #[test]
    fn a_key_that_ends_no_chord_abandons_it() {
        let w = Widgets::default();
        define_mode(&w, &[("z a", "collapse_all")], &[]);
        mount(&w, button("Save"));
        assert_eq!(mode_key(&w, "z", "m").chord, "Z");
        let x = mode_key(&w, "x", "m");
        assert_eq!(x.action, None);
        assert_eq!(x.chord, "", "the chord is abandoned");
        assert!(x.consumed, "a printable key is the pane's panel's");
        assert_eq!(mode_key(&w, "z", "m").chord, "Z");
        let cx = mode_key(&w, "C-x", "m");
        assert_eq!((cx.action, cx.chord.as_str()), (None, ""));
        assert!(!cx.consumed, "a modified key nothing binds is the client's");
        // Without the mode, its keys start no chord and run nothing.
        let z = mode_key(&w, "z", "");
        assert_eq!((z.action, z.chord.as_str()), (None, ""));
    }

    #[test]
    fn a_shortcut_of_the_mode_runs_ahead_of_the_focused_control() {
        let w = Widgets::default();
        define_mode(&w, &[("Enter", "submit")], &["Enter"]);
        let f = mount(&w, button("Save"));
        assert_eq!(f.focus_key, "Save");
        let enter = mode_key(&w, "Enter", "m");
        assert_eq!(enter.action.as_deref(), Some("submit"));
        assert!(
            !enter.events.iter().any(|e| e.event_type == "activate"),
            "the button did not see it: {:?}",
            enter.events
        );
    }

    #[test]
    fn a_mode_defined_again_replaces_its_keys() {
        let w = Widgets::default();
        define_mode(&w, &[("q", "first")], &[]);
        mount(&w, button("Save"));
        define_mode(&w, &[("q", "second")], &[]);
        assert_eq!(mode_key(&w, "q", "m").action.as_deref(), Some("second"));
    }

    fn mount_sized(w: &Widgets, spec: WidgetSpec, width: u16, height: u16) -> msg::WidgetFrame {
        w.mount(
            1,
            msg::WidgetMount {
                plugin: "p".into(),
                panel: 7,
                spec,
                options: Default::default(),
                width,
                height,
                theme: "dark".into(),
                place: String::new(),
                floating: None,
                compose: None,
            },
            Theme::load_builtin("dark").expect("the dark theme"),
            Arc::new(Config::default()),
        )
        .expect("mounted")
    }

    fn pointer_at(w: &Widgets, kind: &str, (x, y): (i32, i32)) -> msg::WidgetFrame {
        w.pointer(
            1,
            msg::WidgetPointer {
                plugin: "p".into(),
                panel: 7,
                input: msg::PointerInput {
                    kind: kind.into(),
                    x,
                    y,
                    clicks: if kind == "press" { 1 } else { 0 },
                    ..Default::default()
                },
            },
        )
        .expect("pointer")
    }

    /// A tree whose rows drag, as the orchestrator's dock has them.
    fn draggable_tree(titles: &[(&str, &str)]) -> WidgetSpec {
        serde_json::from_value(serde_json::json!({
            "kind": "tree",
            "key": "rows",
            "nodes": titles.iter().map(|(_, t)| serde_json::json!({
                "text": {"text": t},
                "depth": 0,
                "hasChildren": false,
                "draggable": true,
            })).collect::<Vec<_>>(),
            "itemKeys": titles.iter().map(|(k, _)| k.to_string()).collect::<Vec<_>>(),
            "selectedIndex": 0,
            "expandedKeys": [],
            "checkable": false,
            "itemHeight": 1,
            "cardBorders": false,
            "toggleOnClick": false,
            "indentCols": 1,
        }))
        .expect("a tree spec")
    }

    /// Every event a gesture's frames carried, in order.
    fn gesture(w: &Widgets, steps: &[(&str, (i32, i32))]) -> Vec<msg::WidgetEventOut> {
        steps
            .iter()
            .flat_map(|(kind, at)| pointer_at(w, kind, *at).events)
            .collect()
    }

    #[test]
    fn a_tree_row_dragged_onto_another_is_dropped_there() {
        let w = Widgets::default();
        let f = mount(
            &w,
            draggable_tree(&[("a", "alpha"), ("b", "beta"), ("c", "gamma")]),
        );
        let (alpha, gamma) = (find(&f, "alpha"), find(&f, "gamma"));
        let events = gesture(&w, &[("press", alpha), ("move", gamma), ("release", gamma)]);
        let of = |t: &str| events.iter().find(|e| e.event_type == t).cloned();
        let drag = of("drag").unwrap_or_else(|| panic!("no drag: {events:?}"));
        assert_eq!(drag.payload["key"], "a");
        assert_eq!(drag.payload["target"], "c");
        let drop = of("drop").unwrap_or_else(|| panic!("no drop: {events:?}"));
        assert_eq!(drop.payload["key"], "a");
        assert_eq!(drop.payload["target"], "c");
        assert!(of("dragend").is_some(), "the drag ends: {events:?}");
    }

    #[test]
    fn a_draggable_row_pressed_and_let_go_in_place_is_a_click() {
        let w = Widgets::default();
        let f = mount(&w, draggable_tree(&[("a", "alpha"), ("b", "beta")]));
        let beta = find(&f, "beta");
        let events = gesture(&w, &[("press", beta), ("release", beta)]);
        assert!(
            !events
                .iter()
                .any(|e| ["drag", "drop", "dragend"].contains(&e.event_type.as_str())),
            "{events:?}"
        );
        let select = events
            .iter()
            .find(|e| e.event_type == "select")
            .unwrap_or_else(|| panic!("no select: {events:?}"));
        assert_eq!(select.payload["index"], 1);
    }

    #[test]
    fn a_trees_move_preview_plays_on_the_servers_clock() {
        let w = Widgets::default();
        mount(
            &w,
            draggable_tree(&[("a", "alpha"), ("b", "beta"), ("c", "gamma")]),
        );
        let mutate = |m: serde_json::Value| {
            w.mutate(
                1,
                msg::WidgetMutate {
                    plugin: "p".into(),
                    panel: 7,
                    mutation: serde_json::from_value(m).expect("a mutation"),
                },
            )
            .expect("mutated")
        };
        let f = mutate(serde_json::json!({
            "kind": "previewTreeMove", "widgetKey": "rows",
            "sourceKey": "a", "afterKey": "c", "label": "alpha",
        }));
        assert!(f.wake.is_some(), "the preview types: it owes frames");
        // Committed, it is made once it has played out: the plugin hears
        // `movepreviewend` from a later frame.
        let mut events = mutate(serde_json::json!({
            "kind": "endTreeMovePreview", "widgetKey": "rows", "commit": true,
        }))
        .events;
        let start = std::time::Instant::now();
        while !events.iter().any(|e| e.event_type == "movepreviewend") {
            assert!(start.elapsed().as_secs() < 10, "the preview never ended");
            std::thread::sleep(std::time::Duration::from_millis(20));
            let tick = w
                .tick(
                    1,
                    msg::WidgetTick {
                        plugin: "p".into(),
                        panel: 7,
                    },
                )
                .expect("ticked");
            events.extend(tick.events);
        }
        let end = events
            .iter()
            .find(|e| e.event_type == "movepreviewend")
            .expect("ended");
        assert_eq!(end.payload["key"], "a");
    }

    #[test]
    fn a_board_card_dragged_to_another_column_is_moved_there() {
        let w = Widgets::default();
        let card = |k: &str| serde_json::json!({"key": k, "lines": [{"text": format!("card {k}")}], "draggable": true});
        let spec: WidgetSpec = serde_json::from_value(serde_json::json!({
            "kind": "board",
            "key": "board",
            "columns": [
                {"key": "todo", "heading": {"text": "Todo"}, "cards": [card("a"), card("b")]},
                {"key": "done", "heading": {"text": "Done"}, "cards": [card("c")]},
            ],
        }))
        .expect("a board spec");
        let f = mount_sized(&w, spec, 60, 16);
        let (a, c) = (find(&f, "card a"), find(&f, "card c"));
        let events = gesture(&w, &[("press", a), ("move", c), ("release", c)]);
        let mv = events
            .iter()
            .find(|e| e.event_type == "move")
            .unwrap_or_else(|| panic!("no move: {events:?}\n{}", text_of(&f)));
        assert_eq!(mv.payload["key"], "a");
        assert_eq!(mv.payload["from"], "todo");
        assert_eq!(mv.payload["to"], "done");
    }

    #[test]
    fn a_prompts_toolbar_wraps_onto_as_many_rows_as_its_controls_need() {
        let w = Widgets::default();
        let names = ["Case", "Whole word", "Regex", "Hidden", "Ignored"];
        let spec: WidgetSpec = serde_json::from_value(serde_json::json!({
            "kind": "row",
            "wrap": true,
            "justifyEnd": false,
            "children": names.iter().map(|n| button(n)).collect::<Vec<_>>(),
        }))
        .expect("a row spec");
        let f = w
            .mount(
                1,
                msg::WidgetMount {
                    plugin: "p".into(),
                    panel: 0,
                    spec,
                    options: Default::default(),
                    width: 24,
                    height: 8,
                    theme: "dark".into(),
                    place: "toolbar".into(),
                    floating: None,
                    compose: None,
                },
                Theme::load_builtin("dark").expect("the dark theme"),
                Arc::new(Config::default()),
            )
            .expect("mounted as a toolbar");
        let text = text_of(&f);
        for n in names {
            assert!(text.contains(n), "{n} is drawn:\n{text}");
        }
        assert!(
            f.rows.len() > 1 && f.rows.len() < 8,
            "as tall as its rows, not its box: {}\n{text}",
            f.rows.len()
        );
    }

    /// A floating panel mounted over a page `w` × `h` cells, as
    /// `mountFloatingWidget` mounts one.
    fn mount_float(
        w: &Widgets,
        spec: WidgetSpec,
        f: msg::WidgetFloat,
        (pw, ph): (u16, u16),
    ) -> msg::WidgetFrame {
        w.mount(
            1,
            msg::WidgetMount {
                plugin: "p".into(),
                panel: 7,
                spec,
                options: Default::default(),
                width: pw,
                height: ph,
                theme: "dark".into(),
                place: "floating".into(),
                floating: Some(f),
                compose: None,
            },
            Theme::load_builtin("dark").expect("the dark theme"),
            Arc::new(Config::default()),
        )
        .expect("mounted floating")
    }

    fn dialog(title: &str) -> msg::WidgetFloat {
        msg::WidgetFloat {
            width_pct: 50,
            height_pct: 50,
            title: Some(title.into()),
            closable: true,
            ..Default::default()
        }
    }

    fn float_op(w: &Widgets, op: &str, arg: f64) -> msg::WidgetFrame {
        w.floating(
            1,
            msg::WidgetFloating {
                plugin: "p".into(),
                panel: 7,
                control: op.into(),
                arg,
            },
        )
        .expect("floating op")
    }

    fn key_on(w: &Widgets, key: &str) -> msg::WidgetFrame {
        w.key(
            1,
            msg::WidgetKey {
                plugin: "p".into(),
                panel: 7,
                key: key.into(),
                mode: String::new(),
                text: String::new(),
            },
        )
        .expect("keyed")
    }

    /// The box's width in cells, from its first row.
    fn box_width(f: &msg::WidgetFrame) -> usize {
        use unicode_width::UnicodeWidthStr;
        f.rows
            .first()
            .map(|r| r.iter().map(|run| run.text.width()).sum())
            .unwrap_or(0)
    }

    #[test]
    fn a_centred_floating_panel_is_placed_in_the_middle_of_the_page() {
        let w = Widgets::default();
        // Two buttons: a box that hugs its rows has a row for each (a list
        // left to size itself would have none to fill: `fill`).
        let f = mount_float(
            &w,
            col(vec![button("Save"), button("Cancel")]),
            dialog("Pick"),
            (80, 24),
        );
        let [x, y] = f.at.expect("a floating panel's box has a place");
        // Half the page wide, centred; as tall as its rows, centred too.
        assert_eq!(box_width(&f), 40, "{}", text_of(&f));
        assert_eq!(x, 20);
        assert!(f.rows.len() < 24, "as tall as its rows: {}", f.rows.len());
        assert_eq!(y as usize, (24 - f.rows.len()) / 2);
        let text = text_of(&f);
        assert!(
            text.lines().next().unwrap().contains("Pick"),
            "its title is on its ring:\n{text}"
        );
        assert!(text.contains("[×]"), "{text}");
        assert!(text.contains("Save") && text.contains("Cancel"), "{text}");
        assert!(f.scrim, "what is behind a centred panel recedes");
    }

    #[test]
    fn a_full_screen_frameless_panel_that_fills_covers_the_page() {
        let w = Widgets::default();
        // As the Workboard mounts itself.
        let board = msg::WidgetFloat {
            width_pct: 100,
            height_pct: 100,
            ..dialog("Board")
        };
        mount_float(&w, list_of(3), board, (80, 24));
        float_op(&w, "fullscreen", 1.0);
        float_op(&w, "fill", 1.0);
        let f = float_op(&w, "frameless", 1.0);
        assert_eq!(f.at, Some([0, 0]));
        assert_eq!(f.rows.len(), 24, "as tall as the page it fills");
        assert_eq!(box_width(&f), 80);
        assert!(
            !text_of(&f).contains("Board"),
            "no ring, so no title:\n{}",
            text_of(&f)
        );
    }

    #[test]
    fn esc_on_a_centred_panel_cancels_it_and_it_goes() {
        let w = Widgets::default();
        mount_float(&w, list_of(3), dialog("Pick"), (80, 24));
        let f = key_on(&w, "Esc");
        assert!(f.consumed);
        assert!(f.closed, "the panel went");
        assert!(heard(&f, "cancel"), "{:?}", f.events);
        let gone = w.update(
            1,
            msg::WidgetUpdate {
                plugin: "p".into(),
                panel: 7,
                spec: list_of(1),
            },
        );
        assert_eq!(
            crate::workspace_server::host::error::code_of(&gone.expect_err("gone")),
            Code::NotFound
        );
    }

    #[test]
    fn a_press_on_the_close_button_cancels_the_panel() {
        let w = Widgets::default();
        let f = mount_float(&w, list_of(3), dialog("Pick"), (80, 24));
        let [x, y] = f.at.expect("placed");
        let (cx, cy) = find(&f, "[×]");
        // The pointer is in the page's cells.
        let at = (cx + x as i32 + 1, cy + y as i32);
        let f = pointer_at(&w, "press", at);
        assert!(f.closed, "{:?}", f.events);
        assert!(heard(&f, "cancel"), "{:?}", f.events);
    }

    #[test]
    fn an_anchored_panel_sits_at_its_cell_and_a_press_away_closes_it() {
        let w = Widgets::default();
        // A menu of two items: as tall as its rows, so it fits below its
        // cell and is not clamped up.
        mount_float(
            &w,
            col(vec![button("Copy"), button("Paste")]),
            dialog("Menu"),
            (80, 24),
        );
        let f = float_op(&w, "anchor", ((3u64 << 16) | 5) as f64);
        assert_eq!(f.at, Some([5, 3]));
        assert!(!f.scrim, "a popup dims nothing");
        assert!(box_width(&f) < 40, "it hugs its rows: {}", box_width(&f));
        let f = pointer_at(&w, "press", (70, 20));
        assert!(f.closed, "a press away from a popup closes it");
        assert!(heard(&f, "cancel"), "{:?}", f.events);
    }

    #[test]
    fn a_docked_panel_is_its_column_and_esc_only_blurs_it() {
        let w = Widgets::default();
        let dock = msg::WidgetFloat {
            width_pct: 30,
            height_pct: 100,
            dock: true,
            title: Some("ignored".into()),
            ..Default::default()
        };
        let f = mount_float(&w, list_of(3), dock, (30, 20));
        assert_eq!(f.at, Some([0, 0]));
        assert_eq!(f.rows.len(), 20);
        assert_eq!(box_width(&f), 30);
        assert!(!f.scrim);
        assert!(!text_of(&f).contains("ignored"), "a dock wears no title");
        let f = key_on(&w, "Esc");
        assert!(!f.closed, "a dock stays");
        assert_eq!(f.keyboard, Some(false), "it gave the keyboard up");
        assert!(heard(&f, "blur"), "{:?}", f.events);
    }

    #[test]
    fn a_floating_panel_moved_to_the_dock_and_back_is_laid_out_there() {
        let w = Widgets::default();
        mount_float(&w, list_of(3), dialog("Pick"), (80, 24));
        let f = float_op(&w, "dock", 0.0);
        assert_eq!(f.at, Some([0, 0]));
        assert_eq!(f.rows.len(), 24);
        let f = float_op(&w, "center", 0.0);
        assert_eq!(f.at.map(|[x, _]| x), Some(20));
        let refused = w.floating(
            1,
            msg::WidgetFloating {
                plugin: "p".into(),
                panel: 7,
                control: "sideways".into(),
                arg: 0.0,
            },
        );
        assert!(refused
            .expect_err("an unknown op")
            .to_string()
            .contains("sideways"));
    }

    #[test]
    fn a_floating_panel_reads_its_keys_against_its_own_mode() {
        let w = Widgets::default();
        define_mode(&w, &[("q", "dialog_quit")], &[]);
        let f = msg::WidgetFloat {
            mode: Some("m".into()),
            ..dialog("Pick")
        };
        mount_float(&w, button("Save"), f, (80, 24));
        // The client's mode is not the panel's: its own is read.
        assert_eq!(key_on(&w, "q").action.as_deref(), Some("dialog_quit"));
    }

    #[test]
    fn a_floating_mount_needs_its_arguments() {
        let w = Widgets::default();
        let refused = w.mount(
            1,
            msg::WidgetMount {
                plugin: "p".into(),
                panel: 7,
                spec: button("Save"),
                options: Default::default(),
                width: 80,
                height: 24,
                theme: "dark".into(),
                place: "floating".into(),
                floating: None,
                compose: None,
            },
            Theme::load_builtin("dark").expect("the dark theme"),
            Arc::new(Config::default()),
        );
        assert_eq!(
            crate::workspace_server::host::error::code_of(&refused.expect_err("refused")),
            Code::BadRequest
        );
    }
}
