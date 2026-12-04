//! The editor's Open File browser, hosted for a client that draws no tree
//! of its own (the web client): what a plugin's `pickFile` opens there.
//!
//! **The editor's browser, not a second one.** Its state and behaviour are
//! the editor's [`FileOpenState`] (the listing, its sort and filter, the
//! selection, the shortcuts, and every step: a path typed, Tab, Enter,
//! Backspace up, a row clicked or double-clicked); it is described by the
//! same function the editor's prompt describes it with
//! ([`FileOpenState::description`]), laid out by the same library into the
//! same dialog (`view::shell::file_browser`), and its keys are read as the
//! editor's browser reads them ([`browser_key`], then the keymap's prompt
//! context). What the client gets back is the dialog folded into cells
//! ([`msg::BrowseFrame`]), the prompt's text, and the file chosen; what it
//! sends is the prompt's text as its input holds it, the keys, and the
//! pointer, in cells.
//!
//! **On the widget panels' thread**, as a panel is: a laid-out tree and the
//! listing's shared storage are not `Send`. A directory's listing is read
//! off that thread, by the request, through the workspace's filesystem (any
//! host), and handed in when it comes, as the editor's async listing is.

use crate::app::file_open::{pick_anchor, Browse, BrowseMode, BrowserPart, FileOpenState};
use crate::app::shell_host::ShellPalette;
use crate::app::types::HoverTarget;
use crate::config::Config;
use crate::input::keybindings::{Action, KeyContext, KeybindingResolver};
use crate::view::file_browser_input::browser_key;
use crate::view::shell::msg::{UiFact, UiMsg};
use crate::view::theme::Theme;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::host::root::Fs;
use crate::workspace_server::host::widgets::{pointer_input, runs, Widgets};
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use std::path::{Path, PathBuf};
use std::sync::Arc;

/// How many settles one step runs before it stops asking (see the widget
/// host's).
const SETTLES: usize = 8;

/// One client's browser: the editor's state, the prompt's text, and the
/// tree the dialog is laid out in.
pub struct HostedBrowser {
    state: FileOpenState,
    input: String,
    ui: fresh_ui::Ui<UiMsg>,
    theme: Arc<Theme>,
    /// The client's keymap: the toggles' keys, shown on them, and the
    /// prompt context's keys.
    keys: KeybindingResolver,
    size: (u16, u16),
    /// The dialog's control under the pointer.
    hover: Option<BrowserPart>,
    /// What the description reads changed since the last layout.
    stale: bool,
    /// The key routed was the browser's.
    consumed: bool,
    /// Where the browser ended: the file chosen, or given up.
    picked: Option<PathBuf>,
    closed: bool,
}

impl HostedBrowser {
    /// Take one step of the editor's browser over the state and the
    /// prompt's text: what it leaves to the host, for a pick. A directory
    /// to list is returned, for the request to read.
    fn step(
        &mut self,
        f: impl FnOnce(&mut FileOpenState, &mut String) -> Browse,
    ) -> Option<PathBuf> {
        let browse = f(&mut self.state, &mut self.input);
        self.stale = true;
        match browse {
            Browse::Stay => None,
            Browse::List(dir) => Some(dir),
            Browse::File { path, .. } => {
                self.picked = Some(path);
                self.closed = true;
                None
            }
            Browse::Cancel => {
                self.closed = true;
                None
            }
            // A pick chooses an existing file: nothing is made, saved or
            // switched to.
            Browse::Create(_) | Browse::Save(_) | Browse::SaveWithoutName | Browse::Folder(_) => {
                None
            }
        }
    }

    /// A key in the editor's notation: the browser's own keys, then the
    /// keymap's prompt context (the toggles' keys, a keymap's own keys for
    /// the prompt's actions).
    fn key(
        &mut self,
        code: crossterm::event::KeyCode,
        mods: crossterm::event::KeyModifiers,
    ) -> Option<PathBuf> {
        let event = crossterm::event::KeyEvent::new(code, mods);
        let bound = self.keys.resolve(&event, KeyContext::Prompt);
        let toggle = match bound {
            Action::FileBrowserToggleHidden => Some(crate::app::file_open::Toggle::ShowHidden),
            Action::FileBrowserToggleDetectEncoding => {
                Some(crate::app::file_open::Toggle::DetectEncoding)
            }
            _ => None,
        };
        if let Some(t) = toggle {
            self.consumed = true;
            return self.step(|state, _| state.toggle(t));
        }
        let action = browser_key(code, mods).unwrap_or(bound);
        let mut taken = None;
        let list = self.step(|state, input| {
            taken = state.on_action(&action, input, BrowseMode::Pick);
            taken.clone().unwrap_or(Browse::Stay)
        });
        self.consumed = taken.is_some();
        list
    }

    /// One fact the dialog raised, applied as the editor applies it.
    fn apply_fact(&mut self, fact: UiFact) -> Option<PathBuf> {
        match fact {
            UiFact::BrowserToggle(t) => self.step(|state, _| state.toggle(t)),
            UiFact::BrowserShortcut(i) => self.step(|state, input| state.press_shortcut(i, input)),
            UiFact::BrowserNavigation => {
                self.state.active_section = crate::app::file_open::FileOpenSection::Navigation;
                self.stale = true;
                None
            }
            UiFact::BrowserSort(mode) => {
                self.state.set_sort_mode(mode);
                self.stale = true;
                None
            }
            UiFact::BrowserSelect(i) => self.step(|state, input| {
                state.select_entry(i, input);
                Browse::Stay
            }),
            UiFact::BrowserActivate(i) => {
                self.step(|state, input| state.activate_entry(i, input, BrowseMode::Pick))
            }
            UiFact::Hover(target) => {
                self.hover = match target {
                    Some(HoverTarget::FileBrowser(part)) => Some(part),
                    _ => None,
                };
                self.stale = true;
                None
            }
            // Nothing else is raised by the dialog alone.
            _ => None,
        }
    }

    /// Apply what the tree produced; the last directory to list.
    fn apply(&mut self, msgs: Vec<UiMsg>) -> Option<PathBuf> {
        let mut list = None;
        for m in msgs {
            if let UiMsg::Ui(fact) = m {
                if let Some(dir) = self.apply_fact(fact) {
                    list = Some(dir);
                }
            }
        }
        list
    }

    /// Lay the dialog out again while anything is owed, applying what each
    /// layout queued.
    fn settle(&mut self) -> Option<PathBuf> {
        let mut list = None;
        for _ in 0..SETTLES {
            if self.stale || self.ui.needs_frame() {
                let keys = &self.keys;
                let browser = self.state.description(
                    self.size.1,
                    |a| keys.get_keybinding_for_action(&a, KeyContext::Prompt),
                    self.hover,
                );
                let root = crate::view::shell::file_browser::content(&browser);
                self.ui
                    .frame(root, fresh_ui::Size::new(self.size.0, self.size.1));
                self.stale = false;
            }
            let msgs = self.ui.take_messages();
            if msgs.is_empty() {
                break;
            }
            if let Some(dir) = self.apply(msgs) {
                list = Some(dir);
            }
        }
        list
    }

    /// Route a pointer event over the settled dialog.
    fn pointer(&mut self, input: fresh_ui::Input) -> Option<PathBuf> {
        let mut list = self.settle();
        let d = self.ui.dispatch(input);
        let mut msgs = d.msgs;
        msgs.extend(self.ui.take_messages());
        if self.ui.needs_frame() {
            self.stale = true;
        }
        if let Some(dir) = self.apply(msgs) {
            list = Some(dir);
        }
        list
    }

    /// The listing of `dir` came: shown, if it is still the one browsed.
    fn listed(
        &mut self,
        dir: &Path,
        result: std::io::Result<Vec<crate::model::filesystem::DirEntry>>,
    ) {
        if self.state.current_dir == dir && self.state.loading {
            self.state.listed(result, &self.input);
            self.stale = true;
        }
    }

    /// The dialog, settled and folded into cells by the fold and palette the
    /// terminal paints with, and where the browser is.
    fn answer(&mut self) -> (msg::BrowseFrame, Option<PathBuf>) {
        let list = self.settle();
        use ratatui::buffer::Buffer;
        use ratatui::layout::Rect;
        let (w, h) = self.size;
        let mut buf = Buffer::empty(Rect::new(0, 0, w, h));
        let palette = ShellPalette::new(self.theme.clone());
        crate::view::shell::fold::fold(
            self.ui.spec(),
            &mut buf,
            &palette,
            &mut crate::view::shell::fold::SkipHosts,
        );
        let frame = msg::BrowseFrame {
            rows: (0..h).map(|y| runs(&buf, y, 0, w)).collect(),
            input: self.input.clone(),
            consumed: std::mem::take(&mut self.consumed),
            picked: self
                .picked
                .as_ref()
                .map(|p| p.to_string_lossy().into_owned()),
            closed: self.closed,
        };
        (frame, list)
    }
}

/// What a request does on the panels' thread: a step of the client's
/// browser, which may leave a directory to list.
type Job = Box<dyn FnOnce(&mut HostedBrowser) -> Option<PathBuf> + Send>;

impl Widgets {
    /// `browse.open`: a new browser for `client` (in place of one it had),
    /// on the workspace's filesystem `fs` at `root`, with the configuration
    /// `config` (its keymap, whether hidden files show) and theme `theme`.
    pub fn browse_open(
        &self,
        client: u64,
        r: msg::BrowseOpen,
        fs: Fs,
        root: &Path,
        config: Arc<Config>,
        theme: Theme,
    ) -> Result<msg::BrowseFrame> {
        if r.width == 0 || r.height == 0 {
            return Err(err(
                Code::BadRequest,
                "a file browser needs a width and a height",
            ));
        }
        let dir = pick_anchor(
            r.directory.as_deref(),
            r.file.as_deref().map(Path::new),
            root,
        );
        let show_hidden = r.show_hidden.unwrap_or(config.file_browser.show_hidden);
        let listing_fs = fs.clone();
        let size = (r.width, r.height);
        let (frame, list) = self.run(move |panels| {
            let mut state = FileOpenState::new(dir.clone(), show_hidden, fs);
            // Listed as the editor's browser starts: loading, at once.
            let first = state.begin_listing(dir.clone());
            let mut b = HostedBrowser {
                state,
                input: String::new(),
                ui: fresh_ui::Ui::new(),
                theme: Arc::new(theme),
                keys: KeybindingResolver::new(&config),
                size,
                hover: None,
                stale: true,
                consumed: false,
                picked: None,
                closed: false,
            };
            let (frame, list) = b.answer();
            panels.browsers.insert(client, b);
            let first = match first {
                Browse::List(dir) => Some(dir),
                _ => None,
            };
            Ok((frame, list.or(first)))
        })?;
        self.browse_list(client, &listing_fs, frame, list)
    }

    /// One step of `client`'s browser, then the listing it asked for.
    fn browse_step(&self, client: u64, fs: &Fs, job: Job) -> Result<msg::BrowseFrame> {
        let (frame, list) = self.run(move |panels| {
            let Some(b) = panels.browsers.get_mut(&client) else {
                return Err(err(
                    Code::NotFound,
                    "no file browser: open one (browse.open)",
                ));
            };
            let list = job(b);
            let (frame, more) = b.answer();
            if b.closed {
                panels.browsers.remove(&client);
            }
            Ok((frame, more.or(list)))
        })?;
        self.browse_list(client, fs, frame, list)
    }

    /// List `dir` for `client`'s browser, if asked, through the workspace's
    /// filesystem off the panels' thread, and hand the listing in: the
    /// browser's frame after it (or `frame`, when nothing was asked).
    fn browse_list(
        &self,
        client: u64,
        fs: &Fs,
        frame: msg::BrowseFrame,
        list: Option<PathBuf>,
    ) -> Result<msg::BrowseFrame> {
        let Some(dir) = list else {
            return Ok(frame);
        };
        let listing = crate::services::fs::manager::list_dir_with_metadata_blocking(&**fs, &dir);
        let (frame, again) = self.run(move |panels| {
            let Some(b) = panels.browsers.get_mut(&client) else {
                return Ok((frame, None));
            };
            b.listed(&dir, listing);
            Ok(b.answer())
        })?;
        self.browse_list(client, fs, frame, again)
    }

    /// `browse.text`: the prompt's text, as the client's input holds it.
    pub fn browse_text(
        &self,
        client: u64,
        fs: &Fs,
        r: msg::BrowseText,
    ) -> Result<msg::BrowseFrame> {
        self.browse_step(
            client,
            fs,
            Box::new(move |b| {
                b.step(|state, input| {
                    *input = r.text;
                    state.filter_typed(input)
                })
            }),
        )
    }

    /// `browse.key`: one key, in the editor's notation.
    pub fn browse_key(&self, client: u64, fs: &Fs, r: msg::BrowseKey) -> Result<msg::BrowseFrame> {
        let key = crate::input::keybindings::parse_key_seq(&r.key)
            .and_then(|seq| seq.single())
            .ok_or_else(|| err(Code::BadRequest, format!("not one key: {:?}", r.key)))?;
        let (code, mods) = (key.code(), key.mods());
        self.browse_step(client, fs, Box::new(move |b| b.key(code, mods)))
    }

    /// `browse.pointer`: a pointer event at a cell of the browser's box.
    pub fn browse_pointer(
        &self,
        client: u64,
        fs: &Fs,
        r: msg::BrowsePointer,
    ) -> Result<msg::BrowseFrame> {
        let input = pointer_input(&r.input)?;
        self.browse_step(client, fs, Box::new(move |b| b.pointer(input)))
    }

    /// `browse.resize`: the browser's box changed size.
    pub fn browse_resize(
        &self,
        client: u64,
        fs: &Fs,
        r: msg::BrowseResize,
    ) -> Result<msg::BrowseFrame> {
        if r.width == 0 || r.height == 0 {
            return Err(err(
                Code::BadRequest,
                "a file browser needs a width and a height",
            ));
        }
        self.browse_step(
            client,
            fs,
            Box::new(move |b| {
                b.size = (r.width, r.height);
                b.stale = true;
                None
            }),
        )
    }

    /// `browse.close`: the client gave its browser up.
    pub fn browse_close(&self, client: u64) -> Result<()> {
        self.run(move |panels| {
            panels.browsers.remove(&client);
            Ok(())
        })
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::StdFileSystem;

    const CLIENT: u64 = 1;

    /// A project: `a.txt`, and `sub/` holding `inner.txt`.
    fn project() -> tempfile::TempDir {
        let root = tempfile::tempdir().unwrap();
        std::fs::write(root.path().join("a.txt"), "a\n").unwrap();
        std::fs::create_dir(root.path().join("sub")).unwrap();
        std::fs::write(root.path().join("sub/inner.txt"), "inner\n").unwrap();
        root
    }

    fn fs() -> Fs {
        Arc::new(StdFileSystem)
    }

    fn open(w: &Widgets, root: &Path) -> msg::BrowseFrame {
        w.browse_open(
            CLIENT,
            msg::BrowseOpen {
                width: 60,
                height: 12,
                theme: "dark".into(),
                directory: None,
                file: None,
                show_hidden: None,
            },
            fs(),
            root,
            Arc::new(Config::default()),
            Theme::load_builtin("dark").expect("the dark theme"),
        )
        .expect("opened")
    }

    fn text_of(f: &msg::BrowseFrame) -> String {
        f.rows
            .iter()
            .map(|r| r.iter().map(|run| run.text.as_str()).collect::<String>())
            .collect::<Vec<_>>()
            .join("\n")
    }

    /// Where `needle` is drawn in the frame, as a cell.
    fn find(f: &msg::BrowseFrame, needle: &str) -> (i32, i32) {
        for (y, row) in f.rows.iter().enumerate() {
            let line: String = row.iter().map(|r| r.text.as_str()).collect();
            if let Some(b) = line.find(needle) {
                return (line[..b].chars().count() as i32, y as i32);
            }
        }
        panic!("{needle:?} is not drawn:\n{}", text_of(f));
    }

    fn key(w: &Widgets, k: &str) -> msg::BrowseFrame {
        w.browse_key(CLIENT, &fs(), msg::BrowseKey { key: k.into() })
            .expect("a key")
    }

    fn text(w: &Widgets, t: &str) -> msg::BrowseFrame {
        w.browse_text(CLIENT, &fs(), msg::BrowseText { text: t.into() })
            .expect("text")
    }

    fn double_click(w: &Widgets, (x, y): (i32, i32)) -> msg::BrowseFrame {
        let press = |clicks| msg::PointerInput {
            kind: "press".into(),
            x,
            y,
            clicks,
            ..Default::default()
        };
        let release = msg::PointerInput {
            kind: "release".into(),
            x,
            y,
            ..Default::default()
        };
        for input in [press(1), release.clone(), press(2)] {
            w.browse_pointer(CLIENT, &fs(), msg::BrowsePointer { input })
                .expect("a pointer event");
        }
        w.browse_pointer(CLIENT, &fs(), msg::BrowsePointer { input: release })
            .expect("a pointer event")
    }

    /// It opens on the folder asked for, listed as the editor's browser
    /// lists it: its folders first, marked, then its files.
    #[test]
    fn it_lists_the_folder_as_the_editors_browser_does() {
        let root = project();
        let w = Widgets::default();
        let f = open(&w, root.path());
        let shown = text_of(&f);
        let (_, sub) = find(&f, "sub/");
        let (_, a) = find(&f, "a.txt");
        assert!(sub < a, "folders first:\n{shown}");
        assert!(!f.closed && f.picked.is_none());
    }

    /// A folder double-clicked is gone into; typing filters its listing
    /// and selects the first match, and Enter picks it, by its absolute
    /// path, closing the browser.
    #[test]
    fn a_file_is_picked_after_browsing_into_its_folder() {
        let root = project();
        let w = Widgets::default();
        let f = open(&w, root.path());
        let f2 = double_click(&w, find(&f, "sub/"));
        find(&f2, "inner.txt");
        assert_eq!(f2.input, "", "the prompt's text is cleared");
        text(&w, "inn");
        let picked = key(&w, "Enter");
        assert!(picked.consumed && picked.closed);
        assert_eq!(
            picked.picked.as_deref(),
            Some(root.path().join("sub/inner.txt").to_str().unwrap())
        );
        // Gone: the next step has no browser.
        assert!(w
            .browse_key(CLIENT, &fs(), msg::BrowseKey { key: "Down".into() })
            .is_err());
    }

    /// A path typed into the prompt goes to its folder, leaving its last
    /// part as the filter; Backspace with nothing typed goes back up.
    #[test]
    fn a_typed_path_goes_to_its_folder_and_backspace_goes_up() {
        let root = project();
        let w = Widgets::default();
        open(&w, root.path());
        let f = text(&w, "sub/inn");
        assert_eq!(f.input, "inn");
        find(&f, "inner.txt");
        text(&w, "");
        let up = key(&w, "Backspace");
        find(&up, "a.txt");
    }

    /// A pick has nothing to make: a name of nothing on disk is refused,
    /// the browser staying open; Escape gives it up, picking nothing.
    #[test]
    fn a_new_name_is_refused_and_escape_gives_up() {
        let root = project();
        let w = Widgets::default();
        open(&w, root.path());
        text(&w, "new.txt");
        let stays = key(&w, "Enter");
        assert!(!stays.closed && stays.picked.is_none());
        let gone = key(&w, "Esc");
        assert!(gone.closed && gone.picked.is_none());
    }
}
