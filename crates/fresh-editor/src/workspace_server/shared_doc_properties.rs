//! A file buffer is a replica of the workspace server's document of the
//! file, through the whole stack: the editor, its client, the server in
//! this process and the file on disk. Any sequence of
//! - edits in the editor and in another client of the server, at whatever
//!   version each has,
//! - changes of the file on disk: appended to (with its mtime kept, as a
//!   writer within the mtime's tick leaves it, or moved), or rewritten,
//! - looks at the file by the server or the editor, saves by the other
//!   client, and the editor's ticks in between, any number of them (so the
//!   server's events reach it one at a time or many in one tick),
//!
//! over files in several encodings and line endings, held whole or read
//! as they are viewed (a tiny large-file threshold), keeps two things:
//! - once the editor has nothing unacknowledged and holds every edit of the
//!   server's version, its buffer's text is the document's, and it is still
//!   the document's buffer, editable;
//! - after a look at the file or a save, a document with no unsaved edits
//!   holds the file as it reads now.
//!
//! A file read as it is viewed is never made shorter under it: the buffer
//! and the document read the bytes it had, wherever they are (as a huge
//! file truncated under the editor is not followed). For the same reason,
//! after a save of such a file, which writes it anew, the editor takes the
//! save in before anything reads its buffer: until it does, its pieces of
//! the file are where the file had them.

use super::editor_client::start_server;
use super::protocol::client::Client;
use super::protocol::msg;
use crate::model::event::{BufferId, EditText};
use crate::model::filesystem::Canonical;
use crate::model::ot::Prim;
use proptest::prelude::*;
use std::sync::Arc;
use std::time::{Duration, SystemTime};

/// Above this many bytes a file is read as it is viewed, in a case that
/// reads files so.
const TINY_THRESHOLD: u64 = 64;

/// How a file's text is written on disk.
#[derive(Debug, Clone, Copy)]
enum Flavor {
    Lf,
    Crlf,
    Cr,
    /// `e` written as `é` in Latin-1.
    Latin1,
}

impl Flavor {
    /// Text of ASCII lines, as the file's bytes.
    fn bytes(self, text: &str) -> Vec<u8> {
        match self {
            Flavor::Lf => text.as_bytes().to_vec(),
            Flavor::Crlf => text.replace('\n', "\r\n").into_bytes(),
            Flavor::Cr => text.replace('\n', "\r").into_bytes(),
            Flavor::Latin1 => text
                .bytes()
                .map(|b| if b == b'e' { 0xE9 } else { b })
                .collect(),
        }
    }
}

#[derive(Debug, Clone)]
enum Step {
    /// The editor inserts `text` at the fraction `at` of its buffer.
    EditorInserts {
        at: u16,
        text: String,
    },
    EditorDeletes {
        at: u16,
        len: u8,
    },
    /// The other client edits the document at the version it reads.
    OtherInserts {
        at: u16,
        text: String,
    },
    OtherDeletes {
        at: u16,
        len: u8,
    },
    /// `text` is appended to the file; its mtime kept or moved.
    Appended {
        text: String,
        same_mtime: bool,
    },
    /// The file is written anew with `text`.
    Rewritten {
        text: String,
    },
    /// The server looks at its documents' files (`disk.check`).
    ServerLooks,
    /// The editor has the server look, and applies what it finds.
    EditorLooks,
    /// The other client saves the document.
    OtherSaves,
    /// The editor runs this many ticks.
    Ticks(u8),
}

fn text() -> impl Strategy<Value = String> {
    "[a-e \n]{1,12}"
}

fn step() -> impl Strategy<Value = Step> {
    prop_oneof![
        3 => (any::<u16>(), text()).prop_map(|(at, text)| Step::EditorInserts { at, text }),
        2 => (any::<u16>(), 1..8u8).prop_map(|(at, len)| Step::EditorDeletes { at, len }),
        3 => (any::<u16>(), text()).prop_map(|(at, text)| Step::OtherInserts { at, text }),
        2 => (any::<u16>(), 1..8u8).prop_map(|(at, len)| Step::OtherDeletes { at, len }),
        2 => (text(), any::<bool>())
            .prop_map(|(text, same_mtime)| Step::Appended { text, same_mtime }),
        1 => "[a-e \n]{0,90}".prop_map(|text| Step::Rewritten { text }),
        2 => Just(Step::ServerLooks),
        1 => Just(Step::EditorLooks),
        1 => Just(Step::OtherSaves),
        3 => (0..4u8).prop_map(Step::Ticks),
    ]
}

fn flavor() -> impl Strategy<Value = Flavor> {
    prop_oneof![
        Just(Flavor::Lf),
        Just(Flavor::Crlf),
        Just(Flavor::Cr),
        Just(Flavor::Latin1),
    ]
}

/// `at` as a position in `bytes`, at the start of a character.
fn position(bytes: &[u8], at: u16) -> usize {
    let mut pos = bytes.len() * at as usize / u16::MAX as usize;
    while pos > 0 && pos < bytes.len() && bytes[pos] & 0xC0 == 0x80 {
        pos -= 1;
    }
    pos
}

/// `len` bytes on from `pos` in `bytes`, ending at the start of a
/// character (or the end).
fn deletion_end(bytes: &[u8], pos: usize, len: u8) -> usize {
    let mut end = (pos + len as usize).min(bytes.len());
    while end < bytes.len() && bytes[end] & 0xC0 == 0x80 {
        end += 1;
    }
    end
}

/// One run: a server, an editor with the file open, another client of
/// the document, and the file.
struct World {
    ed: crate::app::Editor,
    rt: tokio::runtime::Runtime,
    other: Client,
    doc: u64,
    buffer: BufferId,
    path: std::path::PathBuf,
    threshold: usize,
    flavor: Flavor,
    lazy: bool,
    /// The mtime a moved one is set to next: later than any real one.
    clock: SystemTime,
    _dirs: (tempfile::TempDir, tempfile::TempDir),
}

impl World {
    fn new(flavor: Flavor, lazy: bool, initial: &str) -> Self {
        let dir = tempfile::tempdir().unwrap();
        let root = dir.path().canonical().unwrap();
        let path = root.join("file.txt");
        std::fs::write(&path, flavor.bytes(initial)).unwrap();
        let state_dir = tempfile::tempdir().unwrap();
        let dirs = crate::config_io::DirectoryContext::for_testing(state_dir.path());
        let orch = start_server(&dirs.data_dir);
        let mut config = fresh_editor_core::config::Config::default();
        if lazy {
            config.editor.large_file_threshold_bytes = TINY_THRESHOLD;
        }
        // The server looks at the files when a step says so.
        config.editor.auto_revert_poll_interval_ms = 3_600_000;
        let threshold = config.editor.large_file_threshold_bytes as usize;
        let mut ed = crate::app::Editor::for_test(
            config,
            80,
            24,
            Some(root.clone()),
            orch.clone(),
            dirs,
            crate::view::color_support::ColorCapability::TrueColor,
            Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
            None,
            None,
            false,
            false,
            false,
        )
        .unwrap();
        let buffer = match ed.open_file(&path) {
            Ok(buffer) => buffer,
            // A large file read only whole: the user agrees.
            Err(e) if e.is::<crate::model::buffer::LargeFileEncodingConfirmation>() => {
                ed.open_file_large_encoding_confirmed(&path).unwrap()
            }
            Err(e) => panic!("the file did not open: {e:#}"),
        };
        let workspace = orch
            .list()
            .iter()
            .find(|w| w["root"] == root.to_string_lossy().as_ref())
            .and_then(|w| w["id"].as_str().map(msg::WindowId::from_string))
            .expect("the window is a workspace of the editor's server");
        let rt = tokio::runtime::Builder::new_multi_thread()
            .worker_threads(2)
            .enable_all()
            .build()
            .unwrap();
        let other = Client::attach(orch).in_workspace(workspace);
        let doc = rt
            .block_on(other.call(&msg::DocOpen {
                path: Some(path.to_string_lossy().into_owned()),
                untitled: None,
                full_load: false,
                encoding: None,
                followed: false,
            }))
            .unwrap()
            .doc;
        let mut world = World {
            ed,
            rt,
            other,
            doc,
            buffer,
            path,
            threshold,
            flavor,
            lazy,
            clock: SystemTime::now() + Duration::from_secs(1000),
            _dirs: (dir, state_dir),
        };
        // From the editor's first tick on, the server looks at the file only
        // when a step asks it to.
        world.tick();
        world
    }

    fn tick(&mut self) {
        crate::app::editor_tick(&mut self.ed, || Ok(())).unwrap();
    }

    fn editor_bytes(&mut self) -> Vec<u8> {
        let state = self.ed.active_state_mut();
        let len = state.buffer.len();
        state.buffer.get_text_range_mut(0, len).unwrap()
    }

    /// The document's text and the version it is of, read at one version.
    fn server_text(&self) -> (Vec<u8>, u64) {
        loop {
            let info = self
                .rt
                .block_on(self.other.call(&msg::DocInfoGet { doc: self.doc }))
                .unwrap();
            let text = self
                .rt
                .block_on(self.other.call(&msg::DocText {
                    doc: self.doc,
                    start: 0,
                    end: info.len,
                }))
                .unwrap();
            if text.version == info.version {
                return (text.text.into_bytes(), text.version);
            }
        }
    }

    fn other_edits(&self, op: impl FnOnce(&[u8]) -> Option<Prim>) {
        let (bytes, version) = self.server_text();
        let Some(op) = op(&bytes) else { return };
        self.rt
            .block_on(self.other.call(&msg::DocEdit {
                doc: self.doc,
                base: version,
                ops: vec![op],
            }))
            .unwrap();
    }

    fn next_mtime(&mut self) -> SystemTime {
        self.clock += Duration::from_secs(1);
        self.clock
    }

    fn run(&mut self, step: Step) -> Result<(), TestCaseError> {
        match step {
            Step::EditorInserts { at, text } => {
                let pos = position(&self.editor_bytes(), at);
                self.ed.insert_text_in_buffer(
                    self.buffer,
                    pos,
                    EditText::from_bytes(text.into_bytes()),
                    true,
                );
            }
            Step::EditorDeletes { at, len } => {
                let bytes = self.editor_bytes();
                let pos = position(&bytes, at);
                let end = deletion_end(&bytes, pos, len);
                if end > pos {
                    self.ed.delete_range_in_buffer(self.buffer, pos..end, true);
                }
            }
            Step::OtherInserts { at, text } => self.other_edits(|bytes| {
                Some(Prim::Ins {
                    pos: position(bytes, at),
                    text: text.as_str().into(),
                })
            }),
            Step::OtherDeletes { at, len } => self.other_edits(|bytes| {
                let pos = position(bytes, at);
                let end = deletion_end(bytes, pos, len);
                (end > pos).then(|| Prim::Del {
                    pos,
                    len: end - pos,
                })
            }),
            Step::Appended { text, same_mtime } => {
                let before = std::fs::metadata(&self.path).unwrap().modified().unwrap();
                let mut file = std::fs::OpenOptions::new()
                    .append(true)
                    .open(&self.path)
                    .unwrap();
                std::io::Write::write_all(&mut file, &self.flavor.bytes(&text)).unwrap();
                let mtime = if same_mtime {
                    before
                } else {
                    self.next_mtime()
                };
                file.set_modified(mtime).unwrap();
            }
            Step::Rewritten { text } => {
                let mut bytes = self.flavor.bytes(&text);
                if self.lazy {
                    let len = std::fs::metadata(&self.path).unwrap().len() as usize;
                    if bytes.len() < len {
                        bytes.resize(len, b'z');
                    }
                }
                std::fs::write(&self.path, &bytes).unwrap();
                let mtime = self.next_mtime();
                std::fs::File::options()
                    .write(true)
                    .open(&self.path)
                    .unwrap()
                    .set_modified(mtime)
                    .unwrap();
            }
            Step::ServerLooks => {
                self.rt
                    .block_on(self.other.call(&msg::DiskCheck {}))
                    .unwrap();
                self.document_follows_file()?;
            }
            Step::EditorLooks => {
                self.ed.check_disk_now();
                self.document_follows_file()?;
            }
            Step::OtherSaves => {
                self.rt
                    .block_on(self.other.call(&msg::DocSave {
                        doc: self.doc,
                        force: true,
                        sudo: false,
                    }))
                    .unwrap();
                self.document_follows_file()?;
                if self.lazy {
                    self.caught_up();
                }
            }
            Step::Ticks(n) => {
                for _ in 0..n {
                    self.tick();
                }
            }
        }
        Ok(())
    }

    /// A document with no unsaved edits holds its file as it reads now
    /// (when the server can read it so: a large file read only whole is
    /// not read again without the user).
    fn document_follows_file(&self) -> Result<(), TestCaseError> {
        let info = self
            .rt
            .block_on(self.other.call(&msg::DocInfoGet { doc: self.doc }))
            .unwrap();
        if info.modified {
            return Ok(());
        }
        let (text, version) = self.server_text();
        if version != info.version {
            // Edited meanwhile (the editor's edits arrive on their own).
            return Ok(());
        }
        let fs: Arc<dyn crate::model::filesystem::FileSystem + Send + Sync> =
            Arc::new(fresh_editor_core::model::filesystem::StdFileSystem);
        let Ok(mut file) = crate::model::buffer::Buffer::load_from_file_for_editing(
            &self.path,
            self.threshold,
            fs,
        ) else {
            return Ok(());
        };
        let len = file.len();
        let file = file.get_text_range_mut(0, len).unwrap();
        // A file is read with the line breaks most of it has: whole, they
        // are held as `\n`; viewed lazily, as they are. Deletes that split
        // `\r\n` pairs can change which kind is most, so the document and
        // a fresh read of the same bytes may differ only in how a break is
        // held.
        let breaks = |t: &[u8]| {
            String::from_utf8_lossy(t)
                .replace("\r\n", "\n")
                .replace('\r', "\n")
        };
        prop_assert_eq!(
            breaks(&text),
            breaks(&file),
            "the document with no unsaved edits holds its file"
        );
        Ok(())
    }

    /// Ticks the editor until it holds every edit of the server's version
    /// and has none of its own unacknowledged: the document's text there.
    fn caught_up(&mut self) -> u64 {
        loop {
            self.tick();
            let at = self
                .ed
                .active_window()
                .buffers
                .docs()
                .get(&self.buffer)
                .and_then(|s| s.settled_at());
            let (_, version) = self.server_text();
            if at == Some(version) {
                return version;
            }
            std::thread::sleep(Duration::from_millis(5));
        }
    }

    /// Once the editor holds every edit of the server's version and has
    /// none of its own unacknowledged, its text is the document's.
    fn settled(&mut self) -> Result<(), TestCaseError> {
        // A file read as it is viewed may have changed under both: the
        // server reads it again first.
        self.rt
            .block_on(self.other.call(&msg::DiskCheck {}))
            .unwrap();
        prop_assert!(
            self.ed
                .active_window()
                .buffers
                .docs()
                .contains_key(&self.buffer),
            "the buffer is the server's document"
        );
        let version = self.caught_up();
        let (text, now) = self.server_text();
        prop_assert_eq!(now, version, "nothing edits the document now");
        let buffer = self.editor_bytes();
        prop_assert_eq!(
            String::from_utf8_lossy(&buffer),
            String::from_utf8_lossy(&text),
            "the buffer holds the document's text at version {}",
            version
        );
        prop_assert!(
            !self.ed.active_state().editing_disabled,
            "the buffer is editable"
        );
        Ok(())
    }
}

proptest! {
    #![proptest_config(ProptestConfig {
        // `PROPTEST_CASES` for a longer run.
        cases: std::env::var("PROPTEST_CASES")
            .ok()
            .and_then(|n| n.parse().ok())
            .unwrap_or(32),
        max_shrink_iters: 256,
        failure_persistence: None,
        ..ProptestConfig::default()
    })]

    #[test]
    fn a_buffer_is_its_documents_replica(
        flavor in flavor(),
        lazy in any::<bool>(),
        initial in "[a-e \n]{0,90}",
        steps in prop::collection::vec(step(), 1..24),
    ) {
        let mut world = World::new(flavor, lazy, &initial);
        for step in steps {
            world.run(step)?;
        }
        world.settled()?;
    }
}
