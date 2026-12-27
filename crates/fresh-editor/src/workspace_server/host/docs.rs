//! Open documents: the core's lazy piece-tree buffer behind a windowed API.
//!
//! A client never receives a whole file. It asks for runs of lines starting
//! at a byte offset (forward or backward), so a 10 GB file costs what the
//! window costs. Line numbers come back when the buffer has a line index (an
//! ordinary file) and are absent for a huge one, exactly as in the editor.
//!
//! Edits arrive as operations against a stated log version. They are
//! transformed past whatever was sequenced since ([`crate::model::ot`]), applied to
//! the buffer, appended to the log and broadcast — each primitive carrying the
//! newline count it removed, so a client can move line numbers past an edit
//! in text it never fetched.

use crate::model::ot::{self, transform_seqs, Prim};
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::host::languages::{self, Language};
use crate::workspace_server::host::root::{host, mtime, mtime_and_len, Fs};
use anyhow::Result;
use fresh_core::file_uri::{file_uri_to_path, path_to_file_uri};
use fresh_editor_core::config::LARGE_FILE_THRESHOLD_BYTES;
pub use fresh_editor_core::model::buffer::Buffer;
use fresh_editor_core::model::buffer::LargeFileEncodingConfirmation;
pub use fresh_editor_core::model::buffer::{BufferConfig, Encoding, LineEnding};
use std::collections::{HashMap, HashSet, VecDeque};
use std::path::{Path, PathBuf};

/// Files at or above this size load lazily, with no line index: the
/// editor's own default.
pub const LARGE_FILE_THRESHOLD: usize = LARGE_FILE_THRESHOLD_BYTES as usize;

/// The line endings a document can have, in the order offered.
pub const LINE_ENDINGS: [LineEnding; 3] = [LineEnding::LF, LineEnding::CRLF, LineEnding::CR];

/// How much of the log is kept for transforming late edits. A client based
/// further back than this must reload the document.
const LOG_KEEP: usize = 10_000;

/// The most one read returns, whatever line count was asked for: a file that
/// is one enormous line must not turn a window into the file.
pub const READ_CAP: usize = 4 * 1024 * 1024;

const CHUNK: usize = 64 * 1024;

pub struct LogEntry {
    pub version: u64,
    pub prims: Vec<Prim>,
}

/// What a document is of: a file (its path), or an untitled document (its
/// number, `Untitled-N`, made by `doc.new`) until it is saved as a file
/// (`doc.save_as`).
#[derive(Clone, Debug, PartialEq, Eq)]
pub enum Origin {
    File(PathBuf),
    Untitled(u64),
}

impl Origin {
    /// Its file's path; none while untitled.
    pub fn path(&self) -> Option<&Path> {
        match self {
            Origin::File(p) => Some(p),
            Origin::Untitled(_) => None,
        }
    }

    /// Its number while untitled.
    pub fn untitled(&self) -> Option<u64> {
        match self {
            Origin::File(_) => None,
            Origin::Untitled(n) => Some(*n),
        }
    }
}

pub struct Doc {
    pub id: u64,
    pub origin: Origin,
    pub buffer: Buffer,
    /// Log version: the number of edit batches sequenced so far.
    pub version: u64,
    pub log: VecDeque<LogEntry>,
    pub language: Option<Language>,
    pub clients: HashSet<u64>,
    pub readonly: bool,
    /// The file's mtime when it was loaded or last saved; `None` while it
    /// does not exist. A save finding the file changed since
    /// ([`Self::disk_now`]) refuses unless forced, so another writer's change
    /// is never overwritten unseen.
    pub disk: Option<std::time::SystemTime>,
    /// The file's length as of `disk`, from the same look. A file written
    /// again within its mtime's tick keeps the mtime: its length still
    /// tells a growing one (a diff that `git show` is still writing) has
    /// changed.
    pub disk_len: Option<u64>,
    /// The file's mtime at an external change already reported to the
    /// document's clients as conflicting with its unsaved edits, so it is
    /// reported once.
    pub reported: Option<Option<std::time::SystemTime>>,
    /// Whether a change on disk replaces its text while it has no unsaved
    /// edits (the editor's per-buffer auto-revert); off, the change is
    /// reported instead.
    pub auto_revert: bool,
    /// Above this many bytes its file is read as it is viewed, not held
    /// whole (the editor's `large_file_threshold_bytes`).
    pub large_file_threshold: usize,
    /// Its lines are being counted, or were (a huge file's, for a client
    /// viewing it a window at a time).
    pub indexing: bool,
    /// The recovery entry its unsaved text is kept in (see
    /// [`crate::workspace_server::host::recovery`]).
    pub recovery: Option<String>,
    /// It holds unsaved text no client shows: restored from recovery, or
    /// left by the last client to let it go. Until a client opens it.
    pub unshown: bool,
    /// The file whose unsaved version this untitled document is: restored
    /// beside it, as the file changed on disk since.
    pub copy_of: Option<PathBuf>,
    /// Its view state while untitled (a file's is kept per file): what a
    /// client last showed of it, kept with its recovery entry
    /// ([`crate::workspace_server::host::view_state`]).
    pub view: Option<crate::workspace::SerializedFileState>,
}

/// A file's document on its way from one workspace to another
/// ([`Docs::hand_over`], [`Docs::take_up`]): the document itself, so nothing
/// it knows is lost or read again — its text and version, its format, and
/// the file as it last saw it, which is what a change on disk is told by.
pub struct HandedDoc {
    pub(super) doc: Doc,
    /// The machine its file is on ([`machine_of`]).
    machine: Option<String>,
}

/// The machine `fs` has its files on: none for this one. The same path on
/// two machines names two files.
pub fn machine_of(fs: &Fs) -> Option<String> {
    fs.remote_connection_info().map(str::to_owned)
}

/// A document that followed a rename, with where it was.
pub struct Moved {
    pub id: u64,
    pub path: PathBuf,
    pub language: Option<String>,
}

/// A change as `didChange` states it: start and end (line, UTF-16 column),
/// and the new text.
pub type LspChange = ((usize, usize), (usize, usize), String);

/// One primitive as applied, for the broadcast and for the language server.
pub struct Applied {
    pub prim: Prim,
    /// Newlines the primitive removed (a delete) or added (an insert).
    pub newlines: usize,
    /// The primitive's range in LSP coordinates in the document *before* it,
    /// and the inserted text: what `didChange` sends.
    pub lsp: Option<LspChange>,
}

#[derive(Default)]
pub struct Docs {
    pub docs: HashMap<u64, Doc>,
    by_path: HashMap<PathBuf, u64>,
    next_id: u64,
    /// The workspace's large-file threshold (default:
    /// [`LARGE_FILE_THRESHOLD`]).
    large_file_threshold: Option<usize>,
}

/// A line ending by the name `doc.info` gives it.
pub fn line_ending_named(name: &str) -> Option<LineEnding> {
    LINE_ENDINGS.into_iter().find(|l| l.display_name() == name)
}

/// An encoding by the name `doc.info` gives it.
pub fn encoding_named(name: &str) -> Option<Encoding> {
    Encoding::all()
        .iter()
        .copied()
        .find(|e| e.display_name() == name)
}

pub use crate::workspace_server::protocol::msg::{DocInfo, TextWindow};
/// Primitives that turn `old` into `new`, for following a change made on
/// disk through the edit log: the editor's own (a journaling buffer records
/// a restored snapshot the same way).
pub use fresh_editor_core::model::journal::{diff_bytes, diff_prims};

fn count_newlines(b: &[u8]) -> usize {
    b.iter().filter(|&&c| c == b'\n').count()
}

/// Whether `b` continues a UTF-8 character rather than starting one.
fn is_utf8_continuation(b: u8) -> bool {
    b & 0xC0 == 0x80
}

impl Doc {
    pub fn is_empty(&self) -> bool {
        self.len() == 0
    }

    /// Its file's mtime as the document sees it now: the one recorded
    /// ([`Self::disk`]) while the file has not changed since it was loaded
    /// or last saved, by the editor's rule
    /// ([`crate::services::disk_change::changed_since`]: a moved timestamp
    /// on the bytes it saved, or the one its own torn save left, is no
    /// change); else the file's own (none: gone).
    pub fn disk_now(&mut self, fs: &Fs) -> Option<std::time::SystemTime> {
        let path = self.origin.path()?.to_path_buf();
        let now = mtime(fs, &path)?;
        match self.disk {
            Some(recorded)
                if crate::services::disk_change::changed_since(
                    &**fs,
                    &path,
                    recorded,
                    &[&self.buffer],
                    self.large_file_threshold as u64,
                )
                .is_none() =>
            {
                Some(recorded)
            }
            Some(recorded) if recorded != now => {
                // The file holds something else than what was saved: it is
                // not compared (hashed) again, as the editor forgets it.
                self.buffer.forget_saved_content();
                Some(now)
            }
            _ => Some(now),
        }
    }

    pub fn len(&self) -> usize {
        self.buffer.len()
    }

    pub fn indexed(&self) -> bool {
        self.buffer.line_count().is_some()
    }

    /// How messages name it: its path, or `Untitled-N`.
    pub fn display(&self) -> String {
        match &self.origin {
            Origin::File(p) => p.display().to_string(),
            Origin::Untitled(n) => format!("Untitled-{n}"),
        }
    }

    /// The document's URI for a language server: its file's, or an
    /// `untitled:` one. None for a file whose path cannot be a `file://`
    /// URI (a relative one).
    pub fn uri(&self) -> Option<String> {
        match &self.origin {
            Origin::File(p) => path_to_file_uri(p),
            Origin::Untitled(n) => Some(format!("untitled:Untitled-{n}")),
        }
    }

    /// Its language's id: the key its language server is configured by.
    pub fn language_id(&self) -> Option<&str> {
        self.language.as_ref().map(|l| l.id.as_str())
    }

    /// The language of its file as named now (by name, else by its first
    /// line); none while untitled.
    fn detect_language(&self) -> Option<Language> {
        let path = self.origin.path()?;
        languages::of_file(
            path,
            self.buffer.first_line_lossy().as_deref(),
            self.buffer.filesystem().as_ref(),
        )
    }

    pub fn info(&self) -> DocInfo {
        DocInfo {
            doc: self.id,
            path: self.origin.path().map(|p| p.to_string_lossy().into_owned()),
            untitled: self.origin.untitled(),
            len: self.len(),
            version: self.version,
            lines: self.buffer.line_count(),
            large: self.buffer.is_large_file(),
            modified: self.buffer.is_modified(),
            language: self.language_id().map(str::to_string),
            syntax: self.language.as_ref().and_then(|l| l.syntax.clone()),
            comment: self.language.as_ref().and_then(|l| l.comment.clone()),
            encoding: self.buffer.encoding().display_name().to_string(),
            line_ending: self.buffer.line_ending().display_name().to_string(),
            line_endings_normalized: self.buffer.line_endings_normalized(),
            readonly: self.readonly,
            binary: self.buffer.is_binary(),
            copy_of: self
                .copy_of
                .as_ref()
                .map(|p| p.to_string_lossy().into_owned()),
        }
    }

    fn read(&mut self, start: usize, len: usize) -> Result<Vec<u8>> {
        let start = start.min(self.len());
        let len = len.min(self.len() - start);
        self.buffer.get_text_range_mut(start, len)
    }

    fn first_line(&self, start: usize) -> Option<usize> {
        self.indexed().then(|| self.buffer.get_line_number(start))
    }

    /// A window around `around`: `before` lines before the line holding it
    /// and `after` lines from that line on, read at once (one version), but
    /// at most `cap` bytes (and [`READ_CAP`]) on either side of `around`. A
    /// side that reaches its cap first ends inside a line, on a character
    /// boundary: `head_cut` when the window's first line starts before the
    /// window, `tail_cut` when its last line goes on past it.
    ///
    /// Its text is its bytes exactly (`ot::parts`, over the window alone):
    /// a byte that is part of no character travels as itself, as the
    /// editor draws it (`<XX>`, one byte), and a binary file's travel a
    /// byte at a time past ASCII, as the editor shows them.
    pub fn window(
        &mut self,
        around: usize,
        before: usize,
        after: usize,
        cap: usize,
    ) -> Result<TextWindow> {
        let len = self.len();
        let around = around.min(len);
        let cap = cap.clamp(1, READ_CAP);
        let start = self.lines_back_from(around, before, cap)?;
        let end = self.lines_on_from(around, after, cap)?;
        let bytes = self.read(start, end - start)?;
        let head_cut = start > 0 && self.read(start - 1, 1)? != b"\n";
        let tail_cut = end < len && bytes.last() != Some(&b'\n');
        Ok(TextWindow {
            start,
            end,
            text: ot::parts(&bytes, self.buffer.is_binary())
                .into_iter()
                .map(ot::Part::into_owned)
                .collect(),
            first_line: self.first_line(start),
            bof: start == 0,
            eof: end >= len,
            head_cut,
            tail_cut,
            len,
            version: self.version,
        })
    }

    /// The start of the line `count` lines before the one holding `pos`,
    /// looking back at most `cap` bytes: the earliest line start found in
    /// that much, or, when the line holding `pos` starts further back, a
    /// character boundary in it, on a 4 KB grid so that windows read near
    /// one another start alike.
    fn lines_back_from(&mut self, pos: usize, count: usize, cap: usize) -> Result<usize> {
        let floor = pos.saturating_sub(cap);
        let mut earliest = None;
        let mut found = 0;
        let mut end = pos;
        while end > floor {
            let s = end.saturating_sub(CHUNK).max(floor);
            let bytes = self.read(s, end - s)?;
            for i in (0..bytes.len()).rev() {
                if bytes[i] == b'\n' {
                    // The first newline ends the line before the one holding
                    // `pos`; each one after it, one more line back.
                    earliest = Some(s + i + 1);
                    if found == count {
                        return Ok(s + i + 1);
                    }
                    found += 1;
                }
            }
            end = s;
        }
        if end == 0 {
            return Ok(0);
        }
        if let Some(start) = earliest {
            return Ok(start);
        }
        let mut cut = floor.next_multiple_of(4096).min(pos);
        while cut < pos && is_utf8_continuation(self.read(cut, 1)?[0]) {
            cut += 1;
        }
        Ok(cut)
    }

    /// The end (past its newline) of the line `count` lines on from the one
    /// holding `pos` (that one counted), looking at most `cap` bytes on: the
    /// last line end found in that much, or, when the line holding `pos`
    /// ends further on, a character boundary in it, on a 4 KB grid.
    fn lines_on_from(&mut self, pos: usize, count: usize, cap: usize) -> Result<usize> {
        let len = self.len();
        let limit = pos.saturating_add(cap).min(len);
        let mut last = None;
        let mut found = 0;
        let mut at = pos;
        while at < limit {
            let chunk = self.read(at, CHUNK.min(limit - at))?;
            if chunk.is_empty() {
                break;
            }
            for (i, &c) in chunk.iter().enumerate() {
                if c == b'\n' {
                    last = Some(at + i + 1);
                    found += 1;
                    if found >= count {
                        return Ok(at + i + 1);
                    }
                }
            }
            at += chunk.len();
        }
        if limit >= len {
            return Ok(len);
        }
        if let Some(end) = last {
            return Ok(end);
        }
        let grid = limit - limit % 4096;
        let mut cut = if grid > pos { grid } else { limit };
        while cut > pos && is_utf8_continuation(self.read(cut, 1)?[0]) {
            cut -= 1;
        }
        Ok(cut)
    }

    /// The exact bytes from `start` to `end`.
    pub fn bytes(&mut self, start: usize, end: usize) -> Result<Vec<u8>> {
        let end = end.min(self.len());
        let start = start.min(end);
        if end - start > READ_CAP {
            fail!(TooLarge, "range too large");
        }
        self.read(start, end - start)
    }

    /// Sequence an edit made by `client` against log version `base`.
    /// Returns what was applied, at the version it produced.
    pub fn edit(
        &mut self,
        base: u64,
        prims: Vec<Prim>,
        lsp_positions: bool,
    ) -> Result<Vec<Applied>> {
        if self.buffer.is_binary() {
            fail!(
                Binary,
                "{} is a binary file: it is not edited",
                self.display()
            );
        }
        if base > self.version {
            fail!(
                BadRequest,
                "base version {base} is ahead of the document ({})",
                self.version
            );
        }
        let oldest = self
            .log
            .front()
            .map(|e| e.version - 1)
            .unwrap_or(self.version);
        if base < oldest {
            fail!(
                Resync,
                "resync: base version {base} is older than the kept log"
            );
        }
        // Everything sequenced after `base` was sequenced before this edit,
        // so it goes first at a tie.
        let mut prims = prims;
        for e in self.log.iter().filter(|e| e.version > base) {
            prims = transform_seqs(&prims, &e.prims, false).0;
        }
        let applied = match bulk_groups(&prims, self.len()) {
            Some(groups) => self.apply_bulk(&groups, lsp_positions)?,
            None => self.apply_each(&prims, lsp_positions)?,
        };
        self.version += 1;
        self.log.push_back(LogEntry {
            version: self.version,
            prims,
        });
        while self.log.len() > LOG_KEEP {
            self.log.pop_front();
        }
        Ok(applied)
    }

    /// Apply a long run of edits that do not overlap, last first (as a
    /// project replace or a replace-all makes them), in one pass over the
    /// text, as the editor applies them to its own buffer. Each one's
    /// position holds in the text before any of them, so what a language
    /// server is told is read before the pass.
    fn apply_bulk(
        &mut self,
        groups: &[(usize, usize, &str)],
        lsp_positions: bool,
    ) -> Result<Vec<Applied>> {
        let mut applied = Vec::new();
        for &(pos, del, text) in groups {
            if del > 0 {
                let gone = self.read(pos, del)?;
                let lsp = lsp_positions.then(|| {
                    (
                        self.buffer.position_to_lsp_position(pos),
                        self.buffer.position_to_lsp_position(pos + del),
                        String::new(),
                    )
                });
                applied.push(Applied {
                    prim: Prim::Del { pos, len: del },
                    newlines: count_newlines(&gone),
                    lsp,
                });
            }
            if !text.is_empty() {
                let lsp = lsp_positions.then(|| {
                    let at = self.buffer.position_to_lsp_position(pos);
                    (at, at, text.to_string())
                });
                applied.push(Applied {
                    prim: Prim::Ins {
                        pos,
                        text: text.into(),
                    },
                    newlines: count_newlines(text.as_bytes()),
                    lsp,
                });
            }
        }
        self.buffer.apply_bulk_edits(groups);
        Ok(applied)
    }

    /// Apply `prims` in order, all or none: every one is checked against
    /// the length the ones before it leave before any is applied, and a
    /// read that fails part way (a large file's text not yet loaded) undoes
    /// those already applied, so the text, the version and the log stay one.
    fn apply_each(&mut self, prims: &[Prim], lsp_positions: bool) -> Result<Vec<Applied>> {
        let mut len = self.len();
        for p in prims {
            match p {
                Prim::Ins { pos, text } => {
                    if *pos > len {
                        fail!(BadRequest, "insert at {pos} past the end ({len})");
                    }
                    len += text.len();
                }
                Prim::Del { pos, len: n } => {
                    if pos + n > len {
                        fail!(BadRequest, "delete {pos}+{n} past the end ({len})");
                    }
                    len -= n;
                }
            }
        }
        let mut applied = Vec::new();
        // What undoes each applied primitive, latest last.
        let mut undo: Vec<Prim> = Vec::new();
        for p in prims {
            match p {
                Prim::Ins { pos, text } => {
                    let lsp = lsp_positions.then(|| {
                        let at = self.buffer.position_to_lsp_position(*pos);
                        (at, at, text.to_str_lossy().into_owned())
                    });
                    self.buffer.insert_bytes(*pos, text.to_vec());
                    undo.push(Prim::Del {
                        pos: *pos,
                        len: text.len(),
                    });
                    applied.push(Applied {
                        prim: p.clone(),
                        newlines: count_newlines(text.as_bytes()),
                        lsp,
                    });
                }
                Prim::Del { pos, len: n } => {
                    let gone = match self.read(*pos, *n) {
                        Ok(gone) => gone,
                        Err(e) => {
                            for u in undo.iter().rev() {
                                match u {
                                    Prim::Ins { pos, text } => {
                                        self.buffer.insert_bytes(*pos, text.to_vec());
                                    }
                                    Prim::Del { pos, len } => {
                                        self.buffer.delete_bytes(*pos, *len);
                                    }
                                }
                            }
                            return Err(e);
                        }
                    };
                    let lsp = lsp_positions.then(|| {
                        (
                            self.buffer.position_to_lsp_position(*pos),
                            self.buffer.position_to_lsp_position(pos + n),
                            String::new(),
                        )
                    });
                    self.buffer.delete_bytes(*pos, *n);
                    undo.push(Prim::Ins {
                        pos: *pos,
                        text: gone.clone().into(),
                    });
                    applied.push(Applied {
                        prim: p.clone(),
                        newlines: count_newlines(&gone),
                        lsp,
                    });
                }
            }
        }
        Ok(applied)
    }

    /// Save through the document's filesystem; `recovery` is the host's
    /// recovery folder. Refused when the file changed on disk since it was
    /// loaded or last saved, unless `force`.
    pub fn save(&mut self, recovery: &Path, force: bool) -> Result<()> {
        let Some(path) = self.origin.path().map(Path::to_path_buf) else {
            fail!(
                BadRequest,
                "{} has no file: save it as one (doc.save_as)",
                self.display()
            );
        };
        let fs = self.buffer.filesystem().clone();
        if !force && self.disk_now(&fs) != self.disk {
            fail!(
                ChangedOnDisk,
                "{} changed on disk since it was opened; save with force to overwrite it",
                path.display()
            );
        }
        if self.disk.is_none() {
            // A new file, or one deleted while open: its folder may be gone.
            if let Some(parent) = path.parent() {
                fs.create_dir_all(host(parent).as_host_path())?;
            }
        }
        self.buffer.save(recovery)?;
        (self.disk, self.disk_len) = mtime_and_len(&fs, &path);
        self.reported = None;
        Ok(())
    }

    /// The whole text, for a language server's `didOpen`. Only for an
    /// indexed (ordinary-sized) file.
    pub fn full_text(&mut self) -> Result<String> {
        Ok(String::from_utf8_lossy(&self.full_bytes()?).into_owned())
    }

    /// The whole text's exact bytes. Only for an indexed (ordinary-sized)
    /// file.
    pub fn full_bytes(&mut self) -> Result<Vec<u8>> {
        let n = self.len();
        self.read(0, n)
    }
}

impl Docs {
    /// No documents yet; a file above `large_file_threshold` bytes is read
    /// as it is viewed (the editor's threshold, so its buffer and the
    /// document read the file alike).
    pub fn with_threshold(large_file_threshold: usize) -> Self {
        Self {
            large_file_threshold: Some(large_file_threshold),
            ..Self::default()
        }
    }

    /// Above this many bytes a file is read as it is viewed.
    pub fn threshold(&self) -> usize {
        self.large_file_threshold.unwrap_or(LARGE_FILE_THRESHOLD)
    }

    /// Open `path` for `client`, or join the document already open for it.
    /// Returns the id and whether it was newly opened.
    pub fn open(&mut self, client: u64, path: &Path, fs: Fs) -> Result<(u64, bool)> {
        let (id, new) = self.load(path, fs)?;
        let d = self.get(id)?;
        d.clients.insert(client);
        d.unshown = false;
        Ok((id, new))
    }

    /// The document of `path`: the one open, or the file loaded now, held
    /// by no client (the server edits it for a language server; it stays
    /// while it has unsaved changes, see [`Self::release`]). Returns the id
    /// and whether it was newly loaded.
    pub fn load(&mut self, path: &Path, fs: Fs) -> Result<(u64, bool)> {
        self.load_with(path, fs, false)
    }

    /// [`Self::load`], reading a large file whole even in an encoding that
    /// cannot be read a piece at a time when `full_load` (the user agreed);
    /// without it such a file is refused as `needs_full_load`.
    pub fn load_with(&mut self, path: &Path, fs: Fs, full_load: bool) -> Result<(u64, bool)> {
        let path = fs
            .canonicalize(host(path).as_host_path())
            .map(PathBuf::from)
            .unwrap_or_else(|_| path.to_path_buf());
        if let Some(&id) = self.by_path.get(&path) {
            if self.docs.contains_key(&id) {
                return Ok((id, false));
            }
        }
        // No such file yet: a new one, written on save. Any other failure
        // to look (permissions, a dropped connection) is an error, never
        // taken for a new, empty file.
        let meta = match fs.metadata(host(&path).as_host_path()) {
            Ok(m) => Some(m),
            Err(e) if e.kind() == std::io::ErrorKind::NotFound => None,
            Err(e) => return Err(anyhow::anyhow!("{}: {e}", path.display())),
        };
        let readonly = meta.as_ref().is_some_and(|m| m.is_readonly);
        // Looked at before it is read: a change while it is read is a
        // change since.
        let disk = meta.as_ref().and_then(|m| m.modified);
        let disk_len = meta.as_ref().map(|m| m.size);
        let buffer = if meta.is_some() {
            match Buffer::load_from_file_for_editing(&path, self.threshold(), fs.clone()) {
                Ok(buffer) => buffer,
                Err(e) if full_load && e.is::<LargeFileEncodingConfirmation>() => {
                    Buffer::load_large_file_confirmed(&path, self.threshold(), fs)?
                }
                Err(e) => return Err(super::error::needs_full_load(e)),
            }
        } else {
            let mut b = Buffer::empty(fs);
            b.set_file_path(path.clone());
            b
        };
        self.next_id += 1;
        let id = self.next_id;
        let language = languages::of_file(
            &path,
            buffer.first_line_lossy().as_deref(),
            buffer.filesystem().as_ref(),
        );
        self.docs.insert(
            id,
            Doc {
                id,
                language,
                origin: Origin::File(path.clone()),
                buffer,
                version: 0,
                log: VecDeque::new(),
                clients: HashSet::new(),
                readonly,
                disk,
                disk_len,
                reported: None,
                auto_revert: true,
                large_file_threshold: self.threshold(),
                indexing: false,
                recovery: None,
                unshown: false,
                copy_of: None,
                view: None,
            },
        );
        self.by_path.insert(path, id);
        Ok((id, true))
    }

    /// A new untitled document for `client`: empty, bound to no file,
    /// numbered with the smallest number no open untitled document has.
    pub fn create(&mut self, client: u64, fs: Fs) -> u64 {
        let id = self.create_untitled(None, fs);
        if let Some(d) = self.docs.get_mut(&id) {
            d.clients.insert(client);
        }
        id
    }

    /// A new untitled document held by no client: empty, bound to no file,
    /// numbered `n` when no open untitled document has that number, else
    /// with the smallest number none has.
    pub fn create_untitled(&mut self, n: Option<u64>, fs: Fs) -> u64 {
        let taken: HashSet<u64> = self
            .docs
            .values()
            .filter_map(|d| d.origin.untitled())
            .collect();
        let n = n
            .filter(|n| !taken.contains(n))
            .or_else(|| (1..).find(|n| !taken.contains(n)))
            .unwrap_or(1);
        self.next_id += 1;
        let id = self.next_id;
        self.docs.insert(
            id,
            Doc {
                id,
                language: None,
                origin: Origin::Untitled(n),
                buffer: Buffer::empty(fs),
                version: 0,
                log: VecDeque::new(),
                clients: HashSet::new(),
                readonly: false,
                disk: None,
                disk_len: None,
                reported: None,
                auto_revert: true,
                large_file_threshold: self.threshold(),
                indexing: false,
                recovery: None,
                unshown: false,
                copy_of: None,
                view: None,
            },
        );
        id
    }

    /// `client` joins untitled document `n` (one kept for its unsaved text
    /// after its last client went: a page reloaded).
    pub fn join_untitled(&mut self, client: u64, n: u64) -> Result<u64> {
        let Some(d) = self
            .docs
            .values_mut()
            .find(|d| d.origin == Origin::Untitled(n))
        else {
            fail!(NotFound, "no document Untitled-{n}");
        };
        d.clients.insert(client);
        d.unshown = false;
        Ok(d.id)
    }

    /// Save document `id` as the file `path` and bind it there: the text is
    /// written through the document's filesystem (unloaded parts of a huge
    /// file copied from its old file), and the document's path, language
    /// (detected from the new name, else kept) and disk mtime follow.
    /// Refused when another document is open on `path`, or when a file is
    /// there and `overwrite` is not given. Returns the path it had.
    pub fn save_as(
        &mut self,
        id: u64,
        path: &Path,
        recovery: &Path,
        overwrite: bool,
    ) -> Result<Option<PathBuf>> {
        if self.by_path.get(path).is_some_and(|&other| other != id) {
            fail!(Exists, "{} is open as another document", path.display());
        }
        let d = self.get(id)?;
        let fs = d.buffer.filesystem().clone();
        if d.origin.path() != Some(path) && mtime(&fs, path).is_some() && !overwrite {
            fail!(Exists, "{} exists", path.display());
        }
        if let Some(parent) = path.parent() {
            fs.create_dir_all(host(parent).as_host_path())?;
        }
        d.buffer.save_to_file(path, recovery)?;
        let path = fs
            .canonicalize(host(path).as_host_path())
            .map(PathBuf::from)
            .unwrap_or_else(|_| path.to_path_buf());
        (d.disk, d.disk_len) = mtime_and_len(&fs, &path);
        d.reported = None;
        let old = std::mem::replace(&mut d.origin, Origin::File(path.clone()))
            .path()
            .map(Path::to_path_buf);
        d.language = d.detect_language().or(d.language.take());
        if let Some(o) = &old {
            self.by_path.remove(o);
        }
        self.by_path.insert(path, id);
        Ok(old)
    }

    pub fn get(&mut self, id: u64) -> Result<&mut Doc> {
        self.docs
            .get_mut(&id)
            .ok_or_else(|| err(Code::NotFound, format!("no document {id}")))
    }

    /// `client` closes `id`. The document goes when no client has it open
    /// and it has nothing unsaved, or nothing unsaved worth keeping:
    /// `discard` gives up its unsaved changes, so the next to open the file
    /// reads it from disk. While other clients hold the document its
    /// changes are theirs too and stay. Returns the document when it went.
    pub fn close(&mut self, client: u64, id: u64, discard: bool) -> Option<Doc> {
        self.docs.get_mut(&id)?.clients.remove(&client);
        self.drop_unheld(id, discard)
    }

    /// `client`, which has document `id` as of `version`, takes it to
    /// another workspace ([`Self::take_up`]): it is open here no more. None
    /// when it is not a file's, another client holds it too, or it has edits
    /// this one does not have yet.
    pub fn hand_over(&mut self, client: u64, id: u64, version: u64) -> Option<HandedDoc> {
        let d = self.docs.get(&id)?;
        let path = d.origin.path()?.to_path_buf();
        if d.version != version || d.clients.len() != 1 || !d.clients.contains(&client) {
            return None;
        }
        self.by_path.remove(&path);
        let doc = self.docs.remove(&id)?;
        let machine = machine_of(doc.buffer.filesystem());
        Some(HandedDoc { doc, machine })
    }

    /// `client` takes up the document it was `handed`, whose file is reached
    /// through `fs` here. Returns its id. Refused when that file is open here
    /// already, or is another machine's: a document is saved to its path,
    /// which names another file here.
    pub fn take_up(&mut self, client: u64, handed: HandedDoc, fs: Fs) -> Result<u64> {
        let HandedDoc { mut doc, machine } = handed;
        let Some(path) = doc.origin.path().map(Path::to_path_buf) else {
            fail!(BadRequest, "{} has no file", doc.display());
        };
        if machine != machine_of(&fs) {
            fail!(BadRequest, "{} is on another machine", path.display());
        }
        if self.by_path(&path).is_some() {
            fail!(Exists, "{} is open there already", path.display());
        }
        self.next_id += 1;
        let id = self.next_id;
        doc.id = id;
        doc.clients = HashSet::from([client]);
        doc.buffer.set_filesystem(fs);
        self.by_path.insert(path, id);
        self.docs.insert(id, doc);
        Ok(id)
    }

    /// Drop `id` when no client holds it and it has nothing unsaved: a
    /// document loaded for an edit that was not made. Returns it when it
    /// went.
    pub fn release(&mut self, id: u64) -> Option<Doc> {
        self.drop_unheld(id, false)
    }

    fn drop_unheld(&mut self, id: u64, discard: bool) -> Option<Doc> {
        let d = self.docs.get_mut(&id)?;
        if !d.clients.is_empty() {
            return None;
        }
        if d.buffer.is_modified() && !discard {
            // Its unsaved text stays, for the next client to show
            d.unshown = true;
            return None;
        }
        let d = self.docs.remove(&id)?;
        if let Some(p) = d.origin.path() {
            self.by_path.remove(p);
        }
        Some(d)
    }

    /// The documents of `path` or of files under it, in id order.
    pub fn under(&self, path: &Path) -> Vec<u64> {
        let mut ids: Vec<u64> = self
            .by_path
            .iter()
            .filter(|(p, _)| p.starts_with(path))
            .map(|(_, id)| *id)
            .collect();
        ids.sort_unstable();
        ids
    }

    /// A file (or a folder of files) was renamed: its open documents follow
    /// it, and their languages are detected again from the new names.
    /// Returns each moved document with its old path and language, in id
    /// order.
    pub fn renamed(&mut self, from: &Path, to: &Path) -> Vec<Moved> {
        let mut out = Vec::new();
        for id in self.under(from) {
            let Some(d) = self.docs.get_mut(&id) else {
                continue;
            };
            let Some(old) = d.origin.path().map(Path::to_path_buf) else {
                continue;
            };
            let np = match old.strip_prefix(from) {
                Ok(rel) if !rel.as_os_str().is_empty() => to.join(rel),
                _ => to.to_path_buf(),
            };
            self.by_path.remove(&old);
            self.by_path.insert(np.clone(), id);
            d.buffer.rename_file_path(np.clone());
            d.origin = Origin::File(np.clone());
            // Its unsaved text, if any, is kept under the new name next
            if d.recovery.is_some() {
                d.buffer.set_recovery_pending(true);
            }
            let language = d.detect_language();
            out.push(Moved {
                id,
                path: old,
                language: std::mem::replace(&mut d.language, language).map(|l| l.id),
            });
        }
        out
    }

    /// The file of each document at or under `path` that no longer exists
    /// was deleted: the document keeps its text as unsaved, so it stays
    /// until closed, and saving writes the file again. Returns their ids.
    pub fn deleted(&mut self, path: &Path) -> Vec<u64> {
        let mut out = Vec::new();
        for id in self.under(path) {
            let Some(d) = self.docs.get_mut(&id) else {
                continue;
            };
            let fs = d.buffer.filesystem().clone();
            if d.origin.path().is_some_and(|p| mtime(&fs, p).is_none()) {
                d.disk = None;
                d.disk_len = None;
                d.buffer.set_modified(true);
                // Its text is the only copy now
                d.buffer.set_recovery_pending(true);
                out.push(id);
            }
        }
        out
    }

    pub fn by_path(&self, path: &Path) -> Option<u64> {
        self.by_path.get(path).copied()
    }

    /// The document a language server names by `uri`: the one its own URI
    /// ([`Doc::uri`]) names the same file as, an untitled one by its
    /// `untitled:` URI. Compared as paths read from both URIs, not by the
    /// path the document is kept under: on Windows that is the canonical
    /// `\\?\C:\…`, which no URI spells.
    pub fn by_uri(&self, uri: &str) -> Option<u64> {
        let named = file_uri_to_path(uri);
        self.docs
            .values()
            .find(|d| {
                let own = d.uri();
                match &named {
                    Some(path) => own.and_then(|u| file_uri_to_path(&u)).as_ref() == Some(path),
                    None => own.as_deref() == Some(uri),
                }
            })
            .map(|d| d.id)
    }

    /// A client disconnected: it closes everything.
    pub fn drop_client(&mut self, client: u64) -> Vec<Doc> {
        let ids: Vec<u64> = self.docs.keys().copied().collect();
        ids.into_iter()
            .filter_map(|id| self.close(client, id, false))
            .collect()
    }
}

/// Fewer edits than this are applied one at a time.
const BULK_MIN: usize = 64;

/// `prims` as `(position, deleted, inserted)` edits for one bulk pass: a
/// long run of a delete, an insert, or a delete and an insert at the same
/// position, each one wholly before the one before it, inside a text of
/// `len` bytes. `None` for anything else.
fn bulk_groups(prims: &[Prim], len: usize) -> Option<Vec<(usize, usize, &str)>> {
    if prims.len() < BULK_MIN {
        return None;
    }
    let mut groups: Vec<(usize, usize, &str)> = Vec::new();
    let mut i = 0;
    while i < prims.len() {
        let (pos, del, text, used) = match (&prims[i], prims.get(i + 1)) {
            (Prim::Del { pos, len }, Some(Prim::Ins { pos: at, text })) if at == pos => {
                (*pos, *len, std::str::from_utf8(text).ok()?, 2)
            }
            (Prim::Del { pos, len }, _) => (*pos, *len, "", 1),
            (Prim::Ins { pos, text }, _) => (*pos, 0, std::str::from_utf8(text).ok()?, 1),
        };
        let limit = groups.last().map_or(len, |g| g.0);
        let before = groups.last().is_none_or(|g| pos < g.0);
        if !before || pos + del > limit {
            return None;
        }
        groups.push((pos, del, text));
        i += used;
    }
    Some(groups)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::io::Write;

    fn doc_with(text: impl AsRef<[u8]>) -> (tempfile::TempDir, Docs, u64) {
        let dir = tempfile::tempdir().unwrap();
        let p = dir.path().join("a.txt");
        std::fs::write(&p, text).unwrap();
        let mut docs = Docs::default();
        let (id, _) = docs
            .open(
                1,
                &p,
                std::sync::Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
            )
            .unwrap();
        (dir, docs, id)
    }

    #[test]
    fn a_long_run_of_edits_last_first_applies_as_one_at_a_time() {
        let text: String = (0..200).map(|i| format!("row {i:03} hello\n")).collect();
        // Replace every "hello" (last first), insert before every other
        // row, delete every third row's number.
        let mut prims = Vec::new();
        for i in (0..200).rev() {
            let row = i * 14;
            prims.push(Prim::Del {
                pos: row + 8,
                len: 5,
            });
            prims.push(Prim::Ins {
                pos: row + 8,
                text: "bye\n".into(),
            });
            if i % 3 == 0 {
                prims.push(Prim::Del {
                    pos: row + 4,
                    len: 3,
                });
            }
            if i % 2 == 0 {
                prims.push(Prim::Ins {
                    pos: row,
                    text: "> ".into(),
                });
            }
        }
        assert!(bulk_groups(&prims, text.len()).is_some());
        let (_a, mut bulk, a) = doc_with(&text);
        let (_b, mut each, b) = doc_with(&text);
        let in_bulk = bulk.get(a).unwrap().edit(0, prims.clone(), true).unwrap();
        let d = each.get(b).unwrap();
        let one_by_one = d.apply_each(&prims, true).unwrap();
        let bulk_doc = bulk.get(a).unwrap();
        let n = bulk_doc.len();
        let n2 = d.len();
        assert_eq!(bulk_doc.read(0, n).unwrap(), d.read(0, n2).unwrap());
        assert_eq!(in_bulk.len(), one_by_one.len());
        for (x, y) in in_bulk.iter().zip(&one_by_one) {
            assert_eq!(x.prim, y.prim);
            assert_eq!(x.newlines, y.newlines);
            assert_eq!(x.lsp, y.lsp);
        }
        // Out of order: one at a time.
        let mut shuffled = prims.clone();
        shuffled.swap(0, 10);
        assert!(bulk_groups(&shuffled, text.len()).is_none());
    }

    /// An edit whose last primitive does not fit is refused whole: the text,
    /// the version and the log are as they were, so the server's document
    /// still matches every client's.
    #[test]
    fn an_edit_that_does_not_fit_changes_nothing() {
        let (_d, mut docs, id) = doc_with("hello\n");
        let d = docs.get(id).unwrap();
        let before = d.version;
        let prims = vec![
            Prim::Ins {
                pos: 0,
                text: "a".into(),
            },
            Prim::Del { pos: 4, len: 10 },
        ];
        // Not a bulk run, so it goes one at a time.
        assert!(bulk_groups(&prims, 6).is_none());
        let Err(e) = d.edit(before, prims, true) else {
            panic!("an edit past the end was taken");
        };
        assert_eq!(
            crate::workspace_server::host::error::code_of(&e),
            Code::BadRequest,
            "{e}"
        );
        let n = d.len();
        assert_eq!(d.read(0, n).unwrap(), b"hello\n");
        assert_eq!(d.version, before);
    }

    #[test]
    fn a_window_holds_whole_lines_around_a_position() {
        let text: String = (0..100).map(|i| format!("line {i}\n")).collect();
        let (_d, mut docs, id) = doc_with(&text);
        let d = docs.get(id).unwrap();
        let w = d
            .window(text.find("line 10\n").unwrap() + 3, 2, 3, 1 << 20)
            .unwrap();
        assert_eq!(w.bytes(), b"line 8\nline 9\nline 10\nline 11\nline 12\n");
        assert_eq!(w.first_line, Some(8));
        assert!(!w.head_cut);
        assert!(!w.tail_cut);
    }

    #[test]
    fn a_window_of_a_huge_line_is_cut_inside_it_on_character_boundaries() {
        // One line of three-byte characters, far longer than the cap.
        let text: String = "€".repeat(50_000);
        let (_d, mut docs, id) = doc_with(&text);
        let d = docs.get(id).unwrap();
        let around = 3 * 25_000;
        let w = d.window(around, 10, 10, 10_000).unwrap();
        let (start, end) = (w.start, w.end);
        assert!(start <= around && around - start <= 10_000);
        assert!(end >= around && end - around <= 10_000);
        assert!(text.is_char_boundary(start) && text.is_char_boundary(end));
        assert_eq!(w.bytes(), &text.as_bytes()[start..end]);
        assert!(w.head_cut);
        assert!(w.tail_cut);
        assert!(!w.bof);
        assert!(!w.eof);
        // Near the start, the window starts with the line.
        let w = d.window(30, 10, 10, 10_000).unwrap();
        assert_eq!(w.start, 0);
        assert!(!w.head_cut);
        assert!(w.tail_cut);
    }

    /// The bytes a window's parts stand for, counted as the page counts
    /// them: a string's UTF-8, and one for each lone byte.
    fn counted(w: &TextWindow) -> usize {
        w.text
            .iter()
            .map(|p| match p {
                ot::Part::Str(s) => s.len(),
                ot::Part::Byte(_) => 1,
            })
            .sum()
    }

    /// Valid UTF-8 for longer than the 8 KB a file's encoding is told
    /// from: the file stays UTF-8, its later stray bytes and all, as the
    /// editor loads it.
    fn utf8_head() -> Vec<u8> {
        "valid line\n".repeat(1000).into_bytes()
    }

    #[test]
    fn a_window_carries_bytes_that_are_no_character_exactly() {
        let mut bytes = utf8_head();
        let at = bytes.len();
        bytes.extend_from_slice(b"caf\xc3\xa9 \xff and \xe2\x82 cut\n\x80tail\n");
        let (_d, mut docs, id) = doc_with(&bytes);
        let d = docs.get(id).unwrap();
        assert!(!d.buffer.is_binary());
        let w = d.window(at + 3, 0, 2, 1 << 20).unwrap();
        assert_eq!(
            (w.start, w.end, w.first_line),
            (at, bytes.len(), Some(1000))
        );
        assert_eq!(w.bytes(), &bytes[at..]);
        // Each stray byte alone, as the editor draws it (`<XX>`).
        assert_eq!(
            serde_json::to_value(&w.text).unwrap(),
            serde_json::json!(["café ", 255, " and ", 226, 130, " cut\n", 128, "tail\n"])
        );
        assert_eq!(counted(&w), w.end - w.start);
        // Through the wire and back.
        let back: TextWindow = serde_json::from_value(serde_json::to_value(&w).unwrap()).unwrap();
        assert_eq!(back.bytes(), &bytes[at..]);
    }

    #[test]
    fn a_window_cut_inside_a_line_of_stray_bytes_is_exact() {
        let mut bytes = utf8_head();
        let line = bytes.len();
        for _ in 0..20_000 {
            bytes.extend_from_slice(b"ab\xffc\xe2\x82\xc3\xa9");
        }
        let (_d, mut docs, id) = doc_with(&bytes);
        let d = docs.get(id).unwrap();
        let w = d.window(line + 8 * 10_000 + 3, 10, 10, 10_000).unwrap();
        assert!(w.head_cut && w.tail_cut);
        assert!(w.start > line && w.end < bytes.len());
        assert_eq!(w.bytes(), &bytes[w.start..w.end]);
        assert_eq!(counted(&w), w.end - w.start);
    }

    #[test]
    fn a_binary_files_window_holds_each_byte_past_ascii_alone() {
        let (_d, mut docs, id) = doc_with(b"\x89PNG\r\n\x1a\n\x00\x00caf\xc3\xa9\n");
        let d = docs.get(id).unwrap();
        assert!(d.buffer.is_binary());
        let w = d.window(0, 0, 10, 1 << 20).unwrap();
        assert_eq!(
            serde_json::to_value(&w.text).unwrap(),
            serde_json::json!([137, "PNG\r\n\u{1a}\n\u{0}\u{0}caf", 195, 169, "\n"])
        );
        assert_eq!(w.bytes(), b"\x89PNG\r\n\x1a\n\x00\x00caf\xc3\xa9\n");
    }

    #[test]
    fn save_refuses_over_an_external_change_unless_forced() {
        let (dir, mut docs, id) = doc_with("one\n");
        let p = dir.path().join("a.txt");
        let recovery = dir.path().join("recovery");
        let d = docs.get(id).unwrap();
        let ins = |pos, text: &str| {
            vec![Prim::Ins {
                pos,
                text: text.into(),
            }]
        };
        d.edit(0, ins(0, "zero\n"), false).unwrap();
        d.save(&recovery, false).unwrap();
        assert_eq!(std::fs::read_to_string(&p).unwrap(), "zero\none\n");
        assert!(!d.buffer.is_modified());
        // Its own save is not an external change.
        d.edit(1, ins(0, "a\n"), false).unwrap();
        d.save(&recovery, false).unwrap();

        std::fs::write(&p, "another writer\n").unwrap();
        d.edit(2, ins(0, "b\n"), false).unwrap();
        let e = d.save(&recovery, false).unwrap_err();
        assert_eq!(
            crate::workspace_server::host::error::code_of(&e),
            Code::ChangedOnDisk,
            "{e}"
        );
        assert_eq!(std::fs::read_to_string(&p).unwrap(), "another writer\n");
        d.save(&recovery, true).unwrap();
        assert_eq!(std::fs::read_to_string(&p).unwrap(), "b\na\nzero\none\n");

        // Deleted under it: also a change.
        std::fs::remove_file(&p).unwrap();
        d.edit(3, ins(0, "c\n"), false).unwrap();
        assert!(d.save(&recovery, false).is_err());
    }

    #[test]
    fn a_document_goes_when_its_last_client_closes_it_unmodified() {
        let (_d, mut docs, id) = doc_with("text\n");
        let p = docs.get(id).unwrap().origin.path().unwrap().to_path_buf();
        let fs: Fs = std::sync::Arc::new(fresh_editor_core::model::filesystem::StdFileSystem);
        let (again, new) = docs.open(2, &p, fs.clone()).unwrap();
        assert_eq!((again, new), (id, false), "the second client joins it");
        assert!(docs.close(1, id, false).is_none());
        assert!(docs.close(2, id, false).is_some());
        assert!(docs.get(id).is_err());
        assert_eq!(docs.by_path(&p), None);

        // A modified one stays for the next client, with its edits.
        let (id, _) = docs.open(1, &p, fs.clone()).unwrap();
        docs.get(id)
            .unwrap()
            .edit(
                0,
                vec![Prim::Ins {
                    pos: 0,
                    text: "kept ".into(),
                }],
                false,
            )
            .unwrap();
        assert!(docs.drop_client(1).is_empty());
        let (back, new) = docs.open(3, &p, fs).unwrap();
        assert_eq!((back, new), (id, false));
        assert_eq!(docs.get(id).unwrap().bytes(0, 100).unwrap(), b"kept text\n");
    }

    #[test]
    fn discarding_drops_unsaved_changes_only_from_the_last_holder() {
        let (dir, mut docs, id) = doc_with("disk\n");
        let p = dir.path().join("a.txt");
        let fs: Fs = std::sync::Arc::new(fresh_editor_core::model::filesystem::StdFileSystem);
        let ins = vec![Prim::Ins {
            pos: 0,
            text: "edit ".into(),
        }];
        assert_eq!(docs.open(2, &p, fs.clone()).unwrap(), (id, false));
        docs.get(id).unwrap().edit(0, ins.clone(), false).unwrap();
        // Another client holds it: its changes are theirs too, and stay.
        assert!(docs.close(1, id, true).is_none());
        assert_eq!(docs.get(id).unwrap().bytes(0, 100).unwrap(), b"edit disk\n");
        // The last holder discards: the document goes, and the file opens
        // again as it is on disk.
        assert!(docs.close(2, id, true).is_some());
        let (again, new) = docs.open(1, &p, fs).unwrap();
        assert!(new);
        assert_eq!(docs.get(again).unwrap().bytes(0, 100).unwrap(), b"disk\n");
        assert_eq!(std::fs::read_to_string(&p).unwrap(), "disk\n");
    }

    #[test]
    fn a_diff_applied_as_edits_gives_the_new_text() {
        for (old, new) in [
            ("a\nb\nc\n", "a\nB\nc\n"),
            ("one\ntwo\nthree\n", "zero\none\nthree\nfour"),
            ("", "new\n"),
            ("gone\n", ""),
            ("héllo wörld\nx\n", "héllo wörld!\nx\ny\n"),
            ("same\n", "same\n"),
        ] {
            let (_d, mut docs, id) = doc_with(old);
            let d = docs.get(id).unwrap();
            let prims = diff_prims(old, new);
            d.edit(0, prims.clone(), false).unwrap();
            assert_eq!(
                d.bytes(0, 1000).unwrap(),
                new.as_bytes(),
                "{old:?} -> {new:?}"
            );
            if old == new {
                assert!(prims.is_empty());
            }
        }
        // Only what differs is touched: one character in a line.
        assert_eq!(
            diff_prims("abc\ndef\n", "abc\ndXf\n"),
            [
                Prim::Del { pos: 5, len: 1 },
                Prim::Ins {
                    pos: 5,
                    text: "X".into()
                }
            ]
        );
    }

    #[test]
    fn concurrent_edits_converge() {
        let (_d, mut docs, id) = doc_with("hello world\n");
        let d = docs.get(id).unwrap();
        // Client 1 inserts at 5 against version 0; client 2, also at
        // version 0, deletes "world".
        d.edit(
            0,
            vec![Prim::Ins {
                pos: 5,
                text: ",".into(),
            }],
            false,
        )
        .unwrap();
        d.edit(0, vec![Prim::Del { pos: 6, len: 5 }], false)
            .unwrap();
        assert_eq!(d.bytes(0, 100).unwrap(), b"hello, \n");
        assert_eq!(d.version, 2);
    }

    #[test]
    fn a_language_server_names_a_file_or_an_untitled_document_by_uri() {
        let (_d, mut docs, id) = doc_with("x\n");
        let fs: Fs = std::sync::Arc::new(fresh_editor_core::model::filesystem::StdFileSystem);
        let u = docs.create(1, fs);
        let file_uri = docs.get(id).unwrap().uri().unwrap();
        assert!(file_uri.starts_with("file://"));
        assert_eq!(docs.by_uri(&file_uri), Some(id));
        assert_eq!(docs.by_uri("untitled:Untitled-1"), Some(u));
        assert_eq!(docs.by_uri("untitled:Untitled-2"), None);
    }

    #[test]
    fn huge_file_is_lazy_and_unindexed() {
        let dir = tempfile::tempdir().unwrap();
        let p = dir.path().join("big.log");
        let mut f = std::fs::File::create(&p).unwrap();
        let line = "a fairly ordinary log line of text, number ";
        let mut n = 0usize;
        let mut written = 0usize;
        while written < LARGE_FILE_THRESHOLD + 1_000_000 {
            let l = format!("{line}{n}\n");
            written += l.len();
            f.write_all(l.as_bytes()).unwrap();
            n += 1;
        }
        drop(f);
        let mut docs = Docs::default();
        let (id, _) = docs
            .open(
                1,
                &p,
                std::sync::Arc::new(fresh_editor_core::model::filesystem::StdFileSystem),
            )
            .unwrap();
        let d = docs.get(id).unwrap();
        assert!(d.buffer.is_large_file());
        assert_eq!(d.buffer.line_count(), None);
        let mid = d.len() / 2;
        let w = d.window(mid, 0, 5, usize::MAX).unwrap();
        let t = String::from_utf8(w.bytes()).unwrap();
        assert_eq!(t.lines().count(), 5);
        assert!(t.starts_with(line));
        assert!(w.first_line.is_none());
        // Edit in the middle and read it back.
        let s = w.start;
        d.edit(
            0,
            vec![Prim::Ins {
                pos: s,
                text: "EDITED ".into(),
            }],
            false,
        )
        .unwrap();
        let w = d.window(s, 0, 1, usize::MAX).unwrap();
        assert!(w.bytes().starts_with(b"EDITED a fairly"));
    }
}
