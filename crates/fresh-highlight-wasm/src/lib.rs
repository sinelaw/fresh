//! The web client's WebAssembly module, with a raw C ABI (no bindings
//! generator): its syntax highlighter ([`fresh_highlight::Highlighter`],
//! the `hl_*` calls), its buffers' marker lists ([`markers`], the `mk_*`
//! calls), the grapheme clusters it lays text out by ([`clusters`], the
//! `uc_*` call) and the editor's `file://` URI conversions
//! ([`fresh_core::file_uri`], the `uri_*` calls) and its scroll sync
//! ([`fresh_core::scroll_sync`]: the `sync_map` call's line mapping, the
//! `sync_rows` call's visual rows, the `sync_flat_rows` call's comparison
//! rows) and operational transform ([`fresh_core::ot`], the `ot_rebase`
//! call).
//!
//! One highlighter per module instance, and any number of marker lists.
//! Text crosses as UTF-8 in memory the caller gets from [`hl_alloc`] and
//! gives back with [`hl_free`] (calls only read it); every integer is a
//! `u32`. Calls that can fail return a code, [`OK`] or [`ERROR`], or a
//! result pointer that is null on failure; after a failure [`hl_error`]
//! describes it. A list argument ([`hl_regions`], [`hl_build`]) is a
//! compact byte encoding: little-endian `u32` words and UTF-8 texts, each
//! text behind its byte length (`[len u32][utf8]`), each list behind its
//! item count (`[n u32]` then the items), nothing padded.
//!
//! Results ([`hl_take`], [`hl_error`], [`hl_categories`], [`hl_build`], the
//! `hl_regions`, `mk_*`, `uc_*` and `uri_*` answers) live in the module's own
//! buffers: valid until the next call.

mod clusters;
mod encoding;
mod markers;

use encoding::Reader;
use fresh_highlight::{
    load_syntax_set, Category, DeclaredRegion, Grammar, Highlighter, LineRuns, RegionRole,
    RegionStatus, Roles, TableLine, TableRole,
};
use markers::{Markers, Placed};
use std::alloc::{alloc, dealloc, Layout};
use std::cell::RefCell;
use std::collections::HashMap;
use std::ptr::{self, NonNull};

/// The call succeeded.
pub const OK: u32 = 0;
/// The call failed; [`hl_error`] says why.
pub const ERROR: u32 = 1;

/// [`hl_work`]: everything is highlighted.
pub const WORK_DONE: u32 = 0;
/// [`hl_work`]: work remains.
pub const WORK_MORE: u32 = 1;
/// [`hl_work`]: a document failed and was closed; [`hl_error`] says which.
pub const WORK_ERROR: u32 = 2;

/// A marker end's gravity: text inserted exactly there goes after it.
pub const LEFT: u32 = 0;
/// A marker end's gravity: text inserted exactly there goes before it.
pub const RIGHT: u32 = 1;

/// [`hl_take`] line flag: the runs are exact (else provisional).
pub const LINE_EXACT: u32 = 1 << 0;
/// [`hl_take`] line flag: the line's roles are known. Without it the line's
/// role bits are all clear and say nothing: its runs are provisional, or a
/// line its roles depend on is not parsed exactly yet. With it, clear role
/// bits mean the line has none.
pub const LINE_ROLES_KNOWN: u32 = 1 << 1;
/// [`hl_take`] line flag: an embedded region's opening delimiter.
pub const LINE_REGION_OPEN: u32 = 1 << 2;
/// [`hl_take`] line flag: a content line strictly inside a region.
pub const LINE_REGION_BODY: u32 = 1 << 3;
/// [`hl_take`] line flag: a region's closing delimiter.
pub const LINE_REGION_CLOSE: u32 = 1 << 4;
/// [`hl_take`] line flag: a table's header row.
pub const LINE_TABLE_HEADER: u32 = 1 << 5;
/// [`hl_take`] line flag: a table's delimiter row.
pub const LINE_TABLE_DELIMITER: u32 = 1 << 6;
/// [`hl_take`] line flag: a table's data row.
pub const LINE_TABLE_ROW: u32 = 1 << 7;
/// [`hl_take`] line flag: the table's first data row (with
/// [`LINE_TABLE_ROW`]).
pub const LINE_TABLE_FIRST_ROW: u32 = 1 << 8;
/// [`hl_take`] line flag: the table's last line (with
/// [`LINE_TABLE_DELIMITER`] or [`LINE_TABLE_ROW`]).
pub const LINE_TABLE_LAST: u32 = 1 << 9;

/// [`hl_regions`]: the region is kept.
pub const REGION_KEPT: u32 = 0;
/// [`hl_regions`]: the region is kept, but no syntax claims its language:
/// its rows keep the styling they have.
pub const REGION_UNKNOWN_LANGUAGE: u32 = 1;
/// [`hl_regions`]: the region is dropped: it overlaps the region before it
/// in byte order.
pub const REGION_OVERLAPS: u32 = 2;
/// [`hl_regions`]: the region is dropped: it ends at or before its start.
pub const REGION_EMPTY: u32 = 3;

struct Module {
    highlighter: Option<Highlighter>,
    /// The last error: `[len u32][utf8]`.
    error: Vec<u8>,
    /// The last take's words.
    taken: Vec<u32>,
    /// The category theme keys: `[len u32][utf8 JSON]`.
    categories: Vec<u8>,
    /// The last syntax set built: `[len u32][packdump]`.
    built: Vec<u8>,
    /// The marker lists, by handle, and the handle the next one gets.
    lists: HashMap<u32, Markers>,
    next_list: u32,
    /// The last `mk_*` answer: `[n u32]` then `n` words.
    answer: Vec<u32>,
    /// The last `uri_*` answer: `[len u32][utf8]`.
    converted: Vec<u8>,
}

impl Default for Module {
    fn default() -> Self {
        Module {
            highlighter: None,
            // No message yet: a frame of length 0.
            error: 0u32.to_le_bytes().to_vec(),
            taken: Vec::new(),
            categories: Vec::new(),
            built: Vec::new(),
            lists: HashMap::new(),
            next_list: 0,
            answer: Vec::new(),
            converted: Vec::new(),
        }
    }
}

thread_local! {
    static MODULE: RefCell<Module> = RefCell::default();
}

fn with<R>(f: impl FnOnce(&mut Module) -> R) -> R {
    MODULE.with_borrow_mut(f)
}

impl Module {
    fn highlighter(&mut self) -> Result<&mut Highlighter, String> {
        self.highlighter
            .as_mut()
            .ok_or_else(|| "hl_init has not been called".to_string())
    }

    fn list(&mut self, list: u32) -> Result<&mut Markers, String> {
        self.lists
            .get_mut(&list)
            .ok_or_else(|| format!("no marker list {list}"))
    }

    /// An answer's words as the answer buffer, or the failure: the buffer's
    /// address, null on failure.
    fn answer(&mut self, words: Result<Vec<u32>, String>) -> *const u32 {
        match words.and_then(|words| Ok((word(words.len())?, words))) {
            Ok((len, words)) => {
                self.answer.clear();
                self.answer.push(len);
                self.answer.extend(words);
                self.answer.as_ptr()
            }
            Err(message) => {
                self.fail(&message);
                ptr::null()
            }
        }
    }

    fn fail(&mut self, message: &str) {
        // A message too long to frame is reported by why it could not be.
        self.error = framed(message.as_bytes())
            .or_else(|too_long| framed(too_long.as_bytes()))
            .expect("the reason a message is too long frames");
    }

    /// A call's result as its return code.
    fn code(&mut self, result: Result<(), String>) -> u32 {
        match result {
            Ok(()) => OK,
            Err(message) => {
                self.fail(&message);
                ERROR
            }
        }
    }
}

/// A count, offset or id as a word, the unit the C ABI answers in; one
/// that does not fit is an error.
fn word<N>(n: N) -> Result<u32, String>
where
    N: TryInto<u32> + Copy + std::fmt::Display,
{
    n.try_into()
        .map_err(|_| format!("{n} does not fit in 32 bits"))
}

/// `bytes` behind their length: `[len u32][bytes]`.
fn framed(bytes: &[u8]) -> Result<Vec<u8>, String> {
    Ok(word(bytes.len())?
        .to_le_bytes()
        .into_iter()
        .chain(bytes.iter().copied())
        .collect())
}

/// # Safety
/// `ptr` points to `len` readable bytes, or `len` is 0.
unsafe fn bytes<'a>(ptr: *const u8, len: u32) -> &'a [u8] {
    if len == 0 {
        &[]
    } else {
        // SAFETY: the caller's contract.
        unsafe { std::slice::from_raw_parts(ptr, len as usize) }
    }
}

/// # Safety
/// As [`bytes`].
unsafe fn text<'a>(ptr: *const u8, len: u32) -> Result<&'a str, String> {
    // SAFETY: the caller's contract.
    std::str::from_utf8(unsafe { bytes(ptr, len) }).map_err(|e| format!("text is not UTF-8: {e}"))
}

fn layout(len: u32) -> Result<Layout, String> {
    Layout::array::<u8>(len as usize).map_err(|e| format!("cannot allocate {len} bytes: {e}"))
}

/// Allocate `len` bytes for the caller to write into. Null when they cannot
/// be had (see [`hl_error`]).
#[no_mangle]
pub extern "C" fn hl_alloc(len: u32) -> *mut u8 {
    if len == 0 {
        return NonNull::dangling().as_ptr();
    }
    let allocated = layout(len).and_then(|layout| {
        // SAFETY: the layout's size is not zero.
        NonNull::new(unsafe { alloc(layout) })
            .map(NonNull::as_ptr)
            .ok_or_else(|| format!("out of memory allocating {len} bytes"))
    });
    allocated.unwrap_or_else(|message| {
        with(|m| m.fail(&message));
        ptr::null_mut()
    })
}

/// Free what [`hl_alloc`] gave for `len` bytes.
///
/// # Safety
/// `ptr` came from `hl_alloc(len)` and is not used again.
#[no_mangle]
pub unsafe extern "C" fn hl_free(ptr: *mut u8, len: u32) {
    if len == 0 {
        return;
    }
    let layout = layout(len).expect("hl_alloc allocated this layout");
    // SAFETY: the caller's contract.
    unsafe { dealloc(ptr, layout) }
}

/// Load the syntax set from an uncompressed packdump (the default set, or
/// one [`hl_build`] made). Replaces any earlier highlighter: every document
/// open in it is closed, its id free again, and the caller reopens the ones
/// it still wants (their wanted ranges, regions and highlights go with
/// them). When the packdump does not load, the earlier highlighter and its
/// documents stay as they were.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hl_init(ptr: *const u8, len: u32) -> u32 {
    // SAFETY: the caller's contract.
    let packdump = unsafe { bytes(ptr, len) };
    with(|m| {
        let loaded = load_syntax_set(packdump)
            .map(|syntaxes| m.highlighter = Some(Highlighter::new(syntaxes)))
            .map_err(|e| e.to_string());
        m.code(loaded)
    })
}

/// Open document `doc` with a text, highlighted with the syntax of the given
/// name.
///
/// # Safety
/// Each pointer points to its length's readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hl_open(
    doc: u32,
    syntax_ptr: *const u8,
    syntax_len: u32,
    text_ptr: *const u8,
    text_len: u32,
) -> u32 {
    with(|m| {
        let opened = (|| {
            // SAFETY: the caller's contract.
            let (syntax, text) =
                unsafe { (text(syntax_ptr, syntax_len)?, text(text_ptr, text_len)?) };
            m.highlighter()?
                .open(doc, syntax, text)
                .map_err(|e| e.to_string())
        })();
        m.code(opened)
    })
}

/// Open document `doc` with a text in declared-regions mode: plain text,
/// coloured only in the regions [`hl_regions`] declares (it has none yet).
///
/// # Safety
/// `text_ptr` points to `text_len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hl_open_declared(doc: u32, text_ptr: *const u8, text_len: u32) -> u32 {
    with(|m| {
        let opened = (|| {
            // SAFETY: the caller's contract.
            let text = unsafe { text(text_ptr, text_len)? };
            m.highlighter()?
                .open_declared(doc, text)
                .map_err(|e| e.to_string())
        })();
        m.code(opened)
    })
}

/// Replace the regions declared over document `doc` (opened with
/// [`hl_open_declared`]). The regions are a list (see the module docs) of
///
/// `[start u32][end u32][prefix u32][streams: n u32, n × stream u32]`
/// `[language: len u32, utf8]`
///
/// — the byte range of whole rows in the current text, the bytes skipped at
/// each row's start, the parse streams the rows feed (none: stream 0), and
/// the language token or path that picks the grammar. Answers `[status]`
/// per region, in the order given: [`REGION_KEPT`],
/// [`REGION_UNKNOWN_LANGUAGE`], [`REGION_OVERLAPS`] or [`REGION_EMPTY`]
/// (the last two dropped). A region past the text's end, or a malformed
/// list, is an error, and the regions stay as they were. Every line is
/// highlighted anew; [`hl_close`] drops them with the document.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hl_regions(doc: u32, ptr: *const u8, len: u32) -> *const u32 {
    // SAFETY: the caller's contract.
    let encoded = unsafe { bytes(ptr, len) };
    with(|m| {
        let set = (|| {
            let regions = declared_regions(encoded)?;
            let statuses = m
                .highlighter()?
                .set_regions(doc, &regions)
                .map_err(|e| e.to_string())?;
            Ok(statuses.into_iter().map(region_status).collect())
        })();
        m.answer(set)
    })
}

fn declared_regions(encoded: &[u8]) -> Result<Vec<DeclaredRegion>, String> {
    let mut reader = Reader::new(encoded, "the region list");
    let regions = reader.list(|r| {
        Ok(DeclaredRegion {
            start: r.size()?,
            end: r.size()?,
            prefix: r.size()?,
            streams: r.list(Reader::word)?,
            language: r.text()?.to_string(),
        })
    })?;
    reader.finish()?;
    Ok(regions)
}

fn region_status(status: RegionStatus) -> u32 {
    match status {
        RegionStatus::Kept => REGION_KEPT,
        RegionStatus::UnknownLanguage => REGION_UNKNOWN_LANGUAGE,
        RegionStatus::Overlaps => REGION_OVERLAPS,
        RegionStatus::Empty => REGION_EMPTY,
    }
}

/// Build a syntax set: the uncompressed packdump given (the one [`hl_init`]
/// loads) with `.sublime-syntax` grammars added after its own syntaxes, so
/// that one of a name already in the set shadows it. The sources are a list
/// (see the module docs) of `[name: len u32, utf8][source: len u32, utf8]`:
/// the name the grammar is reported by, and is named when its YAML names
/// none, and its YAML. Answers `[len u32][packdump]`, uncompressed, for
/// [`hl_init`]; null when the packdump does not load or a grammar does not
/// parse — every grammar that does not is named in [`hl_error`].
///
/// Touches no highlighter: a module instance can build sets while another
/// highlights.
///
/// # Safety
/// Each pointer points to its length's readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hl_build(
    packdump_ptr: *const u8,
    packdump_len: u32,
    sources_ptr: *const u8,
    sources_len: u32,
) -> *const u8 {
    // SAFETY: the caller's contract.
    let (packdump, sources) = unsafe {
        (
            bytes(packdump_ptr, packdump_len),
            bytes(sources_ptr, sources_len),
        )
    };
    with(|m| {
        let built = (|| {
            let mut reader = Reader::new(sources, "the grammar list");
            let grammars = reader.list(|r| {
                Ok(Grammar {
                    name: r.text()?,
                    source: r.text()?,
                })
            })?;
            reader.finish()?;
            framed(
                &fresh_highlight::build_syntax_set(packdump, &grammars)
                    .map_err(|e| e.to_string())?,
            )
        })();
        match built {
            Ok(set) => {
                m.built = set;
                m.built.as_ptr()
            }
            Err(message) => {
                m.fail(&message);
                ptr::null()
            }
        }
    })
}

#[no_mangle]
pub extern "C" fn hl_close(doc: u32) -> u32 {
    with(|m| {
        let closed = (|| m.highlighter()?.close(doc).map_err(|e| e.to_string()))();
        m.code(closed)
    })
}

/// Replace `delete_len` bytes at byte `start` of document `doc` with a text.
///
/// # Safety
/// `text_ptr` points to `text_len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn hl_edit(
    doc: u32,
    start: u32,
    delete_len: u32,
    text_ptr: *const u8,
    text_len: u32,
) -> u32 {
    with(|m| {
        let edited = (|| {
            // SAFETY: the caller's contract.
            let insert = unsafe { text(text_ptr, text_len)? };
            m.highlighter()?
                .edit(doc, start as usize, delete_len as usize, insert)
                .map_err(|e| e.to_string())
        })();
        m.code(edited)
    })
}

/// Have [`hl_work`] parse lines `from_line..to_line` (end exclusive) of
/// document `doc` first.
#[no_mangle]
pub extern "C" fn hl_want(doc: u32, from_line: u32, to_line: u32) -> u32 {
    with(|m| {
        let wanted = (|| {
            m.highlighter()?
                .want(doc, from_line as usize, to_line as usize)
                .map_err(|e| e.to_string())
        })();
        m.code(wanted)
    })
}

/// Parse about `budget_bytes`: [`WORK_DONE`], [`WORK_MORE`] or
/// [`WORK_ERROR`].
#[no_mangle]
pub extern "C" fn hl_work(budget_bytes: u32) -> u32 {
    with(|m| {
        let worked = (|| {
            m.highlighter()?
                .work(budget_bytes as usize)
                .map_err(|e| e.to_string())
        })();
        match worked {
            Ok(true) => WORK_MORE,
            Ok(false) => WORK_DONE,
            Err(message) => {
                m.fail(&message);
                WORK_ERROR
            }
        }
    })
}

/// The lines of document `doc` whose runs or roles changed since the last
/// take, as `[n u32]` then `n` words: `n_lines`, then per line `[line, flags,
/// n_runs]` and `n_runs` × `[start, len, category_index, background]`,
/// where `background` is `1 << 31 | category_index` of the category the run
/// sits on, or 0 for none. Null on error (see [`hl_error`]).
///
/// `flags` is a set of bits: [`LINE_EXACT`] when the runs are exact, and
/// the line's roles. [`LINE_ROLES_KNOWN`] says whether they are known;
/// when they are, at most one of [`LINE_REGION_OPEN`], [`LINE_REGION_BODY`]
/// and [`LINE_REGION_CLOSE`] is set (none: the line is in no embedded
/// region), and at most one of [`LINE_TABLE_HEADER`],
/// [`LINE_TABLE_DELIMITER`] and [`LINE_TABLE_ROW`] (none: in no table),
/// with [`LINE_TABLE_FIRST_ROW`] and [`LINE_TABLE_LAST`] qualifying it.
#[no_mangle]
pub extern "C" fn hl_take(doc: u32) -> *const u32 {
    with(|m| {
        let taken = (|| encode(&m.highlighter()?.take(doc).map_err(|e| e.to_string())?))();
        match taken {
            Ok(words) => {
                m.taken = words;
                m.taken.as_ptr()
            }
            Err(message) => {
                m.fail(&message);
                ptr::null()
            }
        }
    })
}

/// A run's background category as one word: `BACKGROUND | index`, or 0
/// for none.
const BACKGROUND: u32 = 1 << 31;
fn background(category: Option<Category>) -> u32 {
    category.map_or(0, |c| BACKGROUND | u32::from(c.index()))
}

/// A line's [`hl_take`] flags.
fn flags(line: &LineRuns) -> u32 {
    let exact = if line.exact { LINE_EXACT } else { 0 };
    let roles = match line.roles {
        Roles::Unknown => 0,
        Roles::Known { region, table } => {
            LINE_ROLES_KNOWN | region.map_or(0, region_flag) | table.map_or(0, table_flags)
        }
    };
    exact | roles
}

fn region_flag(role: RegionRole) -> u32 {
    match role {
        RegionRole::Open => LINE_REGION_OPEN,
        RegionRole::Body => LINE_REGION_BODY,
        RegionRole::Close => LINE_REGION_CLOSE,
    }
}

fn table_flags(table: TableLine) -> u32 {
    let role = match table.role {
        TableRole::Header => LINE_TABLE_HEADER,
        TableRole::Delimiter => LINE_TABLE_DELIMITER,
        TableRole::Row => LINE_TABLE_ROW,
    };
    let first_row = if table.first_row {
        LINE_TABLE_FIRST_ROW
    } else {
        0
    };
    let last = if table.last { LINE_TABLE_LAST } else { 0 };
    role | first_row | last
}

fn encode(lines: &[LineRuns]) -> Result<Vec<u32>, String> {
    let mut out = vec![0, word(lines.len())?];
    for line in lines {
        out.extend([line.line, flags(line), word(line.runs.len())?]);
        out.extend(line.runs.iter().flat_map(|run| {
            [
                run.start,
                run.len,
                u32::from(run.cat.index()),
                background(run.background),
            ]
        }));
    }
    out[0] = word(out.len() - 1)?;
    Ok(out)
}

/// The last error: `[len u32][utf8]` (empty before any).
#[no_mangle]
pub extern "C" fn hl_error() -> *const u8 {
    with(|m| m.error.as_ptr())
}

/// The categories' theme keys, by category index: `[len u32][utf8 JSON
/// array of strings]`.
#[no_mangle]
pub extern "C" fn hl_categories() -> *const u8 {
    with(|m| {
        if m.categories.is_empty() {
            // Theme keys are plain identifiers and dots: nothing to escape.
            let keys: Vec<String> = Category::ALL
                .iter()
                .map(|c| format!("\"{}\"", c.theme_key()))
                .collect();
            match framed(format!("[{}]", keys.join(",")).as_bytes()) {
                Ok(categories) => m.categories = categories,
                Err(message) => {
                    m.fail(&message);
                    return ptr::null();
                }
            }
        }
        m.categories.as_ptr()
    })
}

// ---------------------------------------------------------------- markers

/// A gravity argument: [`LEFT`] or [`RIGHT`], as whether it is right.
fn right(gravity: u32) -> Result<bool, String> {
    match gravity {
        LEFT => Ok(false),
        RIGHT => Ok(true),
        other => Err(format!("gravity {other} is neither LEFT (0) nor RIGHT (1)")),
    }
}

fn placed_words(m: Placed) -> [u32; 3] {
    [m.id, m.start, m.end]
}

/// A new, empty marker list: answers `[list]`.
#[no_mangle]
pub extern "C" fn mk_new() -> *const u32 {
    with(|m| {
        let made = (|| {
            let list = m.next_list;
            m.next_list = list
                .checked_add(1)
                .ok_or_else(|| "this module has made 2^32 marker lists".to_string())?;
            m.lists.insert(list, Markers::default());
            Ok(vec![list])
        })();
        m.answer(made)
    })
}

/// Let marker list `list` go, with its markers.
#[no_mangle]
pub extern "C" fn mk_drop(list: u32) -> u32 {
    with(|m| {
        let dropped = m
            .lists
            .remove(&list)
            .map(|_| ())
            .ok_or_else(|| format!("no marker list {list}"));
        m.code(dropped)
    })
}

/// A point marker at `pos` with `gravity` ([`LEFT`] or [`RIGHT`]): answers
/// `[id]`.
#[no_mangle]
pub extern "C" fn mk_point(list: u32, pos: u32, gravity: u32) -> *const u32 {
    with(|m| {
        let made = (|| Ok(vec![m.list(list)?.point(pos, right(gravity)?)?]))();
        m.answer(made)
    })
}

/// A span marker over `start..end`, each end with its gravity ([`LEFT`] or
/// [`RIGHT`]): answers `[id]`.
#[no_mangle]
pub extern "C" fn mk_span(
    list: u32,
    start: u32,
    end: u32,
    start_gravity: u32,
    end_gravity: u32,
) -> *const u32 {
    with(|m| {
        let made = (|| {
            let (start_right, end_right) = (right(start_gravity)?, right(end_gravity)?);
            Ok(vec![m.list(list)?.span(
                start,
                end,
                start_right,
                end_right,
            )?])
        })();
        m.answer(made)
    })
}

/// Remove marker `id`.
#[no_mangle]
pub extern "C" fn mk_delete(list: u32, id: u32) -> u32 {
    with(|m| {
        let deleted = (|| m.list(list)?.delete(id))();
        m.code(deleted)
    })
}

/// Move every marker through an edit: `removed` bytes deleted at `at`, then
/// `inserted` bytes inserted there.
#[no_mangle]
pub extern "C" fn mk_edit(list: u32, at: u32, removed: u32, inserted: u32) -> u32 {
    with(|m| {
        let edited = (|| {
            m.list(list)?.edit(at, removed, inserted);
            Ok(())
        })();
        m.code(edited)
    })
}

/// Where marker `id` is: answers `[id, start, end]`.
#[no_mangle]
pub extern "C" fn mk_get(list: u32, id: u32) -> *const u32 {
    with(|m| {
        let got = (|| Ok(placed_words(m.list(list)?.get(id)?).to_vec()))();
        m.answer(got)
    })
}

/// The markers touching `start..end` (see [`Markers::query`]): answers
/// `[id, start, end]` each, by start, then by creation.
#[no_mangle]
pub extern "C" fn mk_query(list: u32, start: u32, end: u32) -> *const u32 {
    with(|m| {
        let found = (|| {
            let found = m.list(list)?.query(start, end)?;
            Ok(found.into_iter().flat_map(placed_words).collect())
        })();
        m.answer(found)
    })
}

// ---------------------------------------------------------------- clusters

/// The grapheme clusters of a UTF-8 text: answers `[bytes, units, width]`
/// each, in order (UTF-8 bytes, UTF-16 code units, columns). The text's last
/// cluster may continue past its end.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn uc_clusters(ptr: *const u8, len: u32) -> *const u32 {
    with(|m| {
        // SAFETY: the caller's contract.
        let measured = unsafe { text(ptr, len) }.and_then(|t| {
            clusters::clusters(t)
                .into_iter()
                .map(|c| Ok([word(c.bytes)?, word(c.units)?, word(c.width)?]))
                .collect::<Result<Vec<_>, String>>()
                .map(|words| words.concat())
        });
        m.answer(measured)
    })
}

// ---------------------------------------------------------------- scroll sync

/// A line of one of two panes scrolled together, mapped to the other
/// through `anchors` (the editor's scroll-sync mapping,
/// [`fresh_core::scroll_sync::map_through_anchors`]): `[n u32]` then `n`
/// `[this side, other side]` pairs, ordered by this side. Answers
/// `[line]`.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn sync_map(ptr: *const u8, len: u32, line: u32) -> *const u32 {
    with(|m| {
        // SAFETY: the caller's contract.
        let b = unsafe { bytes(ptr, len) };
        let mapped = (|| {
            let mut r = Reader::new(b, "anchors");
            let anchors = r.list(|r| Ok((r.size()?, r.size()?)))?;
            r.finish()?;
            let to = fresh_core::scroll_sync::map_through_anchors(
                anchors.iter().copied(),
                line as usize,
            );
            Ok(vec![word(to)?])
        })();
        m.answer(mapped)
    })
}

/// The partner's top of two panes showing the same text laid out
/// differently (markdown's source beside its document), lined up in visual
/// rows as the editor lines its panes up
/// ([`fresh_core::scroll_sync::partner_top`]): `[left leads, left top, left
/// height, right top, right height, has previous, previous leader top,
/// previous partner top]` (`u32`s; flags 0 or 1), then each pane's rows per
/// line, `[n u32]` then `n` `u32`s, the left (the source) first. Each pane
/// scrolls to its rows less its height. Answers `[top]`.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn sync_rows(ptr: *const u8, len: u32) -> *const u32 {
    use fresh_core::scroll_sync::{partner_top, LineRows, RowLayout, SyncPane};
    with(|m| {
        // SAFETY: the caller's contract.
        let b = unsafe { bytes(ptr, len) };
        let top = (|| {
            let mut r = Reader::new(b, "pane rows");
            let left_leads = r.word()? != 0;
            let (l_top, l_height, r_top, r_height) = (r.word()?, r.word()?, r.word()?, r.word()?);
            let has_previous = r.word()? != 0;
            let previous = (r.word()?, r.word()?);
            let left = LineRows::new(&r.list(|r| r.word())?);
            let right = LineRows::new(&r.list(|r| r.word())?);
            r.finish()?;
            let pane = |rows: &LineRows, top: u32, height: u32| {
                let max_top = rows.total_rows().saturating_sub(height);
                SyncPane {
                    top: top.min(max_top),
                    height,
                    max_top,
                }
            };
            let to = partner_top(
                &left,
                &right,
                pane(&left, l_top, l_height),
                pane(&right, r_top, r_height),
                left_leads,
                has_previous.then_some(previous),
            );
            Ok(vec![to])
        })();
        m.answer(top)
    })
}

/// The partner's top of a comparison's two panes, unwrapped, lined up row for
/// row as the editor lines them up, their filler rows counted
/// ([`fresh_core::scroll_sync::flat_partner_top`]): `[top]` (this pane's top
/// row), the anchors pairing the two sides' lines (`[n u32]` then `n` pairs,
/// `(this side, other side)`), then each pane's lines (`[n u32]` then `n`
/// pairs: a line's rows, and how many of them are drawn above its text,
/// [`fresh_core::scroll_sync::FlatLines`]), this pane first. Answers
/// `[row, line, rows into it]`: the partner's top row, and the line it
/// belongs to and how many of that line's rows are above it.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn sync_flat_rows(ptr: *const u8, len: u32) -> *const u32 {
    use fresh_core::scroll_sync::{flat_partner_top, FlatLines};
    with(|m| {
        // SAFETY: the caller's contract.
        let b = unsafe { bytes(ptr, len) };
        let placed = (|| {
            let mut r = Reader::new(b, "comparison rows");
            let top = r.size()?;
            let anchors = r.list(|r| Ok((r.size()?, r.size()?)))?;
            let this = FlatLines::new(&r.list(|r| Ok((r.word()?, r.word()?)))?);
            let other = FlatLines::new(&r.list(|r| Ok((r.word()?, r.word()?)))?);
            r.finish()?;
            let rows = anchors
                .iter()
                .map(|&(a, o)| (this.text_row(a), other.text_row(o)));
            let row = flat_partner_top(rows, top, other.total_rows());
            let (line, into) = other.locate(row);
            Ok(vec![word(row)?, word(line)?, word(into)?])
        })();
        m.answer(placed)
    })
}

// ---------------------------------------------------------------- file URIs

/// A conversion's answer as the text buffer: its address, null on failure.
fn converted(m: &mut Module, out: Result<String, String>) -> *const u8 {
    match out.and_then(|s| framed(s.as_bytes())) {
        Ok(bytes) => {
            m.converted = bytes;
            m.converted.as_ptr()
        }
        Err(message) => {
            m.fail(&message);
            ptr::null()
        }
    }
}

/// A path's `file://` URI, as the editor's plugin API gives it
/// (`pathToFileUri`): `[len u32][utf8]`, empty when the path has none (a
/// relative path).
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn uri_from_path(ptr: *const u8, len: u32) -> *const u8 {
    with(|m| {
        // SAFETY: the caller's contract.
        let uri = unsafe { text(ptr, len) }.map(|p| {
            fresh_core::file_uri::path_to_file_uri(std::path::Path::new(p)).unwrap_or_default()
        });
        converted(m, uri)
    })
}

/// A `file://` URI's path, as the editor's plugin API gives it
/// (`fileUriToPath`): `[len u32][utf8]`, empty when it is not a file URI.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn uri_to_path(ptr: *const u8, len: u32) -> *const u8 {
    with(|m| {
        // SAFETY: the caller's contract.
        let path = unsafe { text(ptr, len) }.map(|u| {
            fresh_core::file_uri::file_uri_to_path(u)
                .map(|p| p.to_string_lossy().into_owned())
                .unwrap_or_default()
        });
        converted(m, path)
    })
}

// ---------------------------------------------------------------- entries

/// A virtual buffer's entries as the editor lays them into the buffer
/// (fresh-core `TextPropertyEntry::normalize_widths`: segments joined,
/// truncated, padded, inline overlays in bytes of the final text), each
/// read as the editor reads a plugin's (`TextPropertyEntry::from_plugin`:
/// one that is not an entry is left out). In: a JSON array of the plugin's
/// entries; out: `[len u32][utf8]` of the JSON array of the entries laid
/// out, null (with the error) when the input is not a JSON array.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn entries_normalize(ptr: *const u8, len: u32) -> *const u8 {
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let given: Vec<serde_json::Value> =
                serde_json::from_str(json).map_err(|e| e.to_string())?;
            let entries: Vec<_> = given
                .iter()
                .filter_map(fresh_core::text_property::TextPropertyEntry::from_plugin)
                .map(|mut e| {
                    e.normalize_widths();
                    e
                })
                .collect();
            serde_json::to_string(&entries).map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

/// A plugin's `defineConfigX(name, options)` call, read as the editor
/// reads it (`fresh_core::plugin_schemas::config_field`), for the plugin
/// API's `defineConfig*`: the JSON `{method, name, options, order,
/// current}` in (`order`: the order a map's `value` names its fields in;
/// `current`: the setting's value in the configuration, or null), the JSON
/// value the call answers out; or why the call is refused.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn config_field(ptr: *const u8, len: u32) -> *const u8 {
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let call: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
            let s = |k: &str| call.get(k).and_then(|v| v.as_str()).unwrap_or("");
            let order: Vec<String> = call
                .get("order")
                .and_then(|o| o.as_array())
                .map(|a| {
                    a.iter()
                        .filter_map(|x| x.as_str().map(str::to_string))
                        .collect()
                })
                .unwrap_or_default();
            let options = call.get("options").cloned().unwrap_or_default();
            let field =
                fresh_core::plugin_schemas::config_field(s("method"), s("name"), &options, &order)?;
            let current = call.get("current").filter(|v| !v.is_null());
            serde_json::to_string(&fresh_core::plugin_schemas::config_field_value(
                &field, current,
            ))
            .map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

/// Each of `targets` matched against `query` by the editor's fuzzy matcher
/// (fresh-core `fuzzy`, Quick Open's and the command palette's): the JSON
/// `{query, targets: [text]}` in, the JSON list of each target's score out
/// (null: no match; higher: better).
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn fuzzy_scores(ptr: *const u8, len: u32) -> *const u8 {
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let call: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
            let query = call.get("query").and_then(|q| q.as_str()).unwrap_or("");
            let mut matcher = fresh_core::fuzzy::FuzzyMatcher::new(query);
            let scores: Vec<Option<i32>> = call
                .get("targets")
                .and_then(|t| t.as_array())
                .map(|a| {
                    a.iter()
                        .map(|t| {
                            let found = matcher.match_target(t.as_str().unwrap_or(""));
                            found.matched.then_some(found.score)
                        })
                        .collect()
                })
                .unwrap_or_default();
            serde_json::to_string(&scores).map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

// ---------------------------------------------------------------- operational transform

/// An insertion as [`ot_rebase`] carries it: its length in bytes, and its
/// place in the batch it came in (the caller keeps its text).
#[derive(Clone, Copy)]
struct Inserted {
    len: usize,
    at: u32,
}

impl fresh_core::ot::Inserted for Inserted {
    fn byte_len(&self) -> usize {
        self.len
    }
}

type Shaped = fresh_core::ot::Primitive<Inserted>;

const OT_INS: u32 = 0;
const OT_DEL: u32 = 1;

/// A batch of primitives: `[n u32]` then `n` `[kind, pos, len]` (kind 0 an
/// insertion, `len` its text's bytes; 1 a deletion).
fn read_batch(r: &mut Reader<'_>) -> Result<Vec<Shaped>, String> {
    let mut at = 0u32;
    r.list(|r| {
        let (kind, pos, len) = (r.word()?, r.size()?, r.size()?);
        let prim = match kind {
            OT_INS => Shaped::Ins {
                pos,
                text: Inserted { len, at },
            },
            OT_DEL => Shaped::Del { pos, len },
            k => return Err(format!("no primitive kind {k}")),
        };
        at += 1;
        Ok(prim)
    })
}

/// A batch as [`ot_rebase`] answers it: `[n u32]` then `n` `[kind, pos,
/// x]`, `x` an insertion's place in the batch given (its text is that
/// one's), a deletion's length.
fn write_batch(out: &mut Vec<u32>, batch: &[Shaped]) -> Result<(), String> {
    out.push(word(batch.len())?);
    for p in batch {
        match p {
            Shaped::Ins { pos, text } => out.extend([OT_INS, word(*pos)?, text.at]),
            Shaped::Del { pos, len } => out.extend([OT_DEL, word(*pos)?, word(*len)?]),
        }
    }
    Ok(())
}

/// Edits the server sequenced reaching a replica with edits of its own not
/// yet sequenced, moved as the editor moves them
/// ([`fresh_core::ot::rebase`]), in one call per event: `ours` (a list of
/// batches: those sent, then those not sent), `theirs` (one batch), then
/// `steps` (a list of batches: the replica's undo and redo steps). Each
/// batch as `read_batch` reads it: the transform reads only lengths, so no
/// text crosses. Answers ours moved past theirs, theirs moved past ours (as
/// they apply to the replica's text), and each step moved past those, in
/// that order and shape, each batch as `write_batch` writes it.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn ot_rebase(ptr: *const u8, len: u32) -> *const u32 {
    use fresh_core::ot::{rebase, transform_seqs};
    with(|m| {
        // SAFETY: the caller's contract.
        let b = unsafe { bytes(ptr, len) };
        let moved = (|| {
            let mut r = Reader::new(b, "edits");
            let mut ours = r.list(read_batch)?;
            let theirs = read_batch(&mut r)?;
            let steps = r.list(read_batch)?;
            r.finish()?;
            let theirs = rebase(ours.iter_mut(), theirs);
            let mut out = vec![word(ours.len())?];
            for batch in &ours {
                write_batch(&mut out, batch)?;
            }
            write_batch(&mut out, &theirs)?;
            out.push(word(steps.len())?);
            for step in &steps {
                write_batch(&mut out, &transform_seqs(step, &theirs, false).0)?;
            }
            Ok(out)
        })();
        m.answer(moved)
    })
}

// ---------------------------------------------------------------- editing

/// A JSON call's field `k` as a byte offset into `text`, which it must lie
/// on a character boundary of.
fn offset_in(call: &serde_json::Value, k: &str, text: &str) -> Result<usize, String> {
    let at = call
        .get(k)
        .and_then(|a| a.as_u64())
        .map_or(0, |a| a as usize)
        .min(text.len());
    if text.is_char_boundary(at) {
        Ok(at)
    } else {
        Err(format!("byte {at} is inside a character"))
    }
}

/// Where one of the editor's word motions (fresh-core `word_navigation`)
/// goes from byte `at` of `text`, a window of the buffer around it: the
/// JSON `{motion, text, at}` in, the JSON offset into `text` out. `motion`
/// is `start_left` (Ctrl+Left), `start_right` (Ctrl+Right), `end_right`
/// (word end), `vi_end` (vi's `e`), `word_start` / `word_end` (the word at
/// `at`, as Select Word finds it).
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn word_motion(ptr: *const u8, len: u32) -> *const u8 {
    use fresh_core::word_navigation as w;
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let call: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
            let text = call.get("text").and_then(|t| t.as_str()).unwrap_or("");
            let at = offset_in(&call, "at", text)?;
            let (before, after) = text.split_at(at);
            let to = match call.get("motion").and_then(|x| x.as_str()).unwrap_or("") {
                "start_left" => w::word_start_left_in(before),
                "start_right" => at + w::word_start_right_in(after),
                "end_right" => at + w::word_end_right_in(after),
                "vi_end" => at + w::vi_word_end_in(after),
                "word_start" => w::word_start_in(text, at),
                "word_end" => at + w::word_end_in(after),
                other => return Err(format!("no word motion {other:?}")),
            };
            serde_json::to_string(&to).map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

/// A status-bar element's text as the editor words it (fresh-core
/// `status_text`) from the facts it shows: the JSON `{element, ...}` in,
/// the JSON text out:
/// - `cursor` / `cursor:compact {line, before, line_count}`: the 0-based
///   line, the line's text before the cursor; or `{byte}` where lines are
///   not counted.
/// - `filename {name, modified, read_only}`.
/// - `diagnostics {errors, warnings, infos}`.
/// - `chord {keys}`.
/// - `clock {hour, minute}`.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn status_text(ptr: *const u8, len: u32) -> *const u8 {
    use fresh_core::status_text as st;
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let call: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
            let s = |k: &str| call.get(k).and_then(|v| v.as_str()).unwrap_or("");
            let n = |k: &str| call.get(k).and_then(|v| v.as_u64()).unwrap_or(0) as usize;
            let b = |k: &str| call.get(k).and_then(|v| v.as_bool()).unwrap_or(false);
            let element = s("element");
            let text = match element {
                "cursor" | "cursor:compact" => {
                    let compact = element == "cursor:compact";
                    match call.get("before").and_then(|v| v.as_str()) {
                        Some(before) => {
                            let (line, col) = (n("line") + 1, st::cursor_column(before) + 1);
                            if compact {
                                st::cursor_position_compact(line, col, n("line_count"))
                            } else {
                                st::cursor_position(line, col, n("line_count"))
                            }
                        }
                        None => st::cursor_byte(n("byte"), compact),
                    }
                }
                "filename" => st::filename(s("name"), b("modified"), b("read_only")),
                "diagnostics" => st::diagnostic_counts(n("errors"), n("warnings"), n("infos")),
                "chord" => {
                    let keys: Vec<String> = call
                        .get("keys")
                        .and_then(|k| k.as_array())
                        .map(|a| {
                            a.iter()
                                .filter_map(|x| x.as_str().map(str::to_string))
                                .collect()
                        })
                        .unwrap_or_default();
                    st::chord(&keys)
                }
                "clock" => st::clock(n("hour") as u32, n("minute") as u32),
                other => return Err(format!("no status element {other:?}")),
            };
            serde_json::to_string(&text).map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

/// What the editor's Enter does at byte `at` of `text`, a window of the
/// buffer from a line's start to past the cursor's line: the JSON `{text,
/// at, language, syntax, alone, edit_rules, auto_indent, indent, literal,
/// auto_close, use_tabs, tab_size, line_ending}` in. First, for a cursor
/// `alone` on its line with no selection, the language's `edit_rules`
/// (fresh-core `edit_rules`: Markdown's list continuation, ...); else a line
/// break, indented with `auto_indent` as the editor indents where no
/// tree-sitter grammar decides (fresh-core `indent_heuristic`): by the
/// language's regex rules (its configured `indent` patterns over the
/// built-in ones for its `syntax`) reading no byte in the `literal` ranges
/// (its strings and comments), else by the heuristics for code, or for
/// prose when `language` is none or `text`. The JSON `{from, to, text,
/// caret}` out: the bytes of `text` it replaces, what it puts there, and
/// where the caret goes, all offsets into `text`.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn new_line(ptr: *const u8, len: u32) -> *const u8 {
    use fresh_core::api::{EditRule, EditRuleTrigger};
    use fresh_core::edit_rules::{
        common_prefix_len, BufferEditRules, CompiledEditRule, ConfiguredEditRule, LineContext,
        RuleReach,
    };
    use fresh_core::indent_heuristic::{indent_without_grammar, new_line};
    use fresh_core::indent_rules::{rules_for_syntax_name, user_rules_of, IndentRulesConfig};
    use serde_json::json;
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let call: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
            let s = |k: &str| call.get(k).and_then(|v| v.as_str());
            let n = |k: &str| call.get(k).and_then(|v| v.as_u64()).unwrap_or(0) as usize;
            let b = |k: &str| call.get(k).and_then(|v| v.as_bool()).unwrap_or(false);
            let list = |k: &str| call.get(k).cloned().unwrap_or(json!([]));
            let text = s("text").unwrap_or("");
            let at = offset_in(&call, "at", text)?;
            let (tab_size, use_tabs) = (n("tab_size"), b("use_tabs"));
            let line_ending = s("line_ending").unwrap_or("\n");
            let language = s("language");
            // The cursor's line: from its start to its break.
            let line_start = text[..at].rfind('\n').map_or(0, |i| i + 1);
            let mut line_end = text[at..].find('\n').map_or(text.len(), |i| at + i);
            if text[..line_end].ends_with('\r') {
                line_end -= 1;
            }
            // A cursor between a CRLF's `\r` and `\n` is not on the line's text.
            if b("alone") && line_end >= at {
                let rules: Vec<EditRule> =
                    serde_json::from_value(list("edit_rules")).map_err(|e| e.to_string())?;
                // A rule that doesn't compile is skipped, as the editor skips it.
                let compiled: Vec<CompiledEditRule> = rules
                    .into_iter()
                    .filter_map(|r| ConfiguredEditRule::new(r).ok())
                    .map(|r| r.compiled().clone())
                    .collect();
                let unit = fresh_core::line_edit::indent_unit(use_tabs, tab_size);
                let (before, after) = (&text[line_start..at], &text[at..line_end]);
                let ctx = LineContext {
                    before,
                    after,
                    indent_unit: &unit,
                    tab_width: tab_size,
                    line_ending,
                };
                let set = BufferEditRules {
                    language: language.unwrap_or(""),
                    configured: &compiled,
                    registry: None,
                };
                if let Some(edit) =
                    set.apply_within(EditRuleTrigger::Newline, &ctx, RuleReach::Line)
                {
                    let keep = common_prefix_len(before, &edit.before);
                    let put = &edit.before[keep..];
                    let (to, tail) = if edit.after != after {
                        (line_end, edit.after.as_str())
                    } else {
                        (at, "")
                    };
                    let from = line_start + keep;
                    return serde_json::to_string(&json!({
                        "from": from,
                        "to": to,
                        "text": format!("{put}{tail}"),
                        "caret": from + put.len(),
                    }))
                    .map_err(|e| e.to_string());
                }
            }
            let bytes = text.as_bytes().to_vec();
            let indent = if b("auto_indent") {
                let own: Option<IndentRulesConfig> = call
                    .get("indent")
                    .filter(|v| !v.is_null())
                    .map(|v| serde_json::from_value(v.clone()))
                    .transpose()
                    .map_err(|e| e.to_string())?;
                let rules = match (language, own) {
                    (Some(id), Some(own)) if !own.is_empty() => {
                        Some(std::sync::Arc::new(user_rules_of(id, &own)))
                    }
                    _ => s("syntax").and_then(rules_for_syntax_name),
                };
                let literal: Vec<[usize; 2]> =
                    serde_json::from_value(list("literal")).map_err(|e| e.to_string())?;
                let code = language.is_some_and(|l| l != "text");
                Some(indent_without_grammar(
                    &bytes,
                    at,
                    tab_size,
                    rules.as_deref(),
                    code,
                    |p| !literal.iter().any(|r| r[0] <= p && p < r[1]),
                ))
            } else {
                None
            };
            let nl = new_line(
                &bytes,
                at,
                line_ending,
                indent,
                use_tabs,
                tab_size,
                b("auto_close"),
            );
            serde_json::to_string(&json!({
                "from": at,
                "to": at,
                "text": nl.text,
                "caret": at + nl.caret,
            }))
            .map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

/// One of the editor's line commands' decisions (fresh-core `line_edit`,
/// `smart_home`), the JSON `{op, ...}` in, its JSON answer out:
/// - `smart_home {row, row_len, first, cursor}`: Home on a row whose text
///   (from its start) is `row`: `{at}` (an offset into it) or
///   `{previous_row: true}`.
/// - `indentation {use_tabs, tab_size, width}`: `{unit, text}`: one level,
///   and an indentation `width` columns wide.
/// - `dedent {head, tab_size}`: the bytes a dedent takes from a line that
///   starts with `head`.
/// - `backspace {prefix, tab_size, before, after}`: the bytes Backspace
///   takes back from a cursor with `prefix` before it on its line (one
///   indentation level), or null; `pair`: whether the characters either
///   side (`before`, `after`, null at an edge) are an auto-closed pair.
/// - `toggle_comment {prefix, heads}`: `{uncomment, patches, prefix}`.
/// - `sort_lines {text, line_ending}`: the sorted text, or null.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn line_edit(ptr: *const u8, len: u32) -> *const u8 {
    use fresh_core::line_edit as l;
    use serde_json::json;
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let call: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
            let s = |k: &str| call.get(k).and_then(|v| v.as_str()).unwrap_or("");
            let n = |k: &str| call.get(k).and_then(|v| v.as_u64()).unwrap_or(0) as usize;
            let b = |k: &str| call.get(k).and_then(|v| v.as_bool()).unwrap_or(false);
            // A single character's byte, as the pair checks read it.
            let byte = |k: &str| {
                call.get(k)
                    .and_then(|v| v.as_str())
                    .and_then(|t| t.bytes().next())
            };
            let answer = match s("op") {
                "smart_home" => {
                    use fresh_core::smart_home::{smart_home_on_row, SmartHomeTarget};
                    match smart_home_on_row(s("row"), n("row_len"), b("first"), n("cursor")) {
                        SmartHomeTarget::At(at) => json!({ "at": at }),
                        SmartHomeTarget::PreviousVisualRowStart => json!({ "previous_row": true }),
                    }
                }
                "indentation" => json!({
                    "unit": l::indent_unit(b("use_tabs"), n("tab_size")),
                    "text": l::indent_to_string(n("width"), b("use_tabs"), n("tab_size")),
                }),
                "dedent" => json!(l::dedent_len(s("head").as_bytes(), n("tab_size"))),
                "backspace" => json!({
                    "dedent": l::backspace_dedent_len(s("prefix").as_bytes(), n("tab_size")),
                    "pair": l::is_auto_pair(byte("before"), byte("after")),
                }),
                "toggle_comment" => {
                    let prefix = l::comment_prefix(s("prefix"));
                    let heads: Vec<&str> = call
                        .get("heads")
                        .and_then(|h| h.as_array())
                        .map(|a| a.iter().map(|h| h.as_str().unwrap_or("")).collect())
                        .unwrap_or_default();
                    let heads: Vec<&[u8]> = heads.iter().map(|h| h.as_bytes()).collect();
                    let toggle = l::toggle_comment(&prefix, &heads);
                    json!({ "uncomment": toggle.uncomment, "patches": toggle.patches, "prefix": prefix })
                }
                "sort_lines" => json!(l::sort_lines(s("text"), s("line_ending"))),
                other => return Err(format!("no line edit {other:?}")),
            };
            serde_json::to_string(&answer).map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

/// The word under a cursor at byte `at` of `text` as the editor's
/// occurrence highlight takes it (fresh-core `word_navigation::word_around`):
/// the JSON `{text, at}` in, the JSON `[start, end]` of it in `text` out,
/// or null when the cursor is on no word.
///
/// # Safety
/// `ptr` points to `len` readable bytes.
#[no_mangle]
pub unsafe extern "C" fn word_at(ptr: *const u8, len: u32) -> *const u8 {
    with(|m| {
        // SAFETY: the caller's contract.
        let out = unsafe { text(ptr, len) }.and_then(|json| {
            let call: serde_json::Value = serde_json::from_str(json).map_err(|e| e.to_string())?;
            let text = call.get("text").and_then(|t| t.as_str()).unwrap_or("");
            let at = offset_in(&call, "at", text)?;
            let (before, after) = text.split_at(at);
            let word = fresh_core::word_navigation::word_around(before, after)
                .map(|(back, on)| [at - back, at + on]);
            serde_json::to_string(&word).map_err(|e| e.to_string())
        });
        converted(m, out)
    })
}

#[cfg(test)]
mod tests;
