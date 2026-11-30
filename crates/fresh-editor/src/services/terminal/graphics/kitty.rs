//! One terminal's kitty graphics: the program's images and placements, and
//! the protocol's replies.

use super::command::{load_payload, Command, Payload, Result};
use super::host::{GraphicsBackend, GraphicsHost};
use super::image::{Fit, ImageData, ImageDraw};
use super::placeholder::PlaceholderCell;
use std::collections::{HashMap, HashSet};
use std::sync::Arc;

/// Largest base64 payload one transmission may accumulate (chunks included).
/// Generous enough for a raw 4K RGBA frame (~44 MiB encoded).
const MAX_TRANSMISSION_BYTES: usize = 128 << 20;
/// Image data one terminal keeps. Past it, images nothing shows are dropped
/// first, oldest first (kitty's own default quota is 320 MB).
const MAX_STORED_BYTES: usize = 320 << 20;
/// The tallest or widest placement, in cells.
const MAX_PLACEMENT_CELLS: u32 = 1000;

/// The source rectangle a command names, defaulting to the whole image.
fn source_rect(cmd: &Command, image: &ImageData) -> [u32; 4] {
    let x = cmd.x.min(image.width);
    let y = cmd.y.min(image.height);
    let w = if cmd.w == 0 {
        image.width - x
    } else {
        cmd.w.min(image.width - x)
    };
    let h = if cmd.h == 0 {
        image.height - y
    } else {
        cmd.h.min(image.height - y)
    };
    [x, y, w, h]
}

/// What [`KittyGraphics::handle`] needs to know about the terminal's grid.
pub(crate) trait GridView {
    /// Cursor (column, row) on screen.
    fn cursor(&self) -> (u16, u16);
    /// Whether the alternate screen is showing.
    fn alt_screen(&self) -> bool;
    /// The top-left cell of each placement marked on the screen (not
    /// scrolled back), found from any of its cells still marked.
    fn origins(&self) -> HashMap<u32, (i32, i32)>;
}

/// A placement to anchor in the grid at the cursor: mark its cells and move
/// the cursor past it.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct Place {
    pub placement: u32,
    pub cols: u16,
    pub rows: u16,
    pub move_cursor: bool,
    /// The id of the placement this one replaces (the program placed the
    /// same `i`, `p` again), if it was the same size on the same screen: it
    /// is kept when the new one lands exactly where it was.
    pub previous: Option<u32>,
}

/// What a handled command asks of the terminal.
#[derive(Debug, Default, PartialEq, Eq)]
pub(crate) struct Outcome {
    /// Reply to write back to the program.
    pub reply: Option<String>,
    pub place: Option<Place>,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Kind {
    /// Drawn where its markers are in the grid; made on the alternate screen
    /// or not.
    Anchored { alt_screen: bool },
    /// `U=1`: drawn wherever the program writes its placeholder cells.
    Virtual,
    /// `P`/`Q`: drawn `h` columns and `v` rows from another placement.
    Relative {
        parent_image: u32,
        parent_p: u32,
        h: i32,
        v: i32,
    },
}

#[derive(Debug)]
struct Placement {
    image: Arc<ImageData>,
    /// The program's id for the image.
    image_id: u32,
    /// The program's id for the placement; 0 when it gave none.
    program_p: u32,
    cols: u16,
    rows: u16,
    src: [u32; 4],
    offset: (u32, u32),
    z: i32,
    fit: Fit,
    kind: Kind,
    /// The cell size in pixels its footprint was worked out with.
    cell: (u16, u16),
}

#[derive(Debug)]
struct Stored {
    data: Arc<ImageData>,
    /// Transmission order, for evicting the oldest.
    seq: u64,
    /// Fresh assigned the id (the program gave none, or only a number).
    assigned: bool,
}

#[derive(Debug)]
struct Pending {
    cmd: Command,
    data: Payload,
    too_big: bool,
}

/// One terminal's kitty graphics: the program's images and placements.
#[derive(Debug, Default)]
pub(crate) struct KittyGraphics {
    host: GraphicsHost,
    /// The program's images, by the id it knows them by.
    images: HashMap<u32, Stored>,
    /// Image number (`I`) → the newest image id carrying it.
    numbers: HashMap<u32, u32>,
    /// Live placements, by the id their markers carry.
    placements: HashMap<u32, Placement>,
    /// A chunked transmission in progress.
    pending: Option<Pending>,
    next_assigned_id: u32,
    next_placement: u32,
    next_seq: u64,
    stored_bytes: usize,
    /// The program runs on another machine (SSH, a container): file and
    /// shared-memory transfers name things that aren't this machine's.
    remote: bool,
}

/// Ids for images transmitted without one start here.
const ASSIGNED_ID_BASE: u32 = 0x7F00_0000;
/// Placements one terminal keeps; past it the oldest go.
const MAX_PLACEMENTS: usize = 4096;
/// How deep relative placements may nest.
const MAX_RELATIVE_DEPTH: usize = 8;

impl KittyGraphics {
    pub(crate) fn set_host(&mut self, host: GraphicsHost) {
        self.host = host;
    }

    pub(crate) fn host(&self) -> &GraphicsHost {
        &self.host
    }

    /// Whether the program runs on another machine; see the field.
    pub(crate) fn set_remote(&mut self, remote: bool) {
        self.remote = remote;
    }

    /// The images the program holds, in the order it sent them.
    pub(crate) fn held_images(&self) -> Vec<Arc<ImageData>> {
        let mut held: Vec<&Stored> = self.images.values().collect();
        held.sort_by_key(|stored| stored.seq);
        held.into_iter()
            .map(|stored| Arc::clone(&stored.data))
            .collect()
    }

    /// Whether anything could be on screen.
    pub(crate) fn has_placements(&self) -> bool {
        !self.placements.is_empty()
    }

    /// Whether placement `pid` (an id the grid's markers carry) is held.
    pub(crate) fn has_placement(&self, pid: u32) -> bool {
        self.placements.contains_key(&pid)
    }

    /// Handle one command (what followed `ESC _ G`).
    pub(crate) fn handle(&mut self, raw: &[u8], grid: &dyn GridView) -> Outcome {
        if !self.host.accepts_images() {
            // Stay silent, so a program's support query goes unanswered and
            // it falls back to text.
            return Outcome::default();
        }
        let (cmd, payload) = Command::parse(raw);

        if let Some(pending) = self.pending.as_mut() {
            if continues_upload(&cmd) {
                if pending.data.len() + payload.len() > MAX_TRANSMISSION_BYTES {
                    pending.too_big = true;
                    pending.data = Payload::default();
                } else if !pending.too_big {
                    pending.data.push(payload);
                }
                if cmd.more {
                    return Outcome::default();
                }
                let Some(Pending {
                    cmd: mut first,
                    data,
                    too_big,
                }) = self.pending.take()
                else {
                    return Outcome::default();
                };
                // The last chunk's `q` decides the reply's suppression.
                if cmd.q != 0 {
                    first.q = cmd.q;
                }
                if too_big {
                    return reply(&first, Err("EFBIG:image data too large".into()));
                }
                return self.complete(first, data, grid);
            }
            // Anything else aborts the upload, but a feature query, which
            // transmits nothing, leaves it be (as in kitty).
            if cmd.feature.is_none() {
                self.pending = None;
            }
        }

        if cmd.i != 0 && cmd.number != 0 {
            return reply(&cmd, Err("EINVAL:both i and I specified".into()));
        }
        match cmd.action.unwrap_or(b't') {
            b't' | b'T' | b'q' => {
                if cmd.more {
                    if cmd.action == Some(b'q') {
                        return reply(&cmd, Err("EINVAL:chunked query".into()));
                    }
                    let too_big = payload.len() > MAX_TRANSMISSION_BYTES;
                    let data = if too_big {
                        Payload::default()
                    } else {
                        Payload::whole(&cmd, payload)
                    };
                    self.pending = Some(Pending { cmd, data, too_big });
                    return Outcome::default();
                }
                let data = Payload::whole(&cmd, payload);
                self.complete(cmd, data, grid)
            }
            b'p' => {
                let result = self.put(&cmd, grid);
                reply_with(&cmd, result)
            }
            b'd' => {
                self.delete(&cmd, grid);
                Outcome::default()
            }
            // Animation (`f`, `a`, `c`) is not supported.
            _ => reply(&cmd, Err("EINVAL:unsupported action".into())),
        }
    }

    /// A command too long to keep (`head` is its start): it aborts any
    /// upload in progress and is answered `EFBIG`.
    pub(crate) fn too_large(&mut self, head: &[u8]) -> Option<String> {
        if !self.host.accepts_images() {
            return None;
        }
        let (cmd, _) = Command::parse(head);
        if continues_upload(&cmd) {
            if let Some(pending) = self.pending.as_mut() {
                // A chunk of the upload in progress: the upload fails, and is
                // answered (for the image it is of) when its last chunk is in.
                pending.too_big = true;
                pending.data = Payload::default();
                if cmd.more {
                    return None;
                }
                let mut first = self.pending.take()?.cmd;
                if cmd.q != 0 {
                    first.q = cmd.q;
                }
                return reply(&first, Err("EFBIG:image data too large".into())).reply;
            }
        }
        self.pending = None;
        reply(
            &cmd,
            Err("EFBIG:command too large; send it in chunks".into()),
        )
        .reply
    }

    /// A transmission (or query) whose data has fully arrived.
    fn complete(&mut self, mut cmd: Command, data: Payload, grid: &dyn GridView) -> Outcome {
        if cmd.action == Some(b'q') {
            if !self.host.advertises_images() {
                // Unanswered, the program takes it there is no image support
                // and draws with text.
                return Outcome::default();
            }
            if let Some(feature) = cmd.feature {
                return feature_reply(&cmd, feature);
            }
            return reply(&cmd, load_payload(&cmd, data, !self.remote).map(|_| ()));
        }
        let image = match load_payload(&cmd, data, !self.remote) {
            Ok(image) => Arc::new(image),
            Err(e) => return reply(&cmd, Err(e)),
        };
        if self.host.backend() == GraphicsBackend::Kitty {
            image.compress_in_background();
        }

        // The id the program will know this image by.
        let assigned = cmd.i == 0;
        let id = if assigned { self.assign_id() } else { cmd.i };
        if cmd.number != 0 {
            self.numbers.insert(cmd.number, id);
            cmd.i = id; // reported back with the number
        }
        // Same id again replaces the image, and its placements go with it.
        self.remove_image(id);
        self.make_room(image.footprint());
        self.stored_bytes += image.footprint();
        let seq = self.next_seq;
        self.next_seq += 1;
        self.images.insert(
            id,
            Stored {
                data: image,
                seq,
                assigned: assigned && cmd.number == 0,
            },
        );

        if cmd.action == Some(b'T') {
            let result = self.put_image(id, &cmd, grid);
            return reply_with(&cmd, result);
        }
        reply(&cmd, Ok(()))
    }

    fn assign_id(&mut self) -> u32 {
        loop {
            let id = ASSIGNED_ID_BASE.wrapping_add(self.next_assigned_id);
            self.next_assigned_id = self.next_assigned_id.wrapping_add(1);
            if id != 0 && !self.images.contains_key(&id) {
                return id;
            }
        }
    }

    /// Keep the stored images' footprint (data and the pixels it decodes to)
    /// under [`MAX_STORED_BYTES`] with `incoming` more:
    /// drop images nothing shows, oldest first, then the oldest shown ones.
    fn make_room(&mut self, incoming: usize) {
        while self.stored_bytes + incoming > MAX_STORED_BYTES && !self.images.is_empty() {
            let placed: HashSet<u32> = self.placements.values().map(|p| p.image_id).collect();
            let victim = self
                .images
                .iter()
                .filter(|(id, _)| !placed.contains(id))
                .min_by_key(|(_, s)| s.seq)
                .or_else(|| self.images.iter().min_by_key(|(_, s)| s.seq))
                .map(|(id, _)| *id);
            match victim {
                Some(id) => self.remove_image(id),
                None => break,
            }
        }
    }

    /// Forget image `id` and every placement of it.
    fn remove_image(&mut self, id: u32) {
        if let Some(stored) = self.images.remove(&id) {
            self.stored_bytes -= stored.data.footprint();
            self.numbers.retain(|_, v| *v != id);
        }
        self.remove_placements(|p| p.image_id == id);
    }

    /// Remove the placements `which` selects, and the relative placements
    /// hanging off them.
    fn remove_placements(&mut self, which: impl Fn(&Placement) -> bool) -> HashSet<u32> {
        let mut gone_images = HashSet::new();
        self.placements.retain(|_, p| {
            let keep = !which(p);
            if !keep {
                gone_images.insert(p.image_id);
            }
            keep
        });
        // Orphaned relative placements go with their parents.
        loop {
            let parents: HashSet<(u32, u32)> = self
                .placements
                .values()
                .map(|p| (p.image_id, p.program_p))
                .collect();
            let before = self.placements.len();
            self.placements.retain(|_, p| match p.kind {
                Kind::Relative {
                    parent_image,
                    parent_p,
                    ..
                } => {
                    let found = if parent_p == 0 {
                        parents.iter().any(|(i, _)| *i == parent_image)
                    } else {
                        parents.contains(&(parent_image, parent_p))
                    };
                    if !found {
                        gone_images.insert(p.image_id);
                    }
                    found
                }
                _ => true,
            });
            if self.placements.len() == before {
                break;
            }
        }
        gone_images
    }

    /// Free images among `ids` that nothing shows any more; with `all`, every
    /// such image, else only those the program can't name (it gave no id).
    fn free_unplaced(&mut self, ids: &HashSet<u32>, all: bool) {
        let placed: HashSet<u32> = self.placements.values().map(|p| p.image_id).collect();
        let doomed: Vec<u32> = ids
            .iter()
            .copied()
            .filter(|id| !placed.contains(id))
            .filter(|id| all || self.images.get(id).is_some_and(|s| s.assigned))
            .collect();
        for id in doomed {
            self.remove_image(id);
        }
    }

    /// `a=p`: show an image transmitted earlier.
    fn put(&mut self, cmd: &Command, grid: &dyn GridView) -> Result<Option<Place>> {
        let id = if cmd.i != 0 {
            cmd.i
        } else if cmd.number != 0 {
            *self
                .numbers
                .get(&cmd.number)
                .ok_or_else(|| "ENOENT:no image with this number".to_string())?
        } else {
            return Err("EINVAL:no image id".into());
        };
        self.put_image(id, cmd, grid)
    }

    fn put_image(&mut self, id: u32, cmd: &Command, grid: &dyn GridView) -> Result<Option<Place>> {
        let image = self
            .images
            .get(&id)
            .map(|s| s.data.clone())
            .ok_or_else(|| "ENOENT:no such image".to_string())?;
        let src = source_rect(cmd, &image);
        let (cols, rows) = self.footprint(src, cmd);

        let kind = if cmd.parent_image != 0 {
            if cmd.unicode {
                return Err("EINVAL:a virtual placement cannot be relative".into());
            }
            self.check_parent_chain(id, cmd)?;
            Kind::Relative {
                parent_image: cmd.parent_image,
                parent_p: cmd.parent_p,
                h: cmd.h_offset,
                v: cmd.v_offset,
            }
        } else if cmd.unicode {
            Kind::Virtual
        } else {
            Kind::Anchored {
                alt_screen: grid.alt_screen(),
            }
        };

        let mut previous = None;
        if cmd.p != 0 {
            // A program's placement id names one placement: placing it again
            // moves it.
            previous = self
                .placements
                .iter()
                .find(|(_, p)| p.image_id == id && p.program_p == cmd.p)
                .filter(|(_, p)| p.kind == kind && (p.cols, p.rows) == (cols, rows))
                .map(|(&pid, _)| pid);
            self.remove_placements(|p| p.image_id == id && p.program_p == cmd.p);
        }
        if self.placements.len() >= MAX_PLACEMENTS {
            // The oldest go first (placement ids count up).
            if let Some(&oldest) = self.placements.keys().min() {
                if let Some(old) = self.placements.remove(&oldest) {
                    let mut gone: HashSet<u32> = [old.image_id].into();
                    gone.extend(self.remove_placements(|_| false));
                    self.free_unplaced(&gone, false);
                }
            }
        }
        let pid = self.alloc_placement();
        self.placements.insert(
            pid,
            Placement {
                image,
                image_id: id,
                program_p: cmd.p,
                cols,
                rows,
                src,
                offset: (cmd.x_offset, cmd.y_offset),
                z: cmd.z,
                fit: if kind == Kind::Virtual {
                    Fit::Contain
                } else {
                    Fit::of(cmd.c, cmd.r)
                },
                kind,
                cell: self.host.layout_cell_size(),
            },
        );
        Ok(match kind {
            Kind::Anchored { .. } => Some(Place {
                placement: pid,
                cols,
                rows,
                move_cursor: !cmd.no_cursor_move,
                previous,
            }),
            _ => None,
        })
    }

    /// A relative placement's parent must exist, must not lead back to the
    /// placement itself, and the chain must not nest past
    /// [`MAX_RELATIVE_DEPTH`].
    fn check_parent_chain(&self, id: u32, cmd: &Command) -> Result<()> {
        let find = |image: u32, p: u32| {
            self.placements
                .values()
                .find(|q| q.image_id == image && (p == 0 || q.program_p == p))
        };
        let (mut image, mut p) = (cmd.parent_image, cmd.parent_p);
        for depth in 0..=MAX_RELATIVE_DEPTH {
            if image == id && (p == 0 || p == cmd.p) {
                return Err("ECYCLE:the placement would be its own ancestor".into());
            }
            let Some(parent) = find(image, p) else {
                if depth == 0 {
                    return Err("ENOPARENT:no such parent placement".into());
                }
                // An ancestor that is gone: the chain ends there.
                return Ok(());
            };
            match parent.kind {
                Kind::Relative {
                    parent_image,
                    parent_p,
                    ..
                } => (image, p) = (parent_image, parent_p),
                _ => return Ok(()),
            }
        }
        Err("ETOODEEP:relative placements nest too deep".into())
    }

    /// The cells a placement covers: as given, or from the source size and
    /// the cell size, one side following the other's aspect ratio.
    fn footprint(&self, src: [u32; 4], cmd: &Command) -> (u16, u16) {
        let (cw, ch) = self.host.layout_cell_size();
        let (cw, ch) = (f64::from(cw), f64::from(ch));
        let (w, h) = (f64::from(src[2].max(1)), f64::from(src[3].max(1)));
        let (cols, rows) = match (cmd.c, cmd.r) {
            (0, 0) => (
                ((w + f64::from(cmd.x_offset)) / cw).ceil(),
                ((h + f64::from(cmd.y_offset)) / ch).ceil(),
            ),
            (c, 0) => {
                let c = f64::from(c);
                (c, ((c * cw * h / w + f64::from(cmd.y_offset)) / ch).ceil())
            }
            (0, r) => {
                let r = f64::from(r);
                (((r * ch * w / h + f64::from(cmd.x_offset)) / cw).ceil(), r)
            }
            (c, r) => (f64::from(c), f64::from(r)),
        };
        let clamp = |v: f64| (v as u32).clamp(1, MAX_PLACEMENT_CELLS) as u16;
        (clamp(cols), clamp(rows))
    }

    /// The grid marked placement `from` as `to` (see `anchor::anchor`).
    pub(crate) fn rename_placement(&mut self, from: u32, to: u32) {
        if from != to && !self.placements.contains_key(&to) {
            if let Some(placement) = self.placements.remove(&from) {
                self.placements.insert(to, placement);
            }
        }
    }

    fn alloc_placement(&mut self) -> u32 {
        loop {
            self.next_placement = self.next_placement.wrapping_add(1);
            let p = self.next_placement;
            if p != 0 && !self.placements.contains_key(&p) {
                return p;
            }
        }
    }

    /// `a=d`: lower case removes placements, upper case also frees the
    /// images left unshown. Positional deletions go by the markers on screen
    /// and, as the protocol says, never touch virtual placements.
    fn delete(&mut self, cmd: &Command, grid: &dyn GridView) {
        let which = cmd.delete.unwrap_or(b'a');
        let free = which.is_ascii_uppercase();
        let (x, y) = (
            cmd.x.saturating_sub(1).min(u32::from(u16::MAX)) as u16,
            cmd.y.saturating_sub(1).min(u32::from(u16::MAX)) as u16,
        );
        let by_ids = |this: &mut Self, ids: Vec<u32>, p: u32| {
            let ids: HashSet<u32> = ids.into_iter().collect();
            let gone = this.remove_placements(|pl| {
                ids.contains(&pl.image_id) && (p == 0 || pl.program_p == p)
            });
            if free {
                // Upper case frees the data even of an image the program
                // named: it asked for the image to go.
                this.free_unplaced(&gone.union(&ids).copied().collect(), true);
            } else {
                this.free_unplaced(&gone, false);
            }
        };
        let marked = match which.to_ascii_lowercase() {
            b'i' => return by_ids(self, vec![cmd.i], cmd.p),
            b'n' => {
                if let Some(&id) = self.numbers.get(&cmd.number) {
                    by_ids(self, vec![id], cmd.p);
                }
                return;
            }
            b'r' => {
                let (lo, hi) = (cmd.x, cmd.y);
                let ids = self
                    .images
                    .keys()
                    .copied()
                    .filter(|id| (lo..=hi).contains(id))
                    .collect();
                return by_ids(self, ids, 0);
            }
            b'z' => {
                let z = cmd.z;
                let gone = self.remove_placements(|p| p.kind != Kind::Virtual && p.z == z);
                self.free_unplaced(&gone, free);
                return;
            }
            b'a' | b'c' | b'p' | b'q' | b'x' | b'y' => {
                // Where each placement is on screen, relative ones included:
                // kitty deletes those whose rectangle holds the cell, column
                // or row, even where its cells were written over.
                let (cx, cy) = grid.cursor();
                let (cx, cy) = (i32::from(cx), i32::from(cy));
                let (x, y) = (i32::from(x), i32::from(y));
                let z = cmd.z;
                let key = which.to_ascii_lowercase();
                self.draws(&grid.origins(), &[])
                    .into_iter()
                    .filter(|d| !d.placeholder)
                    .filter(|d| {
                        let (left, top) = d.at;
                        let cols = left..left + i32::from(d.grid.0);
                        let rows = top..top + i32::from(d.grid.1);
                        match key {
                            b'a' => true,
                            b'c' => cols.contains(&cx) && rows.contains(&cy),
                            b'p' => cols.contains(&x) && rows.contains(&y),
                            b'q' => cols.contains(&x) && rows.contains(&y) && d.z == z,
                            b'x' => cols.contains(&x),
                            _ => rows.contains(&y),
                        }
                    })
                    .map(|d| d.placement)
                    .collect::<HashSet<u32>>()
            }
            // Animation frames (`f`) and anything unknown.
            _ => return,
        };
        let all_visible = which.eq_ignore_ascii_case(&b'a');
        let mut gone = HashSet::new();
        let pids: Vec<u32> = self.placements.keys().copied().collect();
        for pid in pids {
            let Some(p) = self.placements.get(&pid) else {
                continue;
            };
            let hit = match p.kind {
                Kind::Anchored { .. } => marked.contains(&pid),
                // "Everything visible" takes them wherever their parent is.
                Kind::Relative { .. } => all_visible || marked.contains(&pid),
                Kind::Virtual => false,
            };
            if hit {
                if let Some(p) = self.placements.remove(&pid) {
                    gone.insert(p.image_id);
                }
            }
        }
        // Relative placements whose parent just went go too.
        gone.extend(self.remove_placements(|_| false));
        self.free_unplaced(&gone, free);
    }

    /// The program left the alternate screen: what it placed there is gone,
    /// as in kitty, which keeps each screen's images apart.
    pub(crate) fn forget_alt_screen(&mut self) {
        let gone = self.remove_placements(|p| p.kind == Kind::Anchored { alt_screen: true });
        self.free_unplaced(&gone, false);
    }

    /// Keep only the anchored placements whose markers are among `alive` (a
    /// scan of the whole grid found them); the rest scrolled out of the
    /// scrollback or were cleared.
    pub(crate) fn retain_anchored(&mut self, alive: &HashSet<u32>, alt_screen: bool) {
        let dead: Vec<u32> = self
            .placements
            .iter()
            .filter(|(pid, p)| {
                matches!(p.kind, Kind::Anchored { alt_screen: a } if a == alt_screen)
                    && !alive.contains(pid)
            })
            .map(|(pid, _)| *pid)
            .collect();
        if dead.is_empty() {
            return;
        }
        let mut gone = HashSet::new();
        for pid in dead {
            if let Some(p) = self.placements.remove(&pid) {
                gone.insert(p.image_id);
            }
        }
        gone.extend(self.remove_placements(|_| false));
        self.free_unplaced(&gone, false);
    }

    /// What to draw this frame: each anchored placement at the screen
    /// position its markers put it (`origins`: placement → top-left cell),
    /// the relative ones next to their parents, and the program's own
    /// placeholder cells (`placeholders`, in reading order) as pieces of
    /// their virtual placements. Sorted by z, bottom first.
    pub(crate) fn draws(
        &self,
        origins: &HashMap<u32, (i32, i32)>,
        placeholders: &[PlaceholderCell],
    ) -> Vec<ImageDraw> {
        let mut draws = Vec::new();
        // Where each placement's top-left is, for relative placements.
        let mut at: HashMap<u32, (i32, i32)> = HashMap::new();
        for (&pid, &origin) in origins {
            let Some(p) = self.placements.get(&pid) else {
                continue;
            };
            if !matches!(p.kind, Kind::Anchored { .. }) {
                continue;
            }
            at.insert(pid, origin);
            draws.push(self.draw_of(pid, p, origin));
        }

        for piece in self.placeholder_pieces(placeholders) {
            at.entry(piece.placement)
                .and_modify(|o| *o = (o.0.min(piece.origin.0), o.1.min(piece.origin.1)))
                .or_insert(piece.origin);
            draws.push(piece.draw);
        }

        // Relative placements, a generation at a time.
        for _ in 0..MAX_RELATIVE_DEPTH {
            let mut added = false;
            for (&pid, p) in &self.placements {
                let Kind::Relative {
                    parent_image,
                    parent_p,
                    h,
                    v,
                } = p.kind
                else {
                    continue;
                };
                if at.contains_key(&pid) {
                    continue;
                }
                let parent = self.placements.iter().find(|(id, q)| {
                    **id != pid
                        && q.image_id == parent_image
                        && (parent_p == 0 || q.program_p == parent_p)
                        && at.contains_key(id)
                });
                if let Some((parent_pid, _)) = parent {
                    let (px, py) = at[parent_pid];
                    let origin = (px.saturating_add(h), py.saturating_add(v));
                    at.insert(pid, origin);
                    draws.push(self.draw_of(pid, p, origin));
                    added = true;
                }
            }
            if !added {
                break;
            }
        }
        draws.sort_by_key(|d| d.z);
        draws
    }

    fn draw_of(&self, pid: u32, p: &Placement, origin: (i32, i32)) -> ImageDraw {
        ImageDraw {
            image: p.image.clone(),
            placement: pid,
            grid: (p.cols, p.rows),
            src: p.src,
            part: [0, 0, p.cols, p.rows],
            at: origin,
            z: p.z,
            offset: p.offset,
            fit: p.fit,
            placeholder: false,
            laid_out_cell: p.cell,
        }
    }

    /// The program's placeholder cells as rectangles of their virtual
    /// placements, with the diacritics it left out inferred from the cell to
    /// the left as the protocol says.
    fn placeholder_pieces(&self, cells: &[PlaceholderCell]) -> Vec<PlaceholderPiece> {
        // (screen row, screen col, placement id, grid row, grid col)
        let mut resolved: Vec<(u16, u16, u32, u16, u16)> = Vec::new();
        let mut prev: Option<(PlaceholderCell, u16, u16, u16)> = None; // cell, row, col, msb
        for cell in cells {
            let left = prev.filter(|(l, ..)| {
                l.row == cell.row
                    && l.col + 1 == cell.col
                    && l.image == cell.image
                    && l.placement == cell.placement
            });
            let (row, col, msb) = match (cell.marks, left) {
                ([None, None, None], Some((_, lr, lc, lm))) => (lr, lc + 1, lm),
                ([Some(r), None, None], Some((_, lr, lc, lm))) if lr == r => (r, lc + 1, lm),
                ([Some(r), Some(c), None], Some((_, lr, lc, lm))) if lr == r && lc + 1 == c => {
                    (r, c, lm)
                }
                ([r, c, m], _) => (r.unwrap_or(0), c.unwrap_or(0), m.unwrap_or(0)),
            };
            prev = Some((*cell, row, col, msb));
            let image_id = cell.image | (u32::from(msb) << 24);
            let found = self.placements.iter().find(|(_, p)| {
                p.kind == Kind::Virtual
                    && p.image_id == image_id
                    && (cell.placement == 0 || p.program_p == cell.placement)
            });
            if let Some((&pid, p)) = found {
                if row < p.rows && col < p.cols {
                    resolved.push((cell.row, cell.col, pid, row, col));
                }
            }
        }

        // Horizontal runs: consecutive screen columns showing consecutive
        // grid columns of one placement's row.
        let mut runs: Vec<(u16, u16, u32, u16, u16, u16)> = Vec::new(); // srow, scol, pid, grow, gcol, len
        for (srow, scol, pid, grow, gcol) in resolved {
            if let Some(last) = runs.last_mut() {
                if last.0 == srow
                    && last.1 + last.5 == scol
                    && last.2 == pid
                    && last.3 == grow
                    && last.4 + last.5 == gcol
                {
                    last.5 += 1;
                    continue;
                }
            }
            runs.push((srow, scol, pid, grow, gcol, 1));
        }
        // Stack runs that continue each other downwards into rectangles.
        let mut rects: Vec<(u16, u16, u32, u16, u16, u16, u16)> = Vec::new(); // + height
        for run in runs {
            let (srow, scol, pid, grow, gcol, len) = run;
            if let Some(rect) = rects.iter_mut().find(|r| {
                r.0 + r.6 == srow
                    && r.1 == scol
                    && r.2 == pid
                    && r.3 + r.6 == grow
                    && r.4 == gcol
                    && r.5 == len
            }) {
                rect.6 += 1;
            } else {
                rects.push((srow, scol, pid, grow, gcol, len, 1));
            }
        }
        rects
            .into_iter()
            .filter_map(|(srow, scol, pid, grow, gcol, len, height)| {
                let p = self.placements.get(&pid)?;
                let mut draw = self.draw_of(pid, p, (i32::from(scol), i32::from(srow)));
                draw.part = [gcol, grow, len, height];
                draw.placeholder = true;
                Some(PlaceholderPiece {
                    placement: pid,
                    origin: (
                        i32::from(scol) - i32::from(gcol),
                        i32::from(srow) - i32::from(grow),
                    ),
                    draw,
                })
            })
            .collect()
    }
}

/// A rectangle of placeholder cells and where its placement's top-left is.
struct PlaceholderPiece {
    placement: u32,
    origin: (i32, i32),
    draw: ImageDraw,
}

/// Whether a command arriving during a chunked upload is its next chunk: one
/// that transmits directly. Continuations need only `m` (and `q`), but
/// programs repeat more: `kitten icat` sends `a=T` again. A query is never
/// one: it is answered as itself, under its own id.
fn continues_upload(cmd: &Command) -> bool {
    matches!(cmd.action, None | Some(b't' | b'T')) && matches!(cmd.medium, None | Some(b'd'))
}

fn reply(cmd: &Command, result: Result<()>) -> Outcome {
    Outcome {
        reply: reply_text(cmd, &result),
        place: None,
    }
}

fn reply_with(cmd: &Command, result: Result<Option<Place>>) -> Outcome {
    match result {
        Ok(place) => Outcome {
            reply: reply_text(cmd, &Ok(())),
            place,
        },
        Err(e) => reply(cmd, Err(e)),
    }
}

fn reply_text(cmd: &Command, result: &Result<()>) -> Option<String> {
    if cmd.i == 0 && cmd.number == 0 {
        return None;
    }
    let message = match result {
        Ok(()) if cmd.q >= 1 => return None,
        Ok(()) => "OK",
        Err(_) if cmd.q >= 2 => return None,
        Err(e) => e.as_str(),
    };
    let mut keys = format!("i={}", cmd.i);
    if cmd.number != 0 {
        keys.push_str(&format!(",I={}", cmd.number));
    }
    if cmd.p != 0 {
        keys.push_str(&format!(",p={}", cmd.p));
    }
    Some(format!("\x1b_G{keys};{message}\x1b\\"))
}

/// The answer to a feature query (`a=q,e=<action>`): the keys asked about
/// that are supported, with their values.
fn feature_reply(cmd: &Command, feature: u8) -> Outcome {
    if !matches!(feature, b't' | b'T' | b'p' | b'q' | b'd') {
        return reply(cmd, Err("EINVAL:unsupported action".into()));
    }
    if cmd.i == 0 || cmd.q >= 1 {
        return Outcome::default();
    }
    let mut keys = format!("i={},e={}", cmd.i, feature as char);
    if cmd.unicode {
        keys.push_str(",U=1");
    }
    if cmd.no_cursor_move {
        keys.push_str(",C=1");
    }
    if let Some(t) = cmd
        .medium
        .filter(|t| matches!(t, b'd' | b'f' | b't' | b's'))
    {
        keys.push_str(&format!(",t={}", t as char));
    }
    if cmd.compression == Some(b'z') {
        keys.push_str(",o=z");
    }
    if let Some(f) = cmd.format.filter(|f| matches!(f, 24 | 32 | 100)) {
        keys.push_str(&format!(",f={f}"));
    }
    Outcome {
        reply: Some(format!("\x1b_G{keys};OK\x1b\\")),
        place: None,
    }
}

#[cfg(test)]
mod tests {

    use super::*;
    use base64::Engine as _;

    #[derive(Default)]
    struct Screen {
        cursor: (u16, u16),
        alt: bool,
        /// (column, row, placement)
        marks: Vec<(u16, u16, u32)>,
    }

    impl GridView for Screen {
        fn cursor(&self) -> (u16, u16) {
            self.cursor
        }
        fn alt_screen(&self) -> bool {
            self.alt
        }
        /// `marks` are placements' top-left cells.
        fn origins(&self) -> HashMap<u32, (i32, i32)> {
            self.marks
                .iter()
                .map(|&(c, r, p)| (p, (i32::from(c), i32::from(r))))
                .collect()
        }
    }

    fn screen() -> Screen {
        Screen::default()
    }

    fn graphics() -> KittyGraphics {
        let host = GraphicsHost::new();
        host.set_backend(GraphicsBackend::Kitty);
        host.set_cell_size(10, 20);
        let mut k = KittyGraphics::default();
        k.set_host(host);
        k
    }

    fn b64(bytes: &[u8]) -> String {
        base64::engine::general_purpose::STANDARD.encode(bytes)
    }

    fn png(width: u32, height: u32) -> Vec<u8> {
        let mut v = b"\x89PNG\r\n\x1a\n\0\0\0\x0dIHDR".to_vec();
        v.extend_from_slice(&width.to_be_bytes());
        v.extend_from_slice(&height.to_be_bytes());
        v.extend_from_slice(b"\x08\x06\0\0\0rest-of-png");
        v
    }

    fn show(k: &mut KittyGraphics, id: u32, w: u32, h: u32, extra: &str) -> Place {
        let cmd = format!("a=T,f=100,i={id}{extra};{}", b64(&png(w, h)));
        k.handle(cmd.as_bytes(), &screen())
            .place
            .expect("a placement to anchor")
    }

    #[test]
    fn query_is_answered_unless_graphics_are_off() {
        let q = b"i=31,s=1,v=1,a=q,t=d,f=24;AAAA";
        let mut k = graphics();
        assert_eq!(
            k.handle(q, &screen()).reply.as_deref(),
            Some("\x1b_Gi=31;OK\x1b\\")
        );
        assert!(k.images.is_empty(), "a query stores nothing");
        k.host().set_backend(GraphicsBackend::Off);
        assert_eq!(k.handle(q, &screen()), Outcome::default());
    }

    #[test]
    fn chunks_are_decoded_one_by_one() {
        // Each chunk encoded on its own, padding and all.
        let mut k = graphics();
        assert_eq!(
            k.handle(b"a=t,f=24,s=2,v=1,i=9,m=1;AQIDBA==", &screen()),
            Outcome::default()
        );
        let out = k.handle(b"m=0;BQY=", &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=9;OK\x1b\\"));
        assert_eq!(k.images[&9].data.bytes, [1, 2, 3, 4, 5, 6]);
        // One encoding split anywhere.
        let mut k = graphics();
        k.handle(b"a=t,f=24,s=2,v=1,i=9,m=1;AQI", &screen());
        k.handle(b"m=1;DBA", &screen());
        let out = k.handle(b"m=0;UG", &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=9;OK\x1b\\"));
        assert_eq!(k.images[&9].data.bytes, [1, 2, 3, 4, 5, 6]);
    }

    #[test]
    fn a_continuation_that_repeats_its_action_still_continues() {
        // `kitten icat` repeats `a=T` (and `q`) on every chunk after the first.
        let mut k = graphics();
        k.handle(b"a=T,f=24,s=2,v=1,i=9,m=1,C=1;AQID", &screen());
        let out = k.handle(b"a=T,q=2,m=0;BAUG", &screen());
        assert_eq!(out.reply, None, "q=2 on the last chunk");
        assert_eq!(k.images[&9].data.bytes, [1, 2, 3, 4, 5, 6]);
        assert!(out.place.is_some(), "a=T places it");
        // Any other action still cancels the upload.
        k.handle(b"a=t,f=24,s=2,v=1,i=8,m=1;AQID", &screen());
        k.handle(b"a=d,d=a", &screen());
        assert!(k.pending.is_none());
    }

    #[test]
    fn a_query_during_an_upload_is_answered_as_itself() {
        // A feature query transmits nothing: answered, and the upload goes on.
        let mut k = graphics();
        k.handle(b"a=T,f=24,s=2,v=1,i=9,m=1;AQID", &screen());
        let out = k.handle(b"a=q,i=31,e=t", &screen());
        assert!(
            out.reply
                .as_deref()
                .is_some_and(|r| r.starts_with("\x1b_Gi=31,e=t")),
            "{:?}",
            out.reply
        );
        let out = k.handle(b"m=0;BAUG", &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=9;OK\x1b\\"));
        // Any other query (a program's support check after one was cut off
        // mid-upload) drops the stale upload and is answered under its own id.
        k.handle(b"a=T,f=24,s=2,v=1,i=8,m=1;AQID", &screen());
        let out = k.handle(b"a=q,i=32,s=1,v=1,f=24;AAAA", &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=32;OK\x1b\\"));
        assert!(k.pending.is_none());
    }

    #[test]
    fn an_oversized_chunk_fails_the_upload_it_belongs_to() {
        let mut k = graphics();
        k.handle(b"a=T,f=24,s=2,v=1,i=5,m=1;AQID", &screen());
        // A continuation chunk too long to keep: the upload fails, and its
        // image is told so once the last chunk is in.
        assert_eq!(k.too_large(b"m=1;AAAA"), None);
        assert_eq!(k.handle(b"m=1;AAAA", &screen()), Outcome::default());
        let out = k.handle(b"m=0;AAAA", &screen());
        assert_eq!(
            out.reply.as_deref(),
            Some("\x1b_Gi=5;EFBIG:image data too large\x1b\\")
        );
        assert!(k.images.is_empty());
        // Later chunks don't start a transfer of their own.
        assert!(k.pending.is_none());
    }

    #[test]
    fn kitty_graphics_turned_off_ignores_every_command() {
        let mut k = graphics();
        k.host().set_enabled(false);
        let cmd = format!("a=T,f=100,i=5;{}", b64(&png(10, 20)));
        assert_eq!(k.handle(cmd.as_bytes(), &screen()), Outcome::default());
        assert!(k.images.is_empty());
        assert_eq!(
            k.handle(b"i=31,s=1,v=1,a=q,t=d,f=24;AAAA", &screen()),
            Outcome::default()
        );
    }

    #[test]
    fn support_is_advertised_as_configured() {
        use super::super::host::ImageAdvertising;
        let q = b"i=31,s=1,v=1,a=q,t=d,f=24;AAAA";
        let answered = |backend, advertising| {
            let mut k = graphics();
            k.host().set_backend(backend);
            k.host().set_advertising(advertising);
            k.handle(q, &screen()).reply.is_some()
        };
        use GraphicsBackend::*;
        use ImageAdvertising::*;
        assert!(answered(Kitty, Auto));
        assert!(answered(Sixel, Auto));
        assert!(
            !answered(HalfBlocks, Auto),
            "half blocks: programs keep their text"
        );
        assert!(answered(HalfBlocks, Always));
        assert!(!answered(Kitty, Never));

        // Not advertising doesn't refuse images sent without asking.
        let mut k = graphics();
        k.host().set_advertising(Never);
        let cmd = format!("a=T,f=100,i=5;{}", b64(&png(10, 20)));
        let out = k.handle(cmd.as_bytes(), &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=5;OK\x1b\\"));
        assert!(out.place.is_some());
    }

    #[test]
    fn transmit_and_display_anchors_a_placement_of_the_right_size() {
        let mut k = graphics();
        let cmd = format!("a=T,f=100,i=5;{}", b64(&png(25, 50)));
        let out = k.handle(cmd.as_bytes(), &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=5;OK\x1b\\"));
        let place = out.place.unwrap();
        // 25x50 px over 10x20 px cells → 3 columns, 3 rows.
        assert_eq!((place.cols, place.rows, place.move_cursor), (3, 3, true));
        let draws = k.draws(&HashMap::from([(place.placement, (4, 2))]), &[]);
        assert_eq!(draws.len(), 1);
        assert_eq!(draws[0].at, (4, 2));
        assert_eq!(draws[0].src, [0, 0, 25, 50]);
        assert_eq!(draws[0].image.width, 25);
    }

    #[test]
    fn chunked_transmission_completes_on_the_last_chunk() {
        let mut k = graphics();
        let data = b64(&png(10, 20));
        let (a, b) = data.split_at(8);
        assert_eq!(
            k.handle(format!("a=t,f=100,i=9,m=1;{a}").as_bytes(), &screen()),
            Outcome::default()
        );
        let out = k.handle(format!("m=0;{b}").as_bytes(), &screen());
        assert_eq!(out.reply.as_deref(), Some("\x1b_Gi=9;OK\x1b\\"));
        let place = k.handle(b"a=p,i=9,c=4,r=2,C=1", &screen()).place.unwrap();
        assert_eq!((place.cols, place.rows, place.move_cursor), (4, 2, false));
    }

    #[test]
    fn one_given_dimension_keeps_the_aspect_ratio() {
        let mut k = graphics();
        // 100x100 px, 10x20 px cells: 10 columns wide is 5 rows tall.
        let place = show(&mut k, 1, 100, 100, ",c=10");
        assert_eq!((place.cols, place.rows), (10, 5));
    }

    #[test]
    fn raw_pixels_need_their_size_and_enough_data() {
        let mut k = graphics();
        let ok = format!("a=t,f=24,s=2,v=1,i=1;{}", b64(&[0; 6]));
        assert_eq!(
            k.handle(ok.as_bytes(), &screen()).reply.as_deref(),
            Some("\x1b_Gi=1;OK\x1b\\")
        );
        let short = format!("a=t,f=32,s=2,v=2,i=2;{}", b64(&[0; 6]));
        assert!(k
            .handle(short.as_bytes(), &screen())
            .reply
            .unwrap()
            .contains("ENODATA"));
    }

    #[test]
    fn replies_follow_q_and_need_an_id() {
        let mut k = graphics();
        let img = b64(&png(1, 1));
        assert_eq!(
            k.handle(format!("a=t,f=100,q=1,i=3;{img}").as_bytes(), &screen())
                .reply,
            None
        );
        assert_eq!(
            k.handle(format!("a=t,f=100;{img}").as_bytes(), &screen())
                .reply,
            None
        );
        assert_eq!(
            k.handle(b"a=p,i=404", &screen()).reply.as_deref(),
            Some("\x1b_Gi=404;ENOENT:no such image\x1b\\")
        );
        assert_eq!(k.handle(b"a=p,i=404,q=2", &screen()).reply, None);
        let reply = k
            .handle(format!("a=t,f=100,I=13;{img}").as_bytes(), &screen())
            .reply
            .unwrap();
        assert!(
            reply.starts_with("\x1b_Gi=") && reply.ends_with(",I=13;OK\x1b\\"),
            "{reply}"
        );
        assert!(k.handle(b"a=p,I=13", &screen()).place.is_some());
    }

    #[test]
    fn delete_by_id_lower_case_keeps_the_data() {
        let mut k = graphics();
        let place = show(&mut k, 5, 10, 20, "");
        k.handle(b"a=d,d=i,i=5", &screen());
        assert!(!k.placements.contains_key(&place.placement));
        assert!(k.images.contains_key(&5));
        k.handle(b"a=d,d=I,i=5", &screen());
        assert!(k.images.is_empty());
    }

    #[test]
    fn positional_delete_goes_by_the_markers_on_screen() {
        let mut k = graphics();
        let a = show(&mut k, 1, 10, 20, "");
        let b = show(&mut k, 2, 10, 20, "");
        let mut grid = screen();
        grid.marks = vec![(0, 0, a.placement), (5, 3, b.placement)];
        k.handle(b"a=d,d=p,x=6,y=4", &grid);
        assert!(k.placements.contains_key(&a.placement));
        assert!(!k.placements.contains_key(&b.placement));
        k.handle(b"a=d", &grid);
        assert!(k.placements.is_empty());
        // Lower case: the data stays for another put.
        assert_eq!(k.images.len(), 2);
    }

    #[test]
    fn anonymous_images_go_with_their_last_placement() {
        let mut k = graphics();
        let cmd = format!("a=T,f=100;{}", b64(&png(10, 20)));
        let place = k.handle(cmd.as_bytes(), &screen()).place.unwrap();
        assert_eq!(k.images.len(), 1);
        k.retain_anchored(&HashSet::new(), false);
        assert!(!k.placements.contains_key(&place.placement));
        assert!(k.images.is_empty());
    }

    #[test]
    fn leaving_the_alternate_screen_drops_its_placements() {
        let mut k = graphics();
        let main = show(&mut k, 1, 10, 20, "");
        let mut alt = screen();
        alt.alt = true;
        let cmd = format!("a=T,f=100,i=2;{}", b64(&png(10, 20)));
        let on_alt = k.handle(cmd.as_bytes(), &alt).place.unwrap();
        k.forget_alt_screen();
        assert!(k.placements.contains_key(&main.placement));
        assert!(!k.placements.contains_key(&on_alt.placement));
    }

    #[test]
    fn a_program_placement_id_moves_rather_than_duplicates() {
        let mut k = graphics();
        let first = show(&mut k, 1, 10, 20, ",p=7");
        let second = k.handle(b"a=p,i=1,p=7", &screen()).place.unwrap();
        assert!(!k.placements.contains_key(&first.placement));
        assert!(k.placements.contains_key(&second.placement));
    }

    #[test]
    fn retransmitting_an_id_replaces_the_image() {
        let mut k = graphics();
        let first = show(&mut k, 1, 10, 20, "");
        k.handle(
            format!("a=t,f=100,i=1;{}", b64(&png(30, 20))).as_bytes(),
            &screen(),
        );
        assert!(!k.placements.contains_key(&first.placement));
        assert_eq!(k.images[&1].data.width, 30);
    }

    #[test]
    fn relative_placements_follow_their_parent() {
        let mut k = graphics();
        let parent = show(&mut k, 1, 10, 20, ",p=1");
        k.handle(
            format!("a=t,f=100,i=2;{}", b64(&png(10, 20))).as_bytes(),
            &screen(),
        );
        let out = k.handle(b"a=p,i=2,P=1,Q=1,H=3,V=-1", &screen());
        assert_eq!(out.place, None, "a relative placement is not anchored");
        let draws = k.draws(&HashMap::from([(parent.placement, (10, 5))]), &[]);
        let child = draws
            .iter()
            .find(|d| d.image.width == 10 && d.at != (10, 5))
            .unwrap();
        assert_eq!(child.at, (13, 4));
        assert!(k
            .handle(b"a=p,i=2,P=9,Q=9", &screen())
            .reply
            .unwrap()
            .contains("ENOPARENT"));
        // Deleting the parent takes the child along.
        k.handle(b"a=d,d=i,i=1", &screen());
        assert!(k.placements.is_empty());
    }

    #[test]
    fn program_placeholders_become_pieces_of_their_virtual_placement() {
        let mut k = graphics();
        k.handle(
            format!("a=t,f=100,i=42;{}", b64(&png(30, 40))).as_bytes(),
            &screen(),
        );
        assert_eq!(k.handle(b"a=p,U=1,i=42,c=3,r=2", &screen()).place, None);
        let cell = |col, row, marks: [Option<u16>; 3]| PlaceholderCell {
            col,
            row,
            image: 42,
            placement: 0,
            marks,
        };
        // Row 0 written in full; row 1 with only its row diacritic on the
        // first cell and nothing after (inferred from the left).
        let cells = [
            cell(5, 1, [Some(0), Some(0), None]),
            cell(6, 1, [Some(0), Some(1), None]),
            cell(7, 1, [Some(0), Some(2), None]),
            cell(5, 2, [Some(1), None, None]),
            cell(6, 2, [None, None, None]),
            cell(7, 2, [None, None, None]),
        ];
        let draws = k.draws(&HashMap::new(), &cells);
        assert_eq!(draws.len(), 1, "{draws:?}");
        assert_eq!(draws[0].part, [0, 0, 3, 2]);
        assert_eq!(draws[0].at, (5, 1));
        // `a=d` leaves virtual placements alone.
        k.handle(b"a=d", &screen());
        assert_eq!(k.draws(&HashMap::new(), &cells).len(), 1);
    }
    #[test]
    fn a_placement_cannot_be_its_own_ancestor() {
        let mut k = graphics();
        show(&mut k, 1, 10, 20, ",p=1");
        let reply = k.handle(b"a=p,i=1,p=1,P=1,Q=1", &screen()).reply.unwrap();
        assert!(reply.contains("ECYCLE"), "{reply}");
    }

    #[test]
    fn a_remote_program_cannot_name_local_files() {
        let mut k = graphics();
        k.set_remote(true);
        let path = b64(b"/etc/hostname");
        let reply = k
            .handle(format!("a=t,t=f,f=100,i=1;{path}").as_bytes(), &screen())
            .reply
            .unwrap();
        assert!(reply.contains("EBADF"), "{reply}");
    }

    #[test]
    fn hostile_sizes_are_refused_not_overflowed() {
        let mut k = graphics();
        let reply = k
            .handle(b"a=t,f=32,s=2147483648,v=2147483648,i=5;AAAA", &screen())
            .reply
            .unwrap();
        assert!(reply.contains("EFBIG"), "{reply}");
        // A huge relative offset is drawn far away, not overflowed.
        let parent = show(&mut k, 1, 10, 20, ",p=1");
        k.handle(
            format!("a=t,f=100,i=2;{}", b64(&png(10, 20))).as_bytes(),
            &screen(),
        );
        k.handle(b"a=p,i=2,P=1,Q=1,H=2147483647,V=2147483647", &screen());
        let draws = k.draws(&HashMap::from([(parent.placement, (5, 5))]), &[]);
        assert!(draws
            .iter()
            .all(|d| d.clip(80, 24).is_none() || d.image.width == 10));
    }
}
