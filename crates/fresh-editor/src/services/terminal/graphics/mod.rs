//! Kitty graphics for the embedded terminal: what programs in it draw with
//! the kitty graphics protocol (`ESC _ G <control> ; <payload> ESC \\`).
//!
//! The emulator we embed (`alacritty_terminal` / `vte`) parses APC strings
//! and throws them away, so without this a program gets no image and no
//! reply to its support query. [`TerminalGraphics`] is all a terminal needs:
//! feed it the PTY output and it hands the emulator everything else, runs the
//! graphics commands, and later says what to draw where ([`ImageDraw`]).
//! Putting that on the screen Fresh runs in is the editor's job
//! (`app::terminal_images`), by the means the outer terminal has
//! ([`GraphicsBackend`]).
//!
//! The parts, each testable on its own:
//!
//! - [`scanner`] — splits graphics commands and pixel-size queries out of
//!   the byte stream, in order with everything else.
//! - [`command`] — parses a command, loads the image it transmits, and
//!   encodes commands for an outer kitty terminal.
//! - [`kitty`] — the protocol's state: images, placements, deletions,
//!   replies. Knows nothing of the emulator (`kitty::GridView`).
//! - [`anchor`] — where placements are in the emulator's grid: markers in
//!   the cells, moving the cursor past an image. The only part that knows
//!   the emulator.
//! - [`placeholder`] — the protocol's Unicode placeholder cells.
//! - [`image`] — images and the pieces of them a frame draws.
//! - [`render`] — decoding, and drawing without the outer terminal's help
//!   (half blocks, sixel).
//! - [`host`] — the outer terminal: backend and cell size.
//!
//! Image programs size their output in pixels, so `CSI 14 t` / `CSI 16 t`
//! (text area and cell size in pixels) are answered here too — alacritty
//! leaves the first to its embedder and does not know the second.

pub mod anchor;
pub mod command;
pub mod host;
pub mod image;
pub mod kitty;
pub mod placeholder;
pub mod render;
pub mod scanner;
pub mod scrollback;
pub mod zlib;

pub use host::{
    GraphicsBackend, GraphicsHost, GraphicsProbe, ImageAdvertising, PaintedImage, GRAPHICS_QUERY,
    GRAPHICS_QUERY_ID, HOST_ENV_VARS,
};
pub use image::{ImageDraw, ScreenQuad};
pub use scrollback::ViewRow;

use alacritty_terminal::event::EventListener;
use alacritty_terminal::grid::Dimensions;
use alacritty_terminal::term::Term;
use alacritty_terminal::vte::ansi::{Processor, Timeout};
use scanner::{InterceptScanner, Piece};
use scrollback::{RowImages, ScrollbackImages, WrittenRow};

/// The answer to a primary device attributes query (`CSI c`): a VT220
/// (62) with ANSI color (22).
const DEVICE_ATTRIBUTES: &str = "\x1b[?62;22c";

/// Begin synchronized update: what resumes one a piece interrupted.
const SYNC_BEGIN: &[u8] = b"\x1b[?2026h";

/// Placements made between scans for ones that left the grid, at least.
const GC_MIN_PLACEMENTS: usize = 64;

/// A terminal's graphics: everything between its PTY output and its
/// emulator that has to do with images.
#[derive(Debug)]
pub struct TerminalGraphics {
    scanner: InterceptScanner,
    kitty: kitty::KittyGraphics,
    /// Placements made since the last scan for ones gone from the grid, and
    /// how many may be made before the next.
    placements_since_gc: usize,
    gc_threshold: usize,
    /// The image cells of the lines written to the backing file as
    /// scrollback, by where they start in it (see [`scrollback`]).
    history_images: ScrollbackImages,
    /// Those of the screen tail last written to the file, and where it
    /// starts.
    tail_images: (u64, ScrollbackImages),
    /// Those of the tail the scroll-back view was loaded with, and where it
    /// starts: the view keeps showing that tail while later ones (a
    /// checkpoint's) are written and cut, and the history streamed after it
    /// is not in the view.
    view_images: Option<(u64, ScrollbackImages)>,
}

impl Default for TerminalGraphics {
    fn default() -> Self {
        Self {
            scanner: InterceptScanner::default(),
            kitty: kitty::KittyGraphics::default(),
            placements_since_gc: 0,
            gc_threshold: GC_MIN_PLACEMENTS,
            history_images: ScrollbackImages::default(),
            tail_images: (0, ScrollbackImages::default()),
            view_images: None,
        }
    }
}

impl TerminalGraphics {
    /// Connect to the outer terminal's graphics.
    pub fn set_host(&mut self, host: GraphicsHost) {
        self.kitty.set_host(host);
    }

    pub fn host(&self) -> &GraphicsHost {
        self.kitty.host()
    }

    /// The program runs on another machine; see [`kitty::KittyGraphics`].
    pub fn set_remote(&mut self, remote: bool) {
        self.kitty.set_remote(remote);
    }

    /// Feed PTY output: everything but graphics commands and pixel-size
    /// queries goes through `parser` into `term`; those are handled here, in
    /// order, with replies passed to `reply` at once (so they keep their
    /// order relative to the emulator's own).
    pub fn feed<L: EventListener>(
        &mut self,
        data: &[u8],
        term: &mut Term<L>,
        parser: &mut Processor,
        reply: &mut dyn FnMut(String),
    ) {
        for piece in self.scanner.feed(data) {
            // Inside a synchronized update (`CSI ? 2026 h`) the parser holds
            // the output back to apply it all at once. What we take out of
            // the stream must happen after what came before it — the clear
            // and cursor move ahead of an image, a query the emulator answers
            // ahead of ours — so apply what is held, handle the piece, and
            // resume the update so the rest of the frame is still held.
            // (kitty runs graphics commands as it parses them too;
            // synchronizing only holds back drawing.)
            let resume_sync = !matches!(piece, Piece::Pass(_) | Piece::Held(_))
                && parser.sync_timeout().pending_timeout();
            if resume_sync {
                parser.stop_sync(term);
            }
            match piece {
                Piece::Pass(range) => parser.advance(term, &data[range]),
                Piece::Held(bytes) => parser.advance(term, &bytes),
                Piece::Graphics(command) => self.run(&command, term, parser, reply),
                Piece::WindowOp(op) => {
                    if let Some(answer) = self.window_op(op, term) {
                        reply(answer);
                    }
                }
                // alacritty answers `ESC[?6c` (a VT102), which the kitty
                // tools' parser rejects — `kitten icat` and friends then wait
                // for an answer until they time out. A VT220 with color, as
                // most terminals answer, is what they detect support by.
                Piece::DeviceAttributes => reply(DEVICE_ATTRIBUTES.to_string()),
                Piece::GraphicsTooLarge(head) => {
                    if let Some(answer) = self.kitty.too_large(&head) {
                        reply(answer);
                    }
                }
            }
            if resume_sync {
                parser.advance(term, SYNC_BEGIN);
            }
        }
    }

    fn run<L: EventListener>(
        &mut self,
        command: &[u8],
        term: &mut Term<L>,
        parser: &mut Processor,
        reply: &mut dyn FnMut(String),
    ) {
        let outcome = self.kitty.handle(command, &anchor::GridAt(term));
        if let Some(answer) = outcome.reply {
            reply(answer);
        }
        if let Some(place) = outcome.place {
            let marked = anchor::anchor(term, parser, &place);
            self.kitty.rename_placement(place.placement, marked);
            self.placements_since_gc += 1;
            if self.placements_since_gc > self.gc_threshold {
                self.collect(term);
            }
        }
    }

    /// Answer `CSI 14 t` (text area in pixels) or `CSI 16 t` (cell size in
    /// pixels) from the outer terminal's cell size; unanswered while that is
    /// unknown.
    fn window_op<L: EventListener>(&self, op: u8, term: &Term<L>) -> Option<String> {
        let (cw, ch) = self.host().cell_size()?;
        Some(if op == 14 {
            format!(
                "\x1b[4;{};{}t",
                term.screen_lines() as u32 * u32::from(ch),
                term.columns() as u32 * u32::from(cw)
            )
        } else {
            format!("\x1b[6;{ch};{cw}t")
        })
    }

    /// The program left the alternate screen: what it placed there went with
    /// it.
    pub fn left_alt_screen(&mut self) {
        if self.kitty.has_placements() {
            self.kitty.forget_alt_screen();
        }
    }

    /// The grid is about to narrow to `cols` columns: unmark the cells past
    /// that (see [`anchor::unmark_from`]), so the reflow drops them like any
    /// other blank cells.
    pub fn narrowing<L: EventListener>(&self, term: &mut Term<L>, cols: usize) {
        if self.kitty.has_placements() {
            anchor::unmark_from(term, cols);
        }
    }

    /// The scrollback was cleared (or the terminal reset): drop placements
    /// whose cells went with it.
    pub fn history_cleared<L: EventListener>(&mut self, term: &Term<L>) {
        if self.kitty.has_placements() {
            self.collect(term);
        }
    }

    /// Drop the placements whose markers are nowhere in the grid any more
    /// (scrolled out of the scrollback, cleared, overwritten). A scan of the
    /// whole grid, so run only now and then.
    fn collect<L: EventListener>(&mut self, term: &Term<L>) {
        let alive = anchor::marked_anywhere(term);
        let alt = term
            .mode()
            .contains(alacritty_terminal::term::TermMode::ALT_SCREEN);
        self.kitty.retain_anchored(&alive, alt);
        // Lines in the backing file keep showing a placement only while it
        // is anywhere in the grid, as kitty drops an image with its last
        // cell.
        let kitty = &self.kitty;
        let keep = |cell: &scrollback::MarkedCell| kitty.has_placement(cell.placement);
        self.history_images.retain(keep);
        self.tail_images.1.retain(keep);
        if let Some((_, view)) = self.view_images.as_mut() {
            view.retain(keep);
        }
        self.placements_since_gc = 0;
        self.gc_threshold = (alive.len() * 2).max(GC_MIN_PLACEMENTS);
    }

    /// The images the program holds, placed or not, in the order it sent
    /// them: an outer kitty can be sent them before they are shown.
    pub fn held_images(&self) -> Vec<std::sync::Arc<image::ImageData>> {
        self.kitty.held_images()
    }

    /// What to draw over the screen as `term` shows it now (scrolled back or
    /// not). Positions are screen cells and may lie partly off screen.
    pub fn draws<L: EventListener>(&self, term: &Term<L>) -> Vec<ImageDraw> {
        if !self.kitty.has_placements() {
            return Vec::new();
        }
        let (origins, placeholders) = anchor::scan_screen(term);
        self.kitty.draws(&origins, &placeholders)
    }

    /// The image cells of grid row `line`, for a line about to be written
    /// to the backing file; empty while nothing is placed.
    pub(crate) fn row_images<L: EventListener>(
        &self,
        term: &Term<L>,
        line: alacritty_terminal::index::Line,
    ) -> RowImages {
        if !self.kitty.has_placements() {
            return RowImages::default();
        }
        anchor::row_images(term, line)
    }

    /// A line of scrollback was written to the backing file at byte `at`:
    /// `rows` are its grid rows, `text_len` its length without the line
    /// ending.
    pub(crate) fn scrollback_written(&mut self, at: u64, rows: Vec<WrittenRow>, text_len: usize) {
        self.history_images.insert(at, rows, text_len);
    }

    /// The screen was written to the backing file as its tail, at byte
    /// `at`, with these image cells (positions relative to `at`).
    pub(crate) fn tail_written(&mut self, at: u64, images: ScrollbackImages) {
        self.tail_images = (at, images);
    }

    /// The scroll-back view was loaded with the tail last written.
    pub fn view_loaded(&mut self) {
        self.view_images = Some(self.tail_images.clone());
    }

    /// What to draw over the scroll-back view, whose rows show the backing
    /// file's bytes as `rows` say. Positions are the view's cells and may lie
    /// partly outside it.
    pub fn scrollback_draws(&self, rows: &[ViewRow]) -> Vec<ImageDraw> {
        if !self.kitty.has_placements() {
            return Vec::new();
        }
        let lookup = |byte: u64| match &self.view_images {
            Some((start, tail)) if byte >= *start => tail.row_at(byte - start),
            _ => self.history_images.row_at(byte),
        };
        let (origins, placeholders) = scrollback::scan_view(rows, lookup);
        self.kitty.draws(&origins, &placeholders)
    }
}

/// Whether a grid cell's character is a piece of an image rather than text
/// (a program-written placeholder), to be shown blank under the image.
pub fn is_image_cell(c: char) -> bool {
    c == placeholder::PLACEHOLDER
}

/// A cell's character as plain text: a placeholder is a picture, not text,
/// so the scrollback file and searches see a blank.
pub fn plain_char(c: char) -> char {
    if is_image_cell(c) {
        ' '
    } else {
        c
    }
}

#[cfg(test)]
mod tests {
    //! A terminal with graphics, end to end: escape codes in, images where
    //! the text around them went.
    use super::*;
    use crate::services::terminal::TerminalState;
    use base64::Engine as _;

    /// A 20×10 terminal whose outer terminal draws kitty graphics with
    /// 10×20 px cells.
    fn terminal() -> TerminalState {
        let mut t = TerminalState::new(20, 10);
        let host = GraphicsHost::new();
        host.set_backend(GraphicsBackend::Kitty);
        host.set_cell_size(10, 20);
        t.set_graphics_host(host);
        t
    }

    fn png(width: u32, height: u32) -> String {
        let mut v = b"\x89PNG\r\n\x1a\n\0\0\0\x0dIHDR".to_vec();
        v.extend_from_slice(&width.to_be_bytes());
        v.extend_from_slice(&height.to_be_bytes());
        v.extend_from_slice(b"\x08\x06\0\0\0");
        base64::engine::general_purpose::STANDARD.encode(v)
    }

    /// Show a 25×50 px image (3×3 cells) at the cursor.
    fn show(t: &mut TerminalState, extra: &str) {
        t.process_output(format!("\x1b_Ga=T,f=100,q=2{extra};{}\x1b\\", png(25, 50)).as_bytes());
    }

    fn positions(t: &TerminalState) -> Vec<((i32, i32), [u16; 4])> {
        t.image_draws().iter().map(|d| (d.at, d.part)).collect()
    }

    #[test]
    fn a_placement_moves_the_cursor_past_it() {
        let mut t = terminal();
        t.process_output(b"ab");
        show(&mut t, "");
        assert_eq!(positions(&t), vec![((2, 0), [0, 0, 3, 3])]);
        assert_eq!(t.cursor_position(), (5, 2));
        // C=1 leaves it where it was.
        t.process_output(b"\x1b[6;1H");
        show(&mut t, ",C=1");
        assert_eq!(t.cursor_position(), (0, 5));
    }

    #[test]
    fn an_image_scrolls_with_the_text() {
        let mut t = terminal();
        t.process_output(b"ab");
        show(&mut t, "");
        // Cursor on row 2; eight more lines scroll the screen by one.
        t.process_output(b"\r\n\r\n\r\n\r\n\r\n\r\n\r\n\r\n");
        assert_eq!(positions(&t), vec![((2, -1), [0, 0, 3, 3])]);
        // Scrolled off entirely: nothing to draw.
        t.process_output(b"\r\n\r\n\r\n");
        assert!(positions(&t).is_empty());
    }

    #[test]
    fn inserted_lines_push_an_image_down() {
        let mut t = terminal();
        t.process_output(b"\x1b[4;1H");
        show(&mut t, ",C=1");
        t.process_output(b"\x1b[1;1H\x1b[2L");
        assert_eq!(positions(&t), vec![((0, 5), [0, 0, 3, 3])]);
    }

    #[test]
    fn text_over_part_of_an_image_leaves_it_but_clearing_removes_it() {
        let mut t = terminal();
        show(&mut t, "");
        t.process_output(b"\x1b[1;1HXYZ");
        assert_eq!(positions(&t), vec![((0, 0), [0, 0, 3, 3])]);
        t.process_output(b"\x1b[2J");
        assert!(positions(&t).is_empty());
    }

    #[test]
    fn deleting_by_row_finds_an_image_whose_cells_were_written_over() {
        let mut t = terminal();
        show(&mut t, ",C=1");
        // Text over rows 0 and 1 of the image (3 rows): only row 2 is marked.
        t.process_output(b"\x1b[1;1HXYZ\x1b[2;1HXYZ");
        assert_eq!(positions(&t).len(), 1);
        // Row 1 holds no marker, but the image is there.
        t.process_output(b"\x1b_Ga=d,d=y,y=2\x1b\\");
        assert!(positions(&t).is_empty());
    }

    #[test]
    fn narrowing_the_terminal_does_not_wrap_an_images_blank_cells() {
        let mut t = terminal();
        // An image over columns 12-14 of rows 0-2, text on row 4.
        t.process_output(b"\x1b[1;13H");
        show(&mut t, ",C=1");
        t.process_output(b"\x1b[5;1Hhello");
        t.resize(13, 10);
        // Blank cells past the new width are dropped, not wrapped onto new
        // lines that would push the text down.
        assert_eq!(t.screen_lines()[4].trim_end(), "hello");
        // The image is still found by the cells it keeps.
        assert_eq!(positions(&t), vec![((12, 0), [0, 0, 3, 3])]);
    }

    #[test]
    fn leaving_the_alternate_screen_takes_its_images() {
        let mut t = terminal();
        t.process_output(b"\x1b[?1049h");
        show(&mut t, "");
        assert_eq!(positions(&t).len(), 1);
        t.process_output(b"\x1b[?1049l");
        assert!(positions(&t).is_empty());
    }

    #[test]
    fn the_support_query_is_answered_before_device_attributes() {
        let mut t = terminal();
        t.process_output(b"\x1b_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\x1b\\\x1b[c");
        assert_eq!(
            t.drain_pty_write_queue(),
            vec![
                "\x1b_Gi=31;OK\x1b\\".to_string(),
                "\x1b[?62;22c".to_string()
            ]
        );
    }

    #[test]
    fn an_image_inside_a_synchronized_update_lands_after_what_preceded_it() {
        // `mdd` draws a frame as: begin sync, clear, home, image, end sync.
        // The parser holds the synchronized bytes back; the image must still
        // be placed after the clear, or the clear erases it.
        let mut t = terminal();
        t.process_output(b"some text\r\nmore");
        t.process_output(b"\x1b[?2026h\x1b[H\x1b[J\x1b[3;5H");
        show(&mut t, ",C=1");
        // The rest of the frame is still held back until the update ends.
        t.process_output(b"\x1b[6;1Hframe text");
        assert!(!t.screen_lines().concat().contains("frame text"));
        t.process_output(b"\x1b[?2026l");
        assert!(t.screen_lines().concat().contains("frame text"));
        assert_eq!(positions(&t), vec![((4, 2), [0, 0, 3, 3])]);
    }

    #[test]
    fn pixel_size_queries_are_answered_from_the_cell_size() {
        let mut t = terminal();
        t.process_output(b"\x1b[16t\x1b[14t");
        assert_eq!(
            t.drain_pty_write_queue(),
            vec!["\x1b[6;20;10t".to_string(), "\x1b[4;200;200t".to_string()]
        );
    }

    #[test]
    fn markers_stay_out_of_the_text() {
        let mut t = terminal();
        show(&mut t, "");
        assert!(!t
            .screen_lines()
            .concat()
            .chars()
            .any(|c| c as u32 >= 0xF0000));
        let mut out = Vec::new();
        t.append_visible_screen(&mut out).unwrap();
        assert!(!String::from_utf8_lossy(&out)
            .chars()
            .any(|c| c as u32 >= 0xF0000));
    }

    #[test]
    fn graphics_are_ignored_when_off() {
        let mut t = TerminalState::new(20, 10);
        let host = GraphicsHost::new();
        host.set_backend(GraphicsBackend::Off);
        t.set_graphics_host(host);
        t.process_output(b"\x1b_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\x1b\\x");
        assert!(t.drain_pty_write_queue().is_empty());
        assert_eq!(t.get_line(0)[0].c, 'x');
    }
    #[test]
    fn an_alternate_screen_visit_within_one_read_leaves_nothing() {
        let mut t = terminal();
        let mut data = b"\x1b[?1049h".to_vec();
        data.extend(format!("\x1b_Ga=T,f=100,q=2;{}\x1b\\", png(25, 50)).bytes());
        data.extend(b"\x1b[?1049l");
        t.process_output(&data);
        assert!(positions(&t).is_empty());
        // Nor does it come back with the next visit.
        t.process_output(b"\x1b[?1049h");
        assert!(positions(&t).is_empty());
    }

    #[test]
    fn a_synchronized_update_that_never_ends_times_out() {
        let mut t = terminal();
        t.process_output(b"\x1b[?2026hheld");
        assert!(!t.screen_lines().concat().contains("held"));
        std::thread::sleep(std::time::Duration::from_millis(200));
        assert!(t.expire_sync());
        assert!(t.screen_lines().concat().contains("held"));
    }

    /// Placing a program's `i`, `p` again where it already is keeps it (its
    /// cells keep their markers); placing it elsewhere moves it.
    #[test]
    fn re_placing_in_place_keeps_the_placement_and_elsewhere_moves_it() {
        let mut t = terminal();
        t.process_output(format!("\x1b_Ga=t,f=100,i=5,q=2;{}\x1b\\", png(25, 50)).as_bytes());
        let put = |t: &mut TerminalState, at: &str, y: u32| {
            t.process_output(
                format!("\x1b[{at}H\x1b_Ga=p,i=5,p=1,x=0,y={y},w=25,h=30,c=3,r=2,C=1,q=2\x1b\\")
                    .as_bytes(),
            )
        };
        put(&mut t, "2;1", 0);
        let first = t.image_draws();
        put(&mut t, "2;1", 10);
        let again = t.image_draws();
        assert_eq!(again.len(), 1);
        assert_eq!(again[0].placement, first[0].placement);
        assert_eq!((again[0].at, again[0].src[1]), ((0, 1), 10));
        // Pushed down a line, the old one is no longer where it is placed
        // again: a new placement, and the old cells draw nothing.
        t.process_output(b"\x1b[1;1H\x1b[L");
        put(&mut t, "2;1", 20);
        let pushed = t.image_draws();
        assert_eq!(pushed.len(), 1, "{pushed:?}");
        assert_ne!(pushed[0].placement, first[0].placement);
        assert_eq!(pushed[0].at, (0, 1));
        put(&mut t, "6;4", 0);
        let moved = t.image_draws();
        assert_eq!(moved.len(), 1, "{moved:?}");
        assert_eq!(moved[0].at, (3, 5));
        // Split by a line inserted between its rows, then placed again where
        // its top row is: a new placement, so once its cells are erased the
        // old second row, still marked, doesn't bring it back.
        put(&mut t, "2;1", 0);
        t.process_output(b"\x1b[3;1H\x1b[L");
        put(&mut t, "2;1", 10);
        assert_eq!(positions(&t), vec![((0, 1), [0, 0, 3, 2])]);
        t.process_output(b"\x1b[2;1H\x1b[2K\x1b[3;1H\x1b[2K");
        assert!(positions(&t).is_empty(), "{:?}", positions(&t));
    }

    /// The read loop's part: stream what scrolled off into `file`.
    fn stream(t: &mut TerminalState, file: &mut Vec<u8>) {
        t.flush_new_scrollback(file).unwrap();
        t.scrollback_streamed(file.len() as u64);
    }

    /// A scroll-back view of `file` from its line `top` on, one row per
    /// line (every line here fits a row): where each row starts in it.
    fn view_rows(file: &[u8], top: usize, height: usize) -> Vec<ViewRow> {
        let mut starts = vec![0u64];
        starts.extend(
            file.iter()
                .enumerate()
                .filter(|(_, &b)| b == b'\n')
                .map(|(i, _)| i as u64 + 1),
        );
        starts.pop();
        starts
            .into_iter()
            .skip(top)
            .take(height)
            .enumerate()
            .map(|(row, byte)| ViewRow {
                screen_row: row as u16,
                byte,
            })
            .collect()
    }

    fn view_positions(t: &TerminalState, rows: &[ViewRow]) -> Vec<((i32, i32), [u16; 4])> {
        t.scrollback_image_draws(rows)
            .iter()
            .map(|d| (d.at, d.part))
            .collect()
    }

    fn line_of(file: &[u8], text: &str) -> usize {
        String::from_utf8_lossy(file)
            .lines()
            .position(|l| l.contains(text))
            .unwrap()
    }

    #[test]
    fn an_image_in_history_is_drawn_where_its_lines_are_in_the_scrollback_view() {
        let mut t = terminal();
        let mut file = Vec::new();
        t.process_output(b"top\r\nab");
        show(&mut t, "");
        t.process_output(b"\r\nafter");
        for n in 0..15 {
            t.process_output(format!("\r\nline {n}").as_bytes());
            stream(&mut t, &mut file);
        }
        // Scrolled off the grid's screen: nothing to draw there.
        assert!(positions(&t).is_empty());
        t.write_backing_file_tail(&mut file).unwrap();
        t.scrollback_view_loaded();

        // Viewed from the top: rows 1-3 of the view, after "ab".
        let ab = line_of(&file, "ab");
        assert_eq!(ab, 1);
        let all = view_rows(&file, 0, 10);
        assert_eq!(view_positions(&t, &all), vec![((2, 1), [0, 0, 3, 3])]);
        // Scrolled down two lines: its top row is above the view.
        assert_eq!(
            view_positions(&t, &view_rows(&file, 2, 10)),
            vec![((2, -1), [0, 0, 3, 3])]
        );
        // Below it: none of it in view.
        assert!(view_positions(&t, &view_rows(&file, 4, 10)).is_empty());
    }

    #[test]
    fn an_image_on_the_screen_tail_is_drawn_from_the_tail() {
        let mut t = terminal();
        let mut file = Vec::new();
        for n in 0..12 {
            t.process_output(format!("line {n}\r\n").as_bytes());
            stream(&mut t, &mut file);
        }
        t.process_output(b"xy");
        show(&mut t, "");
        stream(&mut t, &mut file);
        let live = positions(&t);
        assert_eq!(live.len(), 1);
        t.write_backing_file_tail(&mut file).unwrap();
        t.scrollback_view_loaded();
        // The view opens at the tail, which is the screen as it was.
        let tail = t.backing_file_history_end() as usize;
        let top = String::from_utf8_lossy(&file[..tail]).lines().count();
        assert_eq!(view_positions(&t, &view_rows(&file, top, 10)), live);
        // One line further up, one row further down.
        let ((x, y), part) = live[0];
        assert_eq!(
            view_positions(&t, &view_rows(&file, top - 1, 10)),
            vec![((x, y + 1), part)]
        );
    }

    /// A checkpoint writes the tail anew while a split reads the old one
    /// (`pin_terminal_view_tail` keeps its bytes): that view keeps its
    /// images, and once it is loaded again the new lines have theirs.
    #[test]
    fn a_view_keeps_the_images_of_the_tail_it_was_loaded_with() {
        let mut t = terminal();
        let mut file = Vec::new();
        t.process_output(b"ab");
        show(&mut t, "");
        stream(&mut t, &mut file);
        t.write_backing_file_tail(&mut file).unwrap();
        t.scrollback_view_loaded();
        let shown = file.clone();
        let before = view_positions(&t, &view_rows(&shown, 0, 10));
        assert_eq!(before, vec![((2, 0), [0, 0, 3, 3])]);

        // Output streams after the tail; a checkpoint rewrites it.
        for n in 0..20 {
            t.process_output(format!("\r\nline {n}").as_bytes());
            stream(&mut t, &mut file);
        }
        t.write_backing_file_tail(&mut file).unwrap();
        assert_eq!(view_positions(&t, &view_rows(&shown, 0, 10)), before);

        // Loaded again, the image is in history, at the top of the file.
        t.scrollback_view_loaded();
        assert_eq!(view_positions(&t, &view_rows(&file, 0, 10)), before);
        // And the lines after the old tail map to their own rows, without
        // images.
        let n = line_of(&file, "line 5");
        assert!(view_positions(&t, &view_rows(&file, n, 10)).is_empty());
    }

    #[test]
    fn an_image_cleared_from_the_grid_leaves_the_scrollback_view_too() {
        let mut t = terminal();
        let mut file = Vec::new();
        show(&mut t, "");
        for n in 0..15 {
            t.process_output(format!("\r\nline {n}").as_bytes());
            stream(&mut t, &mut file);
        }
        t.process_output(b"\x1b[H\x1b[2J\x1b[3J");
        t.write_backing_file_tail(&mut file).unwrap();
        t.scrollback_view_loaded();
        assert!(view_positions(&t, &view_rows(&file, 0, 10)).is_empty());
    }

    /// Timing harness, not a check: a document viewer re-placing one page
    /// as it scrolls. `cargo test --release -p fresh-editor --lib
    /// re_placing_a_page_timing -- --ignored --nocapture`
    #[test]
    #[ignore]
    fn re_placing_a_page_timing() {
        let mut t = TerminalState::new(133, 40);
        let host = GraphicsHost::new();
        host.set_backend(GraphicsBackend::Kitty);
        host.set_cell_size(9, 18);
        t.set_graphics_host(host);
        t.process_output(format!("\x1b_Ga=t,f=100,i=7,q=2;{}\x1b\\", png(1197, 1746)).as_bytes());
        let place = |y: u32| {
            format!("\x1b[1;1H\x1b_Ga=p,i=7,p=1,x=0,y={y},w=1197,h=720,c=133,r=40,C=1,q=2\x1b\\")
        };
        let time = |t: &mut TerminalState, row: &dyn Fn(u32) -> u32| {
            t.process_output(place(0).as_bytes());
            let rounds = 2000;
            let start = std::time::Instant::now();
            for n in 0..rounds {
                let at = format!("\x1b[{};1H", row(n));
                t.process_output(format!("{at}{}", &place((n % 20) * 54)[6..]).as_bytes());
            }
            assert_eq!(t.image_draws().len(), 1);
            start.elapsed() / rounds
        };
        let same = time(&mut t, &|_| 1);
        let moving = time(&mut t, &|n| 1 + n % 2);
        println!("re-placing a 133x40-cell page: {same:?} in place, {moving:?} moving");
    }
}
