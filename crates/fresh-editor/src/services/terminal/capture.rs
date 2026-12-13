//! Pictures drawn by a program, for showing outside a terminal pane.
//!
//! Some programs draw a picture only into a terminal: `kitten icat` (kitty's
//! own, which reads most image formats), `chafa -f kitty`, `timg`. They ask
//! the terminal whether it shows kitty graphics and how large its cells are,
//! and send the picture with the kitty graphics protocol once it answers;
//! with no terminal they refuse to start. Fresh's terminal already answers
//! them ([`super::graphics`]), so [`capture`] runs the program in one that no
//! pane shows, waits for it to finish, and keeps what it drew: the images it
//! placed, positioned in the cells of that terminal. A buffer can then show
//! them wherever it likes (`app::buffer_images`), by the same means a
//! terminal pane shows its program's images.

use super::graphics::image::{Fit, ImageData, Rgba};
use super::graphics::{GraphicsBackend, GraphicsHost, ImageAdvertising, ImageDraw};
use super::TerminalState;
use portable_pty::CommandBuilder;
use std::io::{Read, Write};
use std::path::PathBuf;
use std::sync::mpsc;
use std::time::{Duration, Instant};

/// What a program drew: its images, positioned from the top-left of the
/// smallest rectangle of cells holding all of them, and that rectangle's
/// size.
#[derive(Debug, Clone)]
pub struct CapturedImage {
    pub draws: Vec<ImageDraw>,
    pub cols: u16,
    pub rows: u16,
    /// Drawn by a program ([`capture`]), rather than read from a file
    /// ([`load_image`]): shown only while `editor.external_image_programs`
    /// lets programs' pictures be shown.
    pub by_program: bool,
}

/// A program to run, and the terminal it runs in.
#[derive(Debug, Clone)]
pub struct CaptureRequest {
    pub command: String,
    pub args: Vec<String>,
    pub cwd: Option<PathBuf>,
    /// The terminal's size in cells: room for what the program draws.
    pub cols: u16,
    pub rows: u16,
    /// The outer terminal's cell size in pixels, which the program sizes its
    /// picture by.
    pub cell: (u16, u16),
    /// How long the program may take before it is stopped.
    pub timeout: Duration,
}

/// Output kept for an error message from a program that drew nothing.
const MAX_ERROR_CHARS: usize = 300;

/// Run the program in a terminal no pane shows and return what it drew.
/// Blocks until it exits (or times out): call it off the editor thread.
///
/// An error says why nothing was drawn: the program could not be started,
/// took too long, or finished without placing an image, in which case what
/// it printed (usually its own error) is the message.
pub fn capture(req: &CaptureRequest) -> Result<CapturedImage, String> {
    let (cols, rows) = (req.cols.max(1), req.rows.max(1));
    // A row more than the picture may take: a program that ends with a
    // newline would otherwise scroll its picture's top row away.
    let term_rows = rows.saturating_add(1);
    let (cw, ch) = req.cell;
    let (pair, _) = super::manager::open_pty(
        None,
        cols,
        term_rows,
        cols.saturating_mul(cw),
        term_rows.saturating_mul(ch),
    )?;

    let mut cmd = CommandBuilder::new(&req.command);
    cmd.args(&req.args);
    if let Some(dir) = &req.cwd {
        cmd.cwd(dir);
    }
    cmd.env("TERM", "xterm-256color");
    super::manager::find_program_on_this_machine(&mut cmd);
    let mut child = pair
        .slave
        .spawn_command(cmd)
        .map_err(|e| format!("{}: {e}", req.command))?;
    // The program holds the terminal now; with ours closed, reading ends
    // when it exits.
    drop(pair.slave);

    let mut reader = pair
        .master
        .try_clone_reader()
        .map_err(|e| format!("terminal: {e}"))?;
    let mut writer = pair
        .master
        .take_writer()
        .map_err(|e| format!("terminal: {e}"))?;
    let (tx, rx) = mpsc::channel::<Vec<u8>>();
    std::thread::spawn(move || {
        let mut buf = [0u8; 64 * 1024];
        loop {
            match reader.read(&mut buf) {
                Ok(0) | Err(_) => break,
                Ok(n) => {
                    if tx.send(buf[..n].to_vec()).is_err() {
                        break;
                    }
                }
            }
        }
    });

    // The terminal the program sees: it answers that it shows kitty
    // graphics, at the real cell size, whatever the editor draws with.
    let host = GraphicsHost::new();
    host.set_backend(GraphicsBackend::Kitty);
    host.set_advertising(ImageAdvertising::Always);
    host.set_cell_size(cw, ch);
    let mut state = TerminalState::new(cols, term_rows);
    state.set_graphics_host(host);

    let deadline = Instant::now() + req.timeout;
    let mut exited = false;
    loop {
        let now = Instant::now();
        if now >= deadline {
            stop(&mut child);
            return Err(format!(
                "{} took over {} ms; stopped",
                req.command,
                req.timeout.as_millis()
            ));
        }
        // Once the program has exited, what it wrote is in the terminal
        // already: read until it is drained.
        let wait = if exited {
            Duration::from_millis(50)
        } else {
            (deadline - now).min(Duration::from_millis(50))
        };
        match rx.recv_timeout(wait) {
            Ok(data) => {
                state.process_output(&data);
                // Its questions (graphics support, cell and window size,
                // device attributes) answered as they come.
                for reply in state.drain_pty_write_queue() {
                    #[allow(clippy::let_underscore_must_use)]
                    let _ = writer.write_all(reply.as_bytes());
                }
                #[allow(clippy::let_underscore_must_use)]
                let _ = writer.flush();
            }
            Err(mpsc::RecvTimeoutError::Disconnected) => break,
            Err(mpsc::RecvTimeoutError::Timeout) => {
                if exited {
                    break;
                }
            }
        }
        if !exited {
            exited = matches!(child.try_wait(), Ok(Some(_)));
        }
    }
    // A program still running when its output closed is done with it, and
    // so is anything it left behind.
    stop(&mut child);
    state.expire_sync();

    let draws: Vec<ImageDraw> = state
        .image_draws()
        .into_iter()
        .filter(|d| d.at.0 >= 0 && d.at.1 >= 0)
        .collect();
    if draws.is_empty() {
        let printed = state.screen_lines().join("\n");
        let printed: String = printed.trim().chars().take(MAX_ERROR_CHARS).collect();
        return Err(if printed.is_empty() {
            format!("{} drew no image", req.command)
        } else {
            printed
        });
    }
    Ok(bounded(draws))
}

/// Stop the program and everything it started, and reap it.
///
/// portable-pty starts it as the leader of a session of its own, so its
/// process group is the program and whatever it spawned: killing only the
/// program would leave a child that keeps the terminal open, and the thread
/// reading it, behind.
fn stop(child: &mut Box<dyn portable_pty::Child + Send + Sync>) {
    #[cfg(unix)]
    if let Some(pid) = child.process_id().and_then(|pid| i32::try_from(pid).ok()) {
        // Already gone (it exited and was reaped) is the only failure, and
        // fine.
        #[allow(clippy::let_underscore_must_use)]
        let _ = nix::sys::signal::killpg(
            nix::unistd::Pid::from_raw(pid),
            nix::sys::signal::Signal::SIGKILL,
        );
    }
    // Errors here mean it has exited already, which is what was wanted.
    #[allow(clippy::let_underscore_must_use)]
    let _ = child.kill();
    #[allow(clippy::let_underscore_must_use)]
    let _ = child.wait();
}

/// The largest image file [`load_image`] reads.
const MAX_IMAGE_BYTES: u64 = 64 << 20;

/// An image file as a picture, at most `cols` × `rows` cells of `cell`
/// pixels: at its own pixel size when it fits, else scaled down to fit,
/// keeping its aspect. What [`capture`] keeps of a program that shows the
/// file with `kitten icat --place {cols}x{rows}@0x0`, without running one:
/// an image a Markdown document shows, an image file opened (a plugin's
/// `loadImageFile`), or the PNG a program writes its drawing to (a formula
/// typeset by TeX, a graph laid out by Graphviz). PNG always; GIF (its
/// first frame), JPEG, WebP and BMP with the `image-formats` feature.
///
/// An error says why there is no picture: the file can't be read, is too
/// large, or is not an image of a format read here.
pub fn load_image(
    path: &std::path::Path,
    cols: u16,
    rows: u16,
    cell: (u16, u16),
) -> Result<CapturedImage, String> {
    use std::io::Read;
    let fail = |why: String| format!("{}: {why}", path.display());
    // A regular file only: a FIFO would block the read forever, and a device
    // or a /proc file reports no length and never ends. The size is checked by
    // reading at most one byte past the limit, not by trusting the metadata,
    // so a file that grows after the check is still refused.
    let meta = std::fs::metadata(path).map_err(|e| fail(e.to_string()))?;
    if !meta.is_file() {
        return Err(fail("not a regular file".into()));
    }
    let mut bytes = Vec::new();
    std::fs::File::open(path)
        .and_then(|f| f.take(MAX_IMAGE_BYTES + 1).read_to_end(&mut bytes))
        .map_err(|e| fail(e.to_string()))?;
    if bytes.len() as u64 > MAX_IMAGE_BYTES {
        return Err(fail(format!("larger than {MAX_IMAGE_BYTES} bytes")));
    }
    // Decoded only a few at a time: each may take seconds and the decoded
    // image's size in memory, and a document's images are asked for all at
    // once. Taken after the read, so a read that never ends (a hung network
    // mount) holds up only its own request.
    let _slot = DecodeSlot::take();
    image_picture(bytes, cols, rows, cell).map_err(fail)
}

/// How many [`load_image`] calls decode at once. A document can
/// show dozens of images, each of a small file that may decode to 64 MiB
/// (16 M pixels) in a second or two.
const MAX_DECODES: usize = 2;

/// One of [`MAX_DECODES`] places to decode in, held while it lives.
struct DecodeSlot;

static DECODES_BUSY: std::sync::Mutex<usize> = std::sync::Mutex::new(0);
static DECODE_FREED: std::sync::Condvar = std::sync::Condvar::new();

impl DecodeSlot {
    /// A place, once one is free.
    fn take() -> DecodeSlot {
        let mut busy = DECODES_BUSY.lock().unwrap_or_else(|e| e.into_inner());
        while *busy >= MAX_DECODES {
            busy = DECODE_FREED.wait(busy).unwrap_or_else(|e| e.into_inner());
        }
        *busy += 1;
        DecodeSlot
    }
}

impl Drop for DecodeSlot {
    fn drop(&mut self) {
        *DECODES_BUSY.lock().unwrap_or_else(|e| e.into_inner()) -= 1;
        DECODE_FREED.notify_one();
    }
}

/// The room an image's pixels are kept in, shown in `grid` cells of `cell`
/// pixels: the cells' pixels, what is drawn. A larger image is kept shrunk
/// to it, not whole (a 12-megapixel photo is 48 MB of RGBA), as a page of
/// pictures is kept while it is shown. After the font grows, a picture is
/// drawn larger than its pixels until it is read again.
fn room(grid: (u16, u16), cell: (u16, u16)) -> (u32, u32) {
    let side = |cells: u16, px: u16| u32::from(cells) * u32::from(px.max(1));
    (side(grid.0, cell.0), side(grid.1, cell.1))
}

/// `image` placed, shrunk to its [`room`] first if it is larger.
fn placed_shrunk(image: Rgba, cols: u16, rows: u16, cell: (u16, u16)) -> CapturedImage {
    // Laid out by its own size: shrunk, it fills the same cells the same way.
    let (grid, fit) = layout(image.width, image.height, cols, rows, cell);
    let (max_w, max_h) = room(grid, cell);
    let image = super::graphics::render::shrink(&image, max_w, max_h).unwrap_or(image);
    let data = ImageData::new(32, image.width, image.height, image.pixels);
    placed_as(data, grid, fit, cell)
}

/// [`load_image`] of the file's bytes.
fn image_picture(
    bytes: Vec<u8>,
    cols: u16,
    rows: u16,
    cell: (u16, u16),
) -> Result<CapturedImage, String> {
    const PNG_SIGNATURE: &[u8] = b"\x89PNG\r\n\x1a\n";
    if bytes.starts_with(PNG_SIGNATURE) {
        return png_picture(bytes, cols, rows, cell);
    }
    #[cfg(feature = "image-formats")]
    {
        let image = crate::services::image_decode::decode_rgba(
            &bytes,
            super::graphics::render::MAX_DECODED_PIXELS,
        )?;
        Ok(placed_shrunk(image, cols, rows, cell))
    }
    #[cfg(not(feature = "image-formats"))]
    {
        let _ = (cols, rows, cell);
        Err("not a PNG (this build reads no other image format)".into())
    }
}

/// A PNG's bytes as a picture, as [`image_picture`]. One that fits its
/// [`room`] is kept as it is: a kitty terminal is sent the PNG itself. A
/// larger one is decoded here, off the thread that draws, and kept shrunk:
/// kept whole, its first drawing decoded all of it and held the pixels while
/// it lived (64 MiB for a 4096x4096 PNG of a few kilobytes).
fn png_picture(
    bytes: Vec<u8>,
    cols: u16,
    rows: u16,
    cell: (u16, u16),
) -> Result<CapturedImage, String> {
    let (width, height) = {
        let reader = png::Decoder::new(std::io::Cursor::new(&bytes))
            .read_info()
            .map_err(|e| format!("not a PNG: {e}"))?;
        let info = reader.info();
        (info.width, info.height)
    };
    check_size(width, height)?;
    let png = ImageData::new(100, width, height, bytes);
    let (grid, fit) = layout(width, height, cols, rows, cell);
    let (max_w, max_h) = room(grid, cell);
    if width <= max_w && height <= max_h {
        return Ok(placed_as(png, grid, fit, cell));
    }
    let image = super::graphics::render::decode(&png)
        .ok_or_else(|| "a PNG that could not be decoded".to_string())?;
    Ok(placed_shrunk(image, cols, rows, cell))
}

/// An image too empty or too large to draw.
fn check_size(width: u32, height: u32) -> Result<(), String> {
    if width == 0 || height == 0 {
        return Err("an empty image".into());
    }
    // Over the decode limit a sixel or half-block terminal could draw nothing
    // in the rows the picture holds, and the workspace server refuses it.
    if u64::from(width) * u64::from(height) > super::graphics::render::MAX_DECODED_PIXELS {
        return Err(format!("{width}x{height} is too large to draw"));
    }
    Ok(())
}

/// The cells a `width` × `height` pixel image takes, given at most `cols` ×
/// `rows` cells of `cell` pixels, and how it is fitted to them: at its own
/// size if that fits, else as large as fits, keeping its aspect.
fn layout(width: u32, height: u32, cols: u16, rows: u16, cell: (u16, u16)) -> ((u16, u16), Fit) {
    let (cols, rows) = (u32::from(cols.max(1)), u32::from(rows.max(1)));
    let (cw, ch) = (u32::from(cell.0.max(1)), u32::from(cell.1.max(1)));
    let natural = (width.div_ceil(cw), height.div_ceil(ch));
    let (grid, fit) = if natural.0 <= cols && natural.1 <= rows {
        (natural, Fit::Natural)
    } else if u64::from(width) * u64::from(rows * ch) >= u64::from(height) * u64::from(cols * cw) {
        // The width binds: as wide as the room, the height following.
        let h = (u64::from(height) * u64::from(cols * cw)).div_ceil(u64::from(width));
        (
            (cols, (h.div_ceil(u64::from(ch)) as u32).clamp(1, rows)),
            Fit::Width,
        )
    } else {
        let w = (u64::from(width) * u64::from(rows * ch)).div_ceil(u64::from(height));
        (
            ((w.div_ceil(u64::from(cw)) as u32).clamp(1, cols), rows),
            Fit::Height,
        )
    };
    ((grid.0 as u16, grid.1 as u16), fit)
}

/// `data` shown in `grid` cells, fitted to them by `fit`.
fn placed_as(data: ImageData, grid: (u16, u16), fit: Fit, cell: (u16, u16)) -> CapturedImage {
    let (width, height) = (data.width, data.height);
    let draw = ImageDraw {
        image: std::sync::Arc::new(data),
        placement: 1,
        grid,
        src: [0, 0, width, height],
        part: [0, 0, grid.0, grid.1],
        at: (0, 0),
        z: 0,
        offset: (0, 0),
        fit,
        placeholder: false,
        laid_out_cell: cell,
    };
    CapturedImage {
        draws: vec![draw],
        cols: grid.0,
        rows: grid.1,
        by_program: false,
    }
}

/// The draws moved to the top-left of the rectangle that holds them all,
/// and its size.
fn bounded(mut draws: Vec<ImageDraw>) -> CapturedImage {
    let x0 = draws.iter().map(|d| d.at.0).min().unwrap_or(0);
    let y0 = draws.iter().map(|d| d.at.1).min().unwrap_or(0);
    let mut cols = 0i32;
    let mut rows = 0i32;
    for d in &mut draws {
        d.at = (d.at.0 - x0, d.at.1 - y0);
        cols = cols.max(d.at.0 + i32::from(d.part[2]));
        rows = rows.max(d.at.1 + i32::from(d.part[3]));
    }
    CapturedImage {
        draws,
        cols: cols.clamp(0, i32::from(u16::MAX)) as u16,
        rows: rows.clamp(0, i32::from(u16::MAX)) as u16,
        by_program: true,
    }
}

#[cfg(test)]
mod png_tests {
    use super::*;

    fn png(width: u32, height: u32) -> Vec<u8> {
        let mut out = Vec::new();
        let mut enc = png::Encoder::new(&mut out, width, height);
        enc.set_color(png::ColorType::Rgba);
        enc.set_depth(png::BitDepth::Eight);
        let mut w = enc.write_header().unwrap();
        w.write_image_data(&vec![255; (width * height * 4) as usize])
            .unwrap();
        drop(w);
        out
    }

    #[test]
    fn a_png_that_fits_is_shown_at_its_own_size() {
        let p = png_picture(png(25, 30), 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (3, 2));
        let d = &p.draws[0];
        assert_eq!(d.fit, Fit::Natural);
        assert_eq!(d.image.format, 100);
        assert_eq!((d.image.width, d.image.height), (25, 30));
        assert_eq!(d.part, [0, 0, 3, 2]);
    }

    #[test]
    fn a_wide_png_is_scaled_to_the_width_it_has() {
        // 400x40 px in 10 columns of 10x20: 100 px wide, so 10 px tall.
        let p = png_picture(png(400, 40), 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (10, 1));
        assert_eq!(p.draws[0].fit, Fit::Width);
        // Larger than its cells (100x20 px): decoded, and kept so.
        let d = &p.draws[0];
        assert_eq!(
            (d.image.format, d.image.width, d.image.height),
            (32, 100, 10)
        );
        assert_eq!(d.src, [0, 0, 100, 10]);
    }

    #[test]
    fn a_tall_png_is_scaled_to_the_rows_it_has() {
        // 40x400 px in 5 rows of 10x20: 100 px tall, so 10 px wide.
        let p = png_picture(png(40, 400), 10, 5, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (1, 5));
        assert_eq!(p.draws[0].fit, Fit::Height);
    }

    /// GIF, JPEG, WebP and BMP files are decoded in-process, to RGBA, and
    /// placed as a PNG is: here 25x30 px in cells of 10x20 is 3x2 cells.
    #[cfg(feature = "image-formats")]
    #[test]
    fn other_image_formats_are_decoded_to_rgba() {
        use crate::services::image_decode::fixtures;
        for &(format, kind) in fixtures::ALL {
            let bytes = fixtures::solid(kind, 25, 30, [200, 40, 10]);
            let p = image_picture(bytes, 10, 10, (10, 20))
                .unwrap_or_else(|e| panic!("{format:?}: {e}"));
            assert_eq!((p.cols, p.rows), (3, 2), "{format:?}");
            let data = &p.draws[0].image;
            assert_eq!((data.format, data.width, data.height), (32, 25, 30));
            assert_eq!(data.bytes.len(), 25 * 30 * 4);
            // The color survives (JPEG within its loss).
            assert!(data.bytes[0] > 150 && data.bytes[1] < 90, "{format:?}");
        }
    }

    /// A decoded image is kept no larger than the cells it takes: 400x300
    /// px in 10 columns of 10x20 px takes 10x4 cells, so 100x75.
    #[cfg(feature = "image-formats")]
    #[test]
    fn a_large_decoded_image_is_kept_at_its_cells_size() {
        use crate::services::image_decode::fixtures;
        let (_, bmp) = fixtures::ALL
            .iter()
            .find(|(name, _)| *name == "bmp")
            .unwrap();
        let bytes = fixtures::solid(*bmp, 400, 300, [1, 2, 3]);
        let p = image_picture(bytes, 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (10, 4));
        let d = &p.draws[0];
        assert_eq!((d.image.width, d.image.height), (100, 75));
        assert_eq!(d.src, [0, 0, 100, 75]);
        assert_eq!(d.grid, (10, 4));
        assert_eq!(d.fit, Fit::Width);
    }

    /// A PNG whose header claims 2^31 - 1 pixels a side (the most PNG
    /// allows) is refused from its header: nothing is decoded or kept.
    #[test]
    fn a_png_claiming_an_absurd_size_is_refused_from_its_header() {
        let mut bytes = png(16, 16);
        let i = bytes.windows(4).position(|w| w == b"IHDR").unwrap();
        bytes[i + 4..i + 12].copy_from_slice(&[0x7f, 0xff, 0xff, 0xff, 0x7f, 0xff, 0xff, 0xff]);
        // The chunk's CRC (over its type and data), or the header is
        // rejected as corrupt rather than as too large.
        let crc = !bytes[i..i + 17].iter().fold(!0u32, |mut crc, &byte| {
            crc ^= u32::from(byte);
            for _ in 0..8 {
                crc = (crc >> 1) ^ (0xedb8_8320 & 0u32.wrapping_sub(crc & 1));
            }
            crc
        });
        bytes[i + 17..i + 21].copy_from_slice(&crc.to_be_bytes());
        // The png crate's own limits refuse it as it reads the header.
        let why = image_picture(bytes, 10, 10, (10, 20)).err().unwrap();
        assert!(why.contains("limits") || why.contains("too large"), "{why}");
    }

    /// However many ask at once, at most `MAX_DECODES` decode together.
    #[test]
    fn only_a_few_decode_at_once() {
        use std::sync::atomic::{AtomicUsize, Ordering};
        static NOW: AtomicUsize = AtomicUsize::new(0);
        static MOST: AtomicUsize = AtomicUsize::new(0);
        let threads: Vec<_> = (0..8)
            .map(|_| {
                std::thread::spawn(|| {
                    let _slot = DecodeSlot::take();
                    let n = NOW.fetch_add(1, Ordering::SeqCst) + 1;
                    MOST.fetch_max(n, Ordering::SeqCst);
                    std::thread::sleep(std::time::Duration::from_millis(20));
                    NOW.fetch_sub(1, Ordering::SeqCst);
                })
            })
            .collect();
        for t in threads {
            t.join().unwrap();
        }
        let most = MOST.load(Ordering::SeqCst);
        assert!((1..=MAX_DECODES).contains(&most), "{most} at once");
    }

    #[test]
    fn a_png_is_kept_as_it_is() {
        let p = image_picture(png(25, 30), 10, 10, (10, 20)).unwrap();
        assert_eq!(p.draws[0].image.format, 100);
    }

    #[test]
    fn what_is_no_image_says_so() {
        let why =
            image_picture(b"plain text, not a picture".to_vec(), 10, 10, (10, 20)).unwrap_err();
        assert!(why.contains("not a"), "{why}");
    }

    #[test]
    fn what_is_not_a_png_says_so() {
        assert!(png_picture(b"GIF89a".to_vec(), 10, 10, (10, 20))
            .unwrap_err()
            .contains("not a PNG"));
        let missing = std::path::Path::new("/nonexistent/fresh-test.png");
        assert!(load_image(missing, 10, 10, (10, 20)).is_err());
    }

    #[test]
    fn a_png_file_is_read_and_anything_but_a_regular_file_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        let file = dir.path().join("p.png");
        std::fs::write(&file, png(25, 30)).unwrap();
        let p = load_image(&file, 10, 10, (10, 20)).unwrap();
        assert_eq!((p.cols, p.rows), (3, 2));
        assert!(!p.by_program);

        let why = load_image(dir.path(), 10, 10, (10, 20)).unwrap_err();
        assert!(why.contains("not a regular file"), "{why}");
        #[cfg(unix)]
        {
            // A device reports no length and never ends.
            let why = load_image(std::path::Path::new("/dev/zero"), 10, 10, (10, 20)).unwrap_err();
            assert!(why.contains("not a regular file"), "{why}");
        }
    }
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    fn request(script: &str) -> CaptureRequest {
        CaptureRequest {
            command: "sh".into(),
            args: vec!["-c".into(), script.into()],
            cwd: None,
            cols: 20,
            rows: 10,
            cell: (10, 20),
            timeout: Duration::from_secs(20),
        }
    }

    #[test]
    fn a_program_that_places_an_image_is_captured() {
        // 2×2 red pixels over 4×2 cells, two rows down and three across.
        let image = capture(&request(
            "printf '\\n\\n   \\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;/wAA/wAA/wAA/wAA\\033\\\\'",
        ))
        .unwrap();
        assert_eq!((image.cols, image.rows), (4, 2));
        assert_eq!(image.draws.len(), 1);
        assert_eq!(image.draws[0].at, (0, 0));
        assert_eq!(image.draws[0].grid, (4, 2));
    }

    #[test]
    fn a_program_that_asks_first_is_answered() {
        // As kitten icat does: ask whether kitty graphics are shown (and end
        // with a device attributes query, which every terminal answers),
        // and draw only once the answer is read.
        let script = "stty raw -echo; \
            printf '\\033_Gi=31,s=1,v=1,a=q,t=d,f=24;AAAA\\033\\\\\\033[c'; \
            answer=$(dd bs=1 count=12 2>/dev/null); \
            case \"$answer\" in *OK*) printf '\\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;/wAA/wAA/wAA/wAA\\033\\\\';; esac";
        let image = capture(&request(script)).unwrap();
        assert_eq!((image.cols, image.rows), (4, 2));
    }

    /// kitty's own image tool, where it is installed: it asks before it
    /// draws, and fits the picture in the cells `--place` gives it.
    #[test]
    fn kitten_icat_is_captured_where_installed() {
        let found = std::env::var_os("PATH").is_some_and(|path| {
            std::env::split_paths(&path).any(|dir| dir.join("kitten").is_file())
        });
        if !found {
            eprintln!("kitten not installed; skipped");
            return;
        }
        // An 8-bit PNG, twice as wide as tall: kitty 0.32's icat panics
        // scaling a 16-bit one.
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("picture.png");
        let mut encoder = png::Encoder::new(std::fs::File::create(&path).unwrap(), 80, 40);
        encoder.set_color(png::ColorType::Rgb);
        encoder.set_depth(png::BitDepth::Eight);
        let mut writer = encoder.write_header().unwrap();
        writer.write_image_data(&[200u8; 80 * 40 * 3]).unwrap();
        writer.finish().unwrap();
        let picture = path.to_string_lossy().into_owned();
        let image = capture(&CaptureRequest {
            command: "kitten".into(),
            args: vec![
                "icat".into(),
                "--place".into(),
                "20x10@0x0".into(),
                "--transfer-mode=stream".into(),
                "--stdin=no".into(),
                picture,
            ],
            ..request("")
        })
        .unwrap();
        // 10×20 px cells: 80×40 px is 8×2 cells, scaled up to fit 20×10
        // or left as is; either way within it, twice as wide as tall in
        // pixels.
        assert!(image.cols <= 20 && image.rows <= 10, "{image:?}");
        assert_eq!(
            u32::from(image.cols) * 10,
            u32::from(image.rows) * 20 * 2,
            "{image:?}"
        );
    }

    #[test]
    fn a_program_that_draws_nothing_says_why() {
        let err = capture(&request("echo 'Error: no such file'")).unwrap_err();
        assert_eq!(err, "Error: no such file");
        let err = capture(&CaptureRequest {
            command: "fresh-no-such-program".into(),
            args: Vec::new(),
            ..request("")
        })
        .unwrap_err();
        assert!(err.contains("fresh-no-such-program"), "{err}");
    }

    #[test]
    fn a_program_that_never_finishes_is_stopped() {
        let err = capture(&CaptureRequest {
            timeout: Duration::from_millis(300),
            ..request("sleep 30")
        })
        .unwrap_err();
        assert!(err.contains("took over"), "{err}");
    }
}
