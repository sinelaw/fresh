//! Pictures a program draws, for a client that shows them itself (the web
//! client's `captureProgramImage`).
//!
//! The editor runs such a program — `kitten icat`, `chafa -f kitty`, `timg`
//! — in a terminal no pane shows and keeps what it drew with the kitty
//! graphics protocol (`services::terminal::capture`, `app::buffer_images`).
//! The server runs it the same way, on its own computer as a plugin's
//! `spawnHostProcess` runs (`proc.run` with `host`), under the same
//! switches: the editor's `external_image_programs`, the workspace trusted
//! here, and the host's Workspace Trust for the command. What it drew is
//! painted into one picture of its cells by the editor's own fitting
//! (`graphics::render::pixels`), sent as a PNG.

use crate::config::Config;
use crate::services::terminal::capture::{self, CaptureRequest, CapturedImage};
use crate::services::terminal::graphics::render;
use crate::workspace_server::host::error::{err, Code};
use crate::workspace_server::host::workspace::Workspace;
use crate::workspace_server::protocol::msg;
use anyhow::Result;
use base64::Engine;

/// The largest picture sent, in pixels: what the editor decodes at most.
const MAX_PIXELS: u64 = 16 << 20;

/// `image.capture`: run the program and send what it drew.
pub fn capture(
    s: &Workspace,
    config: &Config,
    r: msg::ImageCapture,
) -> Result<msg::CapturedPicture> {
    if !config.editor.external_image_programs {
        return Err(err(
            Code::Failed,
            "images in buffers are turned off (editor.external_image_programs)",
        ));
    }
    // (The editor's own switch for its programs' images: off, they are
    // shown nowhere.)
    if !config.terminal.kitty_graphics {
        return Err(err(
            Code::Failed,
            "images are turned off (terminal.graphics)",
        ));
    }
    if !s.runs_host_programs() {
        return Err(err(
            Code::Untrusted,
            "workspace is restricted: trust it to run processes, terminals and language servers",
        ));
    }
    // Where `proc.run` with `host` runs it.
    let cwd = s.ws.host_cwd(r.cwd.as_deref());
    if let crate::services::workspace_trust::SpawnDecision::Deny(reason) =
        s.ws.authority
            .editor()
            .workspace_trust
            .decide(&r.program, cwd.as_deref())
    {
        return Err(err(Code::Untrusted, reason));
    }
    let cell = (r.cell[0].max(1), r.cell[1].max(1));
    let (cols, rows) = (r.cols.max(1), r.rows.max(1));
    if u64::from(cols) * u64::from(cell.0) * u64::from(rows) * u64::from(cell.1) > MAX_PIXELS {
        return Err(err(
            Code::TooLarge,
            "image.capture: the cells asked for are too large a picture",
        ));
    }
    let image = capture::capture(&CaptureRequest {
        command: r.program,
        args: r.args,
        cwd: cwd.map(std::path::PathBuf::from),
        cols,
        rows,
        cell,
        timeout: crate::app::buffer_images::CAPTURE_TIMEOUT,
    })
    .map_err(|why| err(Code::Failed, why))?;
    picture(&image, cell).ok_or_else(|| err(Code::Failed, "the picture drawn does not decode"))
}

/// `image.load`: an image file on this computer, sent as a picture of its
/// cells, as `image.capture` sends what a program drew. No program runs, so
/// only the switch for showing programs' images has a say.
pub fn load(config: &Config, r: msg::ImageLoad) -> Result<msg::CapturedPicture> {
    if !config.terminal.kitty_graphics {
        return Err(err(
            Code::Failed,
            "images are turned off (terminal.graphics)",
        ));
    }
    let cell = (r.cell[0].max(1), r.cell[1].max(1));
    let (cols, rows) = (r.cols.max(1), r.rows.max(1));
    if u64::from(cols) * u64::from(cell.0) * u64::from(rows) * u64::from(cell.1) > MAX_PIXELS {
        return Err(err(
            Code::TooLarge,
            "image.load: the cells asked for are too large a picture",
        ));
    }
    let image = crate::services::terminal::image_file::load_image(
        std::path::Path::new(&r.path),
        cols,
        rows,
        cell,
    )
    .map_err(|why| err(Code::Failed, why))?;
    picture(&image, cell).ok_or_else(|| err(Code::Failed, "the image does not decode"))
}

/// The captured image's cells painted into one picture, `cell` pixels a
/// cell, each draw over those under it (by its stacking), as a PNG. None
/// when nothing in it decodes.
pub fn picture(image: &CapturedImage, cell: (u16, u16)) -> Option<msg::CapturedPicture> {
    let (cw, ch) = (u32::from(cell.0), u32::from(cell.1));
    let (width, height) = (u32::from(image.cols) * cw, u32::from(image.rows) * ch);
    if width == 0 || height == 0 {
        return None;
    }
    let mut canvas = vec![0u8; width as usize * height as usize * 4];
    let mut draws: Vec<_> = image.draws.iter().collect();
    draws.sort_by_key(|d| d.z);
    let mut drawn = false;
    for d in draws {
        let Some(px) = render::pixels(d, cell) else {
            continue;
        };
        drawn = true;
        let (pw, ph) = (u32::from(d.part[2]) * cw, u32::from(d.part[3]) * ch);
        let (x0, y0) = (
            i64::from(d.at.0) * i64::from(cw),
            i64::from(d.at.1) * i64::from(ch),
        );
        for y in 0..ph {
            let cy = y0 + i64::from(y);
            if cy < 0 || cy >= i64::from(height) {
                continue;
            }
            for x in 0..pw {
                let cx = x0 + i64::from(x);
                if cx < 0 || cx >= i64::from(width) {
                    continue;
                }
                let s = ((y * pw + x) * 4) as usize;
                let t = ((cy as u64 * u64::from(width) + cx as u64) * 4) as usize;
                over(&mut canvas[t..t + 4], &px[s..s + 4]);
            }
        }
    }
    if !drawn {
        return None;
    }
    let mut png_bytes = Vec::new();
    {
        let mut enc = png::Encoder::new(&mut png_bytes, width, height);
        enc.set_color(png::ColorType::Rgba);
        enc.set_depth(png::BitDepth::Eight);
        let mut w = enc.write_header().ok()?;
        w.write_image_data(&canvas).ok()?;
    }
    Some(msg::CapturedPicture {
        cols: image.cols,
        rows: image.rows,
        width,
        height,
        png64: base64::engine::general_purpose::STANDARD.encode(png_bytes),
    })
}

/// Pixel `src` (RGBA, straight alpha) drawn over `dst`.
fn over(dst: &mut [u8], src: &[u8]) {
    let sa = u32::from(src[3]);
    if sa == 0 {
        return;
    }
    if sa == 255 {
        dst.copy_from_slice(src);
        return;
    }
    let da = u32::from(dst[3]);
    let out_a = sa + da * (255 - sa) / 255;
    if out_a == 0 {
        return;
    }
    for i in 0..3 {
        let c = (u32::from(src[i]) * sa + u32::from(dst[i]) * da * (255 - sa) / 255) / out_a;
        dst[i] = c.min(255) as u8;
    }
    dst[3] = out_a.min(255) as u8;
}

#[cfg(all(test, unix))]
mod tests {
    use super::*;

    /// A program that places 2×2 red pixels over 4×2 cells, two rows down
    /// and three across, captured as the server captures it, then painted.
    fn red_square() -> CapturedImage {
        capture::capture(&CaptureRequest {
            command: "sh".into(),
            args: vec![
                "-c".into(),
                "printf '\\n\\n   \\033_Ga=T,f=24,s=2,v=2,c=4,r=2,q=2;/wAA/wAA/wAA/wAA\\033\\\\'"
                    .into(),
            ],
            cwd: None,
            cols: 20,
            rows: 10,
            cell: (10, 20),
            timeout: std::time::Duration::from_secs(20),
        })
        .unwrap()
    }

    #[test]
    fn a_captured_image_is_one_png_of_its_cells() {
        let pic = picture(&red_square(), (5, 6)).unwrap();
        assert_eq!((pic.cols, pic.rows), (4, 2));
        assert_eq!((pic.width, pic.height), (20, 12));
        let bytes = base64::engine::general_purpose::STANDARD
            .decode(&pic.png64)
            .unwrap();
        let decoder = png::Decoder::new(std::io::Cursor::new(bytes));
        let mut reader = decoder.read_info().unwrap();
        let mut buf = vec![0; reader.output_buffer_size().unwrap()];
        let info = reader.next_frame(&mut buf).unwrap();
        assert_eq!((info.width, info.height), (20, 12));
        // Stretched over its cells: red in the middle.
        let mid = ((6 * 20 + 10) * 4) as usize;
        assert_eq!(&buf[mid..mid + 4], &[255, 0, 0, 255]);
    }

    #[test]
    fn over_blends_by_alpha() {
        let mut dst = [0, 0, 255, 255];
        over(&mut dst, &[255, 0, 0, 0]);
        assert_eq!(dst, [0, 0, 255, 255]);
        over(&mut dst, &[255, 0, 0, 255]);
        assert_eq!(dst, [255, 0, 0, 255]);
        let mut clear = [0, 0, 0, 0];
        over(&mut clear, &[10, 20, 30, 128]);
        assert_eq!(clear, [10, 20, 30, 128]);
    }
}
