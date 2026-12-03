//! Kitty graphics commands: parsing the program's control data, loading the
//! image it transmits, and encoding commands for an outer kitty terminal.

use super::image::ImageData;
use base64::Engine as _;

/// Largest file (or shared memory object) a transmission may name.
const MAX_FILE_BYTES: u64 = 64 << 20;
/// Largest image, in bytes of pixels or of PNG once inflated.
const MAX_IMAGE_BYTES: u64 = 64 << 20;

pub(super) type Result<T> = std::result::Result<T, String>;

/// A parsed graphics command's control data. Numbers default to 0 and
/// letters to their protocol defaults.
#[derive(Debug, Clone, Default)]
pub(crate) struct Command {
    /// `a`; `None` when absent, as on a continuation chunk.
    pub(super) action: Option<u8>,
    pub(super) medium: Option<u8>,
    pub(super) format: Option<u32>,
    pub(super) compression: Option<u8>,
    pub(super) s: u32,
    pub(super) v: u32,
    pub(super) size: u32,
    pub(super) offset: u32,
    pub(super) i: u32,
    pub(super) number: u32,
    pub(super) p: u32,
    pub(super) q: u32,
    pub(super) more: bool,
    pub(super) x: u32,
    pub(super) y: u32,
    pub(super) w: u32,
    pub(super) h: u32,
    pub(super) c: u32,
    pub(super) r: u32,
    pub(super) no_cursor_move: bool,
    pub(super) unicode: bool,
    pub(super) z: i32,
    pub(super) x_offset: u32,
    pub(super) y_offset: u32,
    pub(super) parent_image: u32,
    pub(super) parent_p: u32,
    pub(super) h_offset: i32,
    pub(super) v_offset: i32,
    pub(super) delete: Option<u8>,
    pub(super) feature: Option<u8>,
}

impl Command {
    /// Parse `<control>[;<payload>]`, returning the command and the payload.
    pub(crate) fn parse(raw: &[u8]) -> (Self, &[u8]) {
        let (control, payload) = match raw.iter().position(|&b| b == b';') {
            Some(k) => (&raw[..k], &raw[k + 1..]),
            None => (raw, &raw[raw.len()..]),
        };
        let mut cmd = Self::default();
        for pair in control.split(|&b| b == b',') {
            let Some(eq) = pair.iter().position(|&b| b == b'=') else {
                continue;
            };
            let (key, value) = (&pair[..eq], &pair[eq + 1..]);
            let [key] = key else { continue };
            let letter = value.first().copied().filter(|_| value.len() == 1);
            let num = std::str::from_utf8(value)
                .ok()
                .and_then(|s| s.parse::<i64>().ok());
            let unum = num.and_then(|n| u32::try_from(n).ok()).unwrap_or(0);
            let signed = num.and_then(|n| i32::try_from(n).ok()).unwrap_or(0);
            match key {
                b'a' => cmd.action = letter,
                b't' => cmd.medium = letter,
                b'f' => cmd.format = num.and_then(|n| u32::try_from(n).ok()),
                b'o' => cmd.compression = letter,
                b's' => cmd.s = unum,
                b'v' => cmd.v = unum,
                b'S' => cmd.size = unum,
                b'O' => cmd.offset = unum,
                b'i' => cmd.i = unum,
                b'I' => cmd.number = unum,
                b'p' => cmd.p = unum,
                b'q' => cmd.q = unum,
                b'm' => cmd.more = unum == 1,
                b'x' => cmd.x = unum,
                b'y' => cmd.y = unum,
                b'w' => cmd.w = unum,
                b'h' => cmd.h = unum,
                b'c' => cmd.c = unum,
                b'r' => cmd.r = unum,
                b'C' => cmd.no_cursor_move = unum == 1,
                b'U' => cmd.unicode = unum == 1,
                b'z' => cmd.z = signed,
                b'X' => cmd.x_offset = unum,
                b'Y' => cmd.y_offset = unum,
                b'P' => cmd.parent_image = unum,
                b'Q' => cmd.parent_p = unum,
                b'H' => cmd.h_offset = signed,
                b'V' => cmd.v_offset = signed,
                b'd' => cmd.delete = letter,
                b'e' => cmd.feature = letter,
                _ => {}
            }
        }
        (cmd, payload)
    }

    pub(super) fn format(&self) -> u32 {
        self.format.unwrap_or(32)
    }
}

/// One graphics command for an outer kitty terminal: control data plus a
/// base64 payload, split into chunks of at most 4096 bytes.
pub fn kitty_command(control: &str, payload: &[u8]) -> Vec<u8> {
    const CHUNK: usize = 4096;
    let mut out = Vec::with_capacity(payload.len() + 64);
    if payload.len() <= CHUNK {
        out.extend_from_slice(b"\x1b_G");
        out.extend_from_slice(control.as_bytes());
        if !payload.is_empty() {
            out.push(b';');
            out.extend_from_slice(payload);
        }
        out.extend_from_slice(b"\x1b\\");
        return out;
    }
    let mut chunks = payload.chunks(CHUNK).peekable();
    let mut first = true;
    while let Some(chunk) = chunks.next() {
        let more = u8::from(chunks.peek().is_some());
        out.extend_from_slice(b"\x1b_G");
        if first {
            out.extend_from_slice(control.as_bytes());
            out.extend_from_slice(format!(",m={more}").as_bytes());
            first = false;
        } else {
            out.extend_from_slice(format!("m={more},q=2").as_bytes());
        }
        out.push(b';');
        out.extend_from_slice(chunk);
        out.extend_from_slice(b"\x1b\\");
    }
    out
}

/// The commands that put `image` on an outer kitty terminal as image `id`.
///
/// Raw pixels go compressed (`o=z`) when that is smaller
/// ([`ImageData::compressed`]): a page of a document viewer is 8 MB of RGBA,
/// 11 MB as base64, and writing that to the terminal held up the frame for
/// tens of milliseconds.
pub fn kitty_transmit(image: &ImageData, id: u32) -> Vec<u8> {
    let mut control = format!("a=t,q=2,i={id},t=d,f={}", image.format);
    if image.format != 100 {
        control.push_str(&format!(",s={},v={}", image.width, image.height));
    }
    let data = match image.compressed() {
        Some(z) => {
            control.push_str(",o=z");
            z
        }
        None => &image.bytes,
    };
    let payload = base64::engine::general_purpose::STANDARD.encode(data);
    kitty_command(&control, payload.as_bytes())
}

/// The pixel size in a PNG's header.
fn png_size(bytes: &[u8]) -> Option<(u32, u32)> {
    if bytes.get(..8)? != b"\x89PNG\r\n\x1a\n" || bytes.get(12..16)? != b"IHDR" {
        return None;
    }
    let width = u32::from_be_bytes(bytes.get(16..20)?.try_into().ok()?);
    let height = u32::from_be_bytes(bytes.get(20..24)?.try_into().ok()?);
    Some((width, height))
}

/// Turn a transmission's payload into an image. Files are read here: the
/// outer terminal may be on another machine, and the data is needed anyway
/// to draw it any other way.
/// A transmission's data as its chunks arrive. Sent directly (`t=d`), it is
/// base64 decoded chunk by chunk as kitty does, so a client that encodes
/// each chunk on its own (padding in mid-stream) is understood, and only the
/// decoded bytes are kept. Otherwise it is a path or name, kept as sent.
#[derive(Debug, Default)]
pub(super) struct Payload {
    direct: bool,
    bytes: Vec<u8>,
    /// Base64 characters short of a whole group, for the next chunk.
    carry: Vec<u8>,
    bad: bool,
}

impl Payload {
    pub(super) fn new(cmd: &Command) -> Self {
        Self {
            direct: cmd.medium.unwrap_or(b'd') == b'd',
            ..Self::default()
        }
    }

    /// The data of a command sent in one piece.
    pub(super) fn whole(cmd: &Command, chunk: &[u8]) -> Self {
        let mut payload = Self::new(cmd);
        payload.push(chunk);
        payload
    }

    pub(super) fn push(&mut self, chunk: &[u8]) {
        if !self.direct {
            self.bytes.extend_from_slice(chunk);
            return;
        }
        if self.bad {
            return;
        }
        let mut text = std::mem::take(&mut self.carry);
        text.extend(chunk.iter().copied().filter(|b| !b.is_ascii_whitespace()));
        let whole = text.len() / 4 * 4;
        self.carry = text.split_off(whole);
        if base64::engine::general_purpose::STANDARD
            .decode_vec(&text, &mut self.bytes)
            .is_err()
        {
            self.bad = true;
        }
    }

    /// How much is held: what a transmission's size limit counts.
    pub(super) fn len(&self) -> usize {
        self.bytes.len() + self.carry.len()
    }

    /// The decoded data of a direct transmission.
    fn decoded(mut self) -> Result<Vec<u8>> {
        if !self.carry.is_empty() && !self.bad {
            // The end of unpadded data.
            if base64::engine::general_purpose::STANDARD_NO_PAD
                .decode_vec(&self.carry, &mut self.bytes)
                .is_err()
            {
                self.bad = true;
            }
        }
        if self.bad {
            return Err("EINVAL:bad base64 data".into());
        }
        Ok(self.bytes)
    }
}

/// [`load_payload`] for a command sent in one piece.
#[cfg(test)]
pub(super) fn load(cmd: &Command, payload: &[u8], local_media: bool) -> Result<ImageData> {
    load_payload(cmd, Payload::whole(cmd, payload), local_media)
}

/// The image a transmission (or query) carries.
pub(super) fn load_payload(
    cmd: &Command,
    payload: Payload,
    local_media: bool,
) -> Result<ImageData> {
    let format = cmd.format();
    if !matches!(format, 24 | 32 | 100) {
        return Err("EINVAL:unsupported format".into());
    }
    if cmd.compression.is_some_and(|o| o != b'z') {
        return Err("EINVAL:unsupported compression".into());
    }
    let medium = cmd.medium.unwrap_or(b'd');
    if medium != b'd' && !local_media {
        // The program runs elsewhere (over SSH, in a container): the paths
        // and shared memory it names are not this machine's.
        return Err("EBADF:Failed to read image file".into());
    }
    let bytes = match medium {
        b'd' => payload.decoded()?,
        b'f' | b't' => {
            read_image_file(cmd, &payload.bytes).ok_or("EBADF:Failed to read image file")?
        }
        b's' => read_shared_memory(cmd, &payload.bytes).map_err(|why| {
            tracing::debug!("terminal image: shared memory not read: {why}");
            "EBADF:Failed to read image file".to_string()
        })?,
        _ => return Err("EBADF:Failed to read image file".into()),
    };
    if bytes.is_empty() {
        return Err("ENODATA:no image data".into());
    }
    // The size the data must inflate to (raw pixels), or at most (PNG).
    let need = if format == 100 {
        None
    } else {
        if cmd.s == 0 || cmd.v == 0 {
            return Err("EINVAL:missing image size".into());
        }
        let bpp = if format == 24 { 3 } else { 4 };
        let need = u64::from(cmd.s)
            .checked_mul(u64::from(cmd.v))
            .and_then(|n| n.checked_mul(bpp))
            .filter(|&n| n <= MAX_IMAGE_BYTES)
            .ok_or("EFBIG:image too large")?;
        Some(need as usize)
    };
    // Compressed data is inflated once, here, within the limit — never
    // again downstream, and never past what the image can need.
    let bytes = if cmd.compression == Some(b'z') {
        let limit = need.unwrap_or(MAX_IMAGE_BYTES as usize);
        super::zlib::decompress(&bytes, limit).ok_or("EINVAL:bad or oversized compressed data")?
    } else {
        bytes
    };
    let (width, height) = match need {
        None => png_size(&bytes).ok_or("EINVAL:not a PNG image")?,
        Some(need) => {
            if bytes.len() < need {
                return Err("ENODATA:insufficient image data".into());
            }
            (cmd.s, cmd.v)
        }
    };
    if width == 0 || height == 0 {
        return Err("EINVAL:empty image".into());
    }
    Ok(ImageData::new(format, width, height, bytes))
}

/// Read up to `cmd.size` bytes (all, when 0) from `cmd.offset` of an open
/// regular file, at most [`MAX_FILE_BYTES`] of them: a small part of a large
/// file is fine, as in kitty.
fn read_slice(file: &mut std::fs::File, cmd: &Command) -> Option<Vec<u8>> {
    use std::io::{Read, Seek, SeekFrom};
    let meta = file.metadata().ok()?;
    if !meta.is_file() {
        return None;
    }
    let available = meta.len().saturating_sub(u64::from(cmd.offset));
    let limit = if cmd.size != 0 {
        u64::from(cmd.size).min(available)
    } else {
        available
    };
    if limit > MAX_FILE_BYTES {
        return None;
    }
    if cmd.offset != 0 {
        file.seek(SeekFrom::Start(u64::from(cmd.offset))).ok()?;
    }
    let mut bytes = Vec::new();
    file.take(limit).read_to_end(&mut bytes).ok()?;
    Some(bytes)
}

/// Whether a transmission may read the file at `real` (a canonical path):
/// not under `/proc`, `/sys` or `/dev`, except `/dev/shm`, where programs put
/// the temporary files they hand over (`t=t`).
fn readable_path(real: &std::path::Path) -> bool {
    !["/proc", "/sys", "/dev"]
        .iter()
        .any(|p| real.starts_with(p))
        || real.starts_with("/dev/shm")
}

/// Read the file a `t=f` / `t=t` transmission names, with the protocol's
/// safety rules: a regular file, not under `/proc`, `/sys` or `/dev`; a
/// temporary file is deleted afterwards only from a temp directory and when
/// its path contains `tty-graphics-protocol`.
///
/// The file is opened without blocking and without following a symlink, and
/// checked on the open descriptor: a FIFO swapped in after the path was
/// checked must not stall the terminal (the read happens with it locked).
fn read_image_file(cmd: &Command, payload: &[u8]) -> Option<Vec<u8>> {
    let decoded = NAME_BASE64.decode(payload).ok()?;
    let path = std::path::PathBuf::from(String::from_utf8(decoded).ok()?);
    let real = std::fs::canonicalize(&path).ok()?;
    if !readable_path(&real) {
        return None;
    }
    let mut options = std::fs::OpenOptions::new();
    options.read(true);
    #[cfg(unix)]
    {
        use std::os::unix::fs::OpenOptionsExt;
        options.custom_flags(libc::O_NONBLOCK | libc::O_NOFOLLOW);
    }
    let mut file = options.open(&real).ok()?;
    // A directory on the way swapped for a symlink after the check above
    // would land the open somewhere else: check where it did land.
    #[cfg(target_os = "linux")]
    {
        use std::os::fd::AsRawFd;
        let opened = std::fs::read_link(format!("/proc/self/fd/{}", file.as_raw_fd())).ok()?;
        if !readable_path(&opened) {
            return None;
        }
    }
    let bytes = read_slice(&mut file, cmd)?;
    if cmd.medium == Some(b't') && is_deletable_temp_file(&real) {
        #[allow(clippy::let_underscore_must_use)]
        let _ = std::fs::remove_file(&real);
    }
    Some(bytes)
}

/// How a file path or shared memory name is decoded: padded or not, as
/// kitty takes it (`kitten icat` leaves the padding off).
const NAME_BASE64: base64::engine::GeneralPurpose = base64::engine::GeneralPurpose::new(
    &base64::alphabet::STANDARD,
    base64::engine::GeneralPurposeConfig::new()
        .with_decode_padding_mode(base64::engine::DecodePaddingMode::Indifferent),
);

/// Read the POSIX shared memory object a `t=s` transmission names, and
/// unlink it, as the protocol says the terminal does. The name is passed to
/// `shm_open` as given; the object is opened without blocking
/// ([`SHM_OPEN_FLAGS`]), checked to be a shared memory object
/// ([`is_shared_memory_object`]) and read ([`read_object`]).
#[cfg(unix)]
fn read_shared_memory(cmd: &Command, payload: &[u8]) -> Result<Vec<u8>> {
    use std::os::fd::FromRawFd;
    let os_error = |what: &str| format!("{what}: {}", std::io::Error::last_os_error());
    let name = NAME_BASE64
        .decode(payload)
        .map_err(|e| format!("name is not base64: {e}"))?;
    let name = std::ffi::CString::new(name).map_err(|_| "name holds a NUL".to_string())?;
    // SAFETY: `name` is a valid NUL-terminated string; the result is
    // checked before use.
    let fd = unsafe { libc::shm_open(name.as_ptr(), SHM_OPEN_FLAGS, 0) };
    if fd < 0 {
        return Err(os_error("shm_open"));
    }
    // SAFETY: `fd` was just opened and nothing else owns it; the `File`
    // closes it.
    let file = unsafe { std::fs::File::from_raw_fd(fd) };
    // The open descriptor keeps the object readable after its name goes.
    // SAFETY: as for `shm_open`.
    unsafe { libc::shm_unlink(name.as_ptr()) };
    let meta = file.metadata().map_err(|e| format!("fstat: {e}"))?;
    let len = meta.len();
    if !is_shared_memory_object(&meta) {
        return Err(format!(
            "not a shared memory object: {:?}",
            meta.file_type()
        ));
    }
    if len == 0 {
        return Err("the object is empty".into());
    }
    let offset = u64::from(cmd.offset).min(len);
    let end = if cmd.size != 0 {
        (offset + u64::from(cmd.size)).min(len)
    } else {
        len
    };
    // What is read is limited, not the object: a part of a large one is fine.
    if end - offset > MAX_FILE_BYTES {
        return Err(format!("{} bytes is too much to read", end - offset));
    }
    read_object(&file, offset, end, len)
}

/// How `shm_open` opens the object. On Linux the name is a file in
/// `/dev/shm`, which could be a FIFO: opening one must not block.
#[cfg(all(unix, not(target_os = "macos")))]
const SHM_OPEN_FLAGS: libc::c_int = libc::O_RDONLY | libc::O_NONBLOCK;

/// macOS refuses `O_NONBLOCK` (`EINVAL`), and its names can only be shared
/// memory objects, which open without blocking.
#[cfg(target_os = "macos")]
const SHM_OPEN_FLAGS: libc::c_int = libc::O_RDONLY;

/// Whether what `shm_open` opened is a shared memory object. On Linux the
/// names are files in `/dev/shm`, which could be a FIFO or a device, so it
/// must be a regular file.
#[cfg(all(unix, not(target_os = "macos")))]
fn is_shared_memory_object(meta: &std::fs::Metadata) -> bool {
    meta.is_file()
}

/// On macOS the names are a namespace of their own that holds only shared
/// memory objects, and `fstat` gives them no file type (`st_mode` is just
/// the permission bits), so there is nothing to check.
#[cfg(target_os = "macos")]
fn is_shared_memory_object(_meta: &std::fs::Metadata) -> bool {
    true
}

/// Bytes `offset..end` of a shared memory object `len` bytes long. Read with
/// `pread`: a mapping would fault (`SIGBUS`, taking the editor down) if the
/// program shrank the object while it was being copied, and a short read
/// is just an error.
#[cfg(all(unix, not(target_os = "macos")))]
fn read_object(file: &std::fs::File, offset: u64, end: u64, _len: u64) -> Result<Vec<u8>> {
    use std::os::unix::fs::FileExt;
    let mut bytes = vec![0; (end - offset) as usize];
    file.read_exact_at(&mut bytes, offset)
        .map_err(|e| format!("pread: {e}"))?;
    Ok(bytes)
}

/// The same on macOS, whose shared memory objects can't be `read`, only
/// mapped. They can't be resized once sized either, so the mapping can't
/// fault.
#[cfg(target_os = "macos")]
fn read_object(file: &std::fs::File, offset: u64, end: u64, len: u64) -> Result<Vec<u8>> {
    use std::os::fd::AsRawFd;
    // SAFETY: a read-only shared mapping of `len` bytes of an object of at
    // least that size; it is copied out and unmapped before returning.
    unsafe {
        let map = libc::mmap(
            std::ptr::null_mut(),
            len as usize,
            libc::PROT_READ,
            libc::MAP_SHARED,
            file.as_raw_fd(),
            0,
        );
        if map == libc::MAP_FAILED {
            return Err(format!(
                "mmap of {len} bytes: {}",
                std::io::Error::last_os_error()
            ));
        }
        let all = std::slice::from_raw_parts(map as *const u8, len as usize);
        let bytes = all[offset as usize..end as usize].to_vec();
        libc::munmap(map, len as usize);
        Ok(bytes)
    }
}

#[cfg(not(unix))]
fn read_shared_memory(_cmd: &Command, _payload: &[u8]) -> Result<Vec<u8>> {
    Err("shared memory is not supported on this platform".into())
}

fn is_deletable_temp_file(path: &std::path::Path) -> bool {
    if !path.to_string_lossy().contains("tty-graphics-protocol") {
        return false;
    }
    let mut dirs = vec![
        std::path::PathBuf::from("/tmp"),
        std::path::PathBuf::from("/dev/shm"),
        std::env::temp_dir(),
    ];
    if let Some(t) = std::env::var_os("TMPDIR") {
        dirs.push(t.into());
    }
    dirs.iter().any(|d| {
        std::fs::canonicalize(d)
            .map(|d| path.starts_with(d))
            .unwrap_or(false)
    })
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn kitty_command_chunks_large_payloads() {
        let payload = vec![b'A'; 9000];
        let out = String::from_utf8(kitty_command("a=t,i=1", &payload)).unwrap();
        let chunks: Vec<&str> = out.split("\x1b\\").filter(|c| !c.is_empty()).collect();
        assert_eq!(chunks.len(), 3);
        assert!(chunks[0].starts_with("\x1b_Ga=t,i=1,m=1;"));
        assert!(chunks[1].starts_with("\x1b_Gm=1,q=2;"));
        assert!(chunks[2].starts_with("\x1b_Gm=0,q=2;"));
    }

    #[cfg(unix)]
    #[test]
    fn shared_memory_is_read_and_unlinked() {
        // Sent unpadded, as `kitten icat` does: a name whose base64 has padding.
        let mut name = format!("/fresh-test-shm-{}", std::process::id());
        while name.len() % 3 == 0 {
            name.push('x');
        }
        let c_name = std::ffi::CString::new(name.clone()).unwrap();
        let bytes = [1u8, 2, 3, 4, 5, 6, 7, 8, 9];
        // Made as a program makes one: sized with ftruncate and filled
        // through a mapping, which every platform supports (macOS refuses
        // write(2) on shared memory).
        // SAFETY: a valid name; the descriptor is checked, sized, mapped for
        // exactly its size, written within it, unmapped and closed.
        unsafe {
            let fd = libc::shm_open(c_name.as_ptr(), libc::O_CREAT | libc::O_RDWR, 0o600);
            assert!(fd >= 0, "shm_open: {}", std::io::Error::last_os_error());
            assert_eq!(libc::ftruncate(fd, bytes.len() as libc::off_t), 0);
            let map = libc::mmap(
                std::ptr::null_mut(),
                bytes.len(),
                libc::PROT_READ | libc::PROT_WRITE,
                libc::MAP_SHARED,
                fd,
                0,
            );
            assert_ne!(map, libc::MAP_FAILED);
            std::ptr::copy_nonoverlapping(bytes.as_ptr(), map.cast::<u8>(), bytes.len());
            libc::munmap(map, bytes.len());
            libc::close(fd);
        }

        let payload = base64::engine::general_purpose::STANDARD_NO_PAD.encode(&name);
        let control = "a=t,t=s,f=24,s=1,v=1,O=3,S=3;";
        let raw = format!("{control}{payload}");
        let (cmd, payload) = Command::parse(raw.as_bytes());
        // Read directly, so a failure says which step failed and why.
        let bytes = read_shared_memory(&cmd, payload)
            .unwrap_or_else(|why| panic!("shared memory is read: {why}"));
        assert_eq!(bytes, [4, 5, 6]);
        // Unlinked: a second transmission naming it finds nothing.
        assert_eq!(
            load(&cmd, payload, true).err().as_deref(),
            Some("EBADF:Failed to read image file")
        );
    }
    #[cfg(unix)]
    #[test]
    fn a_fifo_named_as_a_file_does_not_block() {
        let dir = tempfile::tempdir().unwrap();
        let fifo = dir.path().join("pipe");
        let c = std::ffi::CString::new(fifo.to_str().unwrap()).unwrap();
        // SAFETY: a valid path.
        assert_eq!(unsafe { libc::mkfifo(c.as_ptr(), 0o600) }, 0);
        let payload = base64::engine::general_purpose::STANDARD.encode(fifo.to_str().unwrap());
        let raw = format!("a=t,t=f,f=24,s=1,v=1;{payload}");
        let (cmd, payload) = Command::parse(raw.as_bytes());
        assert!(load(&cmd, payload, true).is_err());
    }

    #[test]
    fn a_small_part_of_a_large_file_can_be_read() {
        use std::io::{Seek, SeekFrom, Write};
        let dir = tempfile::tempdir().unwrap();
        // A path whose base64 is padded, so there is padding to leave off.
        let mut file_name = String::from("frames.raw");
        while dir
            .path()
            .join(&file_name)
            .to_str()
            .unwrap()
            .len()
            .is_multiple_of(3)
        {
            file_name.insert(0, 'x');
        }
        let path = dir.path().join(file_name);
        let mut file = std::fs::File::create(&path).unwrap();
        // Larger than the read limit (sparse, so cheap), three bytes at 1000.
        file.set_len(MAX_FILE_BYTES + 1).unwrap();
        file.seek(SeekFrom::Start(1000)).unwrap();
        file.write_all(&[7, 8, 9]).unwrap();
        drop(file);
        let name = base64::engine::general_purpose::STANDARD.encode(path.to_str().unwrap());
        let raw = format!("a=t,t=f,f=24,s=1,v=1,O=1000,S=3;{name}");
        let (cmd, payload) = Command::parse(raw.as_bytes());
        assert_eq!(load(&cmd, payload, true).unwrap().bytes, [7, 8, 9]);
        // The name without its padding, as `kitten icat` sends it.
        let unpadded = name.trim_end_matches('=');
        let raw = format!("a=t,t=f,f=24,s=1,v=1,O=1000,S=3;{unpadded}");
        let (cmd, payload) = Command::parse(raw.as_bytes());
        assert_eq!(load(&cmd, payload, true).unwrap().bytes, [7, 8, 9]);
        // All of it is still too much.
        let raw = format!("a=t,t=f,f=24,s=1,v=1;{name}");
        let (cmd, payload) = Command::parse(raw.as_bytes());
        assert!(load(&cmd, payload, true).is_err());
    }

    #[test]
    fn system_places_are_not_read() {
        use std::path::Path;
        assert!(!readable_path(Path::new("/proc/self/environ")));
        assert!(!readable_path(Path::new("/sys/kernel/x")));
        assert!(!readable_path(Path::new("/dev/sda")));
        assert!(readable_path(Path::new("/dev/shm/tty-graphics-protocol-1")));
        assert!(readable_path(Path::new("/tmp/picture.png")));
    }

    #[test]
    fn compressed_data_cannot_inflate_past_the_image() {
        // 1x1 RGB needs 3 bytes; this inflates to a megabyte.
        let bomb = super::super::zlib::compress(&vec![0; 1 << 20]);
        let payload = base64::engine::general_purpose::STANDARD.encode(bomb);
        let raw = format!("a=t,f=24,s=1,v=1,o=z;{payload}");
        let (cmd, payload) = Command::parse(raw.as_bytes());
        assert!(load(&cmd, payload, true).is_err());
    }
}
