//! `fs.call`: a call of the editor's `FileSystem` (`protocol::fs`) made by
//! a client, carried out by the workspace's own filesystem. The files a
//! call opens, and its walks, are kept here by handle for the calls after
//! it, and let go when their client goes.

use std::collections::HashMap;
use std::io::{Read, Seek, Write};
use std::sync::atomic::{AtomicBool, AtomicU64, Ordering};
use std::sync::{Arc, Mutex};

use crate::model::filesystem::{FileReader, FileWriter, WalkOptions, WriteOp};
use crate::model::host_path::HostPathBuf;
use crate::workspace_server::host::root::Fs;
use crate::workspace_server::protocol::fs::{
    Answer, Bytes, Call, Failure, Outcome, Patch, WalkOpts, Walked,
};

/// A walk's entries wait here for the client at most this many at a time:
/// the walk goes on as they are taken.
const WALK_AHEAD: usize = 4096;

/// What a walk sends: an entry, or how it ended.
enum Step {
    Entry(Walked),
    End(Result<(), Failure>),
}

/// A walk under way on a thread of its own.
struct Walking {
    steps: std::sync::mpsc::Receiver<Step>,
    cancel: Arc<AtomicBool>,
}

impl Drop for Walking {
    fn drop(&mut self) {
        self.cancel.store(true, Ordering::SeqCst);
    }
}

/// What a handle is.
enum Open {
    Writer(Box<dyn FileWriter>),
    Reader(Box<dyn FileReader>),
    Walk(Walking),
}

/// The files and walks clients have open, by handle.
#[derive(Default)]
pub struct FsCalls {
    next: AtomicU64,
    open: Mutex<HashMap<u64, (u64, Open)>>,
}

fn io(e: std::io::Error) -> Failure {
    Failure::io(&e)
}

impl FsCalls {
    /// Keep `open` for `client`: its handle.
    fn keep(&self, client: u64, open: Open) -> Answer {
        let handle = self.next.fetch_add(1, Ordering::SeqCst) + 1;
        self.open
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .insert(handle, (client, open));
        Answer::Handle(handle)
    }

    /// `client`'s handle, taken out while a call works on it (the table is
    /// not held while it reads or writes).
    fn take(&self, client: u64, handle: u64) -> Result<Open, Failure> {
        let mut open = self.open.lock().unwrap_or_else(|e| e.into_inner());
        match open.remove(&handle) {
            Some((owner, o)) if owner == client => Ok(o),
            Some(other) => {
                open.insert(handle, other);
                Err(no_handle(handle))
            }
            None => Err(no_handle(handle)),
        }
    }

    fn put_back(&self, client: u64, handle: u64, o: Open) {
        self.open
            .lock()
            .unwrap_or_else(|e| e.into_inner())
            .insert(handle, (client, o));
    }

    /// Let go of every handle `client` has open.
    pub fn drop_client(&self, client: u64) {
        let gone: Vec<Open> = {
            let mut open = self.open.lock().unwrap_or_else(|e| e.into_inner());
            let ids: Vec<u64> = open
                .iter()
                .filter(|(_, (c, _))| *c == client)
                .map(|(h, _)| *h)
                .collect();
            ids.into_iter()
                .filter_map(|h| open.remove(&h).map(|(_, o)| o))
                .collect()
        };
        drop(gone);
    }

    /// `call`, made by `client`, carried out by `fs`.
    pub fn call(&self, fs: &Fs, client: u64, call: Call) -> Outcome {
        let done = |r: std::io::Result<()>| r.map(|()| Answer::Done).map_err(io);
        match call {
            Call::Style => Ok(Answer::Style(fs.style())),
            Call::ReadFile { path } => fs
                .read_file(&path)
                .map(|b| Answer::Bytes(Bytes(b)))
                .map_err(io),
            Call::ReadRange { path, offset, len } => fs
                .read_range(&path, offset, len)
                .map(|b| Answer::Bytes(Bytes(b)))
                .map_err(io),
            Call::CountLineFeedsInRange { path, offset, len } => fs
                .count_line_feeds_in_range(&path, offset, len)
                .map(|n| Answer::Count(n as u64))
                .map_err(io),
            Call::ContentDigest { path } => {
                fs.content_digest(&path).map(Answer::Digest).map_err(io)
            }
            Call::WriteFile { path, data } => done(fs.write_file(&path, &data.0)),
            Call::ReplaceFilePreservingIdentity { path, data } => fs
                .replace_file_preserving_identity(&path, &data.0)
                .map(|()| Answer::Done)
                .map_err(|e| Failure::replace(&e)),
            Call::CreateFile { path } => fs
                .create_file(&path)
                .map(|w| self.keep(client, Open::Writer(w)))
                .map_err(io),
            Call::CreateNewFile { path } => fs
                .create_new_file(&path)
                .map(|w| self.keep(client, Open::Writer(w)))
                .map_err(io),
            Call::CreateNewPrivateFile { path } => fs
                .create_new_private_file(&path)
                .map(|w| self.keep(client, Open::Writer(w)))
                .map_err(io),
            Call::OpenFile { path } => fs
                .open_file(&path)
                .map(|r| self.keep(client, Open::Reader(r)))
                .map_err(io),
            Call::OpenFileForWrite { path } => fs
                .open_file_for_write(&path)
                .map(|w| self.keep(client, Open::Writer(w)))
                .map_err(io),
            Call::OpenFileForAppend { path } => fs
                .open_file_for_append(&path)
                .map(|w| self.keep(client, Open::Writer(w)))
                .map_err(io),
            Call::SetFileLength { path, len } => done(fs.set_file_length(&path, len)),
            Call::WritePatched { src, dst, ops } => {
                let ops: Vec<WriteOp<'_>> = ops
                    .iter()
                    .map(|p| match p {
                        Patch::Copy { offset, len } => WriteOp::Copy {
                            offset: *offset,
                            len: *len,
                        },
                        Patch::Insert { data } => WriteOp::Insert { data: &data.0 },
                    })
                    .collect();
                done(fs.write_patched(&src, &dst, &ops))
            }
            Call::Rename { from, to } => done(fs.rename(&from, &to)),
            Call::Copy { from, to } => fs.copy(&from, &to).map(Answer::Count).map_err(io),
            Call::RemoveFile { path } => done(fs.remove_file(&path)),
            Call::RemoveDir { path } => done(fs.remove_dir(&path)),
            Call::CopyDirAll { src, dst } => done(fs.copy_dir_all(&src, &dst)),
            Call::Metadata { path } => fs.metadata(&path).map(Answer::Metadata).map_err(io),
            Call::SymlinkMetadata { path } => {
                fs.symlink_metadata(&path).map(Answer::Metadata).map_err(io)
            }
            Call::Exists { path } => Ok(Answer::Bool(fs.exists(&path))),
            Call::IsDir { path } => fs.is_dir(&path).map(Answer::Bool).map_err(io),
            Call::IsFile { path } => fs.is_file(&path).map(Answer::Bool).map_err(io),
            Call::IsWritable { path } => Ok(Answer::Bool(fs.is_writable(&path))),
            Call::SetPermissions { path, permissions } => {
                done(fs.set_permissions(&path, &permissions))
            }
            Call::ReadDir { path } => fs.read_dir(&path).map(Answer::Entries).map_err(io),
            Call::CreateDir { path } => done(fs.create_dir(&path)),
            Call::CreateDirAll { path } => done(fs.create_dir_all(&path)),
            Call::Canonicalize { path } => fs.canonicalize(&path).map(Answer::Path).map_err(io),
            Call::CurrentUid => Ok(Answer::Uid(fs.current_uid())),
            Call::IsOwner { path } => Ok(Answer::Bool(fs.is_owner(&path))),
            Call::UniqueTempPath { dest } => Ok(Answer::Path(fs.unique_temp_path(&dest))),
            Call::HomeDir => fs.home_dir().map(Answer::Path).map_err(io),
            Call::SearchFile {
                path,
                pattern,
                opts,
            } => fs
                .search_file(&path, &pattern, &opts)
                .map(Answer::Matches)
                .map_err(io),
            Call::SudoWrite {
                path,
                data,
                mode,
                owner,
            } => done(fs.sudo_write(&path, &data.0, mode, owner)),
            Call::FindUp {
                start,
                markers,
                max_dirs,
            } => {
                let markers: Vec<&str> = markers.iter().map(String::as_str).collect();
                fs.find_up(&start, &markers, max_dirs)
                    .map(Answer::Paths)
                    .map_err(io)
            }
            Call::Walk { root, opts } => {
                Ok(self.keep(client, Open::Walk(walk(fs.clone(), root, opts))))
            }
            Call::Write { handle, data } => self.on_writer(client, handle, |w| {
                w.write_all(&data.0).map(|()| Answer::Done)
            }),
            Call::SyncAll { handle } => self.on_writer(client, handle, |w| {
                w.flush()?;
                w.sync_all().map(|()| Answer::Done)
            }),
            Call::Read { handle, len } => self.on_reader(client, handle, |r| {
                let mut buf = vec![0u8; len];
                let mut got = 0;
                while got < len {
                    match r.read(&mut buf[got..]) {
                        Ok(0) => break,
                        Ok(n) => got += n,
                        Err(e) if e.kind() == std::io::ErrorKind::Interrupted => {}
                        Err(e) => return Err(e),
                    }
                }
                buf.truncate(got);
                Ok(Answer::Bytes(Bytes(buf)))
            }),
            Call::Seek { handle, to } => {
                self.on_reader(client, handle, |r| r.seek(to.into()).map(Answer::Position))
            }
            Call::WalkNext { handle, max } => self.walk_next(client, handle, max),
            Call::Close { handle } => {
                let open = self.take(client, handle)?;
                if let Open::Writer(mut w) = open {
                    w.flush().map_err(io)?;
                }
                Ok(Answer::Done)
            }
        }
    }

    fn on_writer(
        &self,
        client: u64,
        handle: u64,
        f: impl FnOnce(&mut Box<dyn FileWriter>) -> std::io::Result<Answer>,
    ) -> Outcome {
        let mut open = self.take(client, handle)?;
        let r = match &mut open {
            Open::Writer(w) => f(w).map_err(io),
            _ => Err(not_a(handle, "writer")),
        };
        self.put_back(client, handle, open);
        r
    }

    fn on_reader(
        &self,
        client: u64,
        handle: u64,
        f: impl FnOnce(&mut Box<dyn FileReader>) -> std::io::Result<Answer>,
    ) -> Outcome {
        let mut open = self.take(client, handle)?;
        let r = match &mut open {
            Open::Reader(rd) => f(rd).map_err(io),
            _ => Err(not_a(handle, "reader")),
        };
        self.put_back(client, handle, open);
        r
    }

    /// Walk `handle`'s next entries: at least one (waited for), then as
    /// many as are found already, up to `max`.
    fn walk_next(&self, client: u64, handle: u64, max: usize) -> Outcome {
        let open = self.take(client, handle)?;
        let Open::Walk(walking) = open else {
            self.put_back(client, handle, open);
            return Err(not_a(handle, "walk"));
        };
        let mut entries = Vec::new();
        let mut end = None;
        let mut next = walking.steps.recv().ok();
        while let Some(step) = next.take() {
            match step {
                Step::Entry(e) => entries.push(e),
                Step::End(r) => {
                    end = Some(r);
                    break;
                }
            }
            if entries.len() >= max.max(1) {
                break;
            }
            next = walking.steps.try_recv().ok();
        }
        // A walk whose thread went without saying so is over too.
        if end.is_none() && entries.is_empty() {
            end = Some(Ok(()));
        }
        match end {
            Some(r) => {
                r?;
                Ok(Answer::Walked { entries, end: true })
            }
            None => {
                self.put_back(client, handle, Open::Walk(walking));
                Ok(Answer::Walked {
                    entries,
                    end: false,
                })
            }
        }
    }
}

/// Walk `root` on a thread of its own, its entries kept a few at a time
/// for whoever takes them; stopped when the walk is let go.
fn walk(fs: Fs, root: HostPathBuf, opts: WalkOpts) -> Walking {
    let (tx, steps) = std::sync::mpsc::sync_channel(WALK_AHEAD);
    let cancel = Arc::new(AtomicBool::new(false));
    let stop = cancel.clone();
    let started = std::thread::Builder::new()
        .name("fs-walk".into())
        .spawn(move || {
            let skip: Vec<&str> = opts.skip_dirs.iter().map(String::as_str).collect();
            let o = WalkOptions {
                skip_dirs: &skip,
                include_hidden: opts.include_hidden,
                include_dirs: opts.include_dirs,
                max_depth: opts.max_depth,
                max_entries: opts.max_entries,
            };
            let r = fs.walk(&root, &o, &stop, &mut |e| {
                tx.send(Step::Entry(Walked {
                    path: e.path.to_host_path_buf(),
                    rel: e.rel.to_string(),
                    entry_type: e.entry_type,
                    metadata: e.metadata,
                }))
                .is_ok()
            });
            #[allow(clippy::let_underscore_must_use)]
            let _ = tx.send(Step::End(r.map_err(io)));
        });
    if let Err(e) = started {
        let (tx, steps) = std::sync::mpsc::sync_channel(1);
        #[allow(clippy::let_underscore_must_use)]
        let _ = tx.send(Step::End(Err(io(e))));
        return Walking { steps, cancel };
    }
    Walking { steps, cancel }
}

fn no_handle(handle: u64) -> Failure {
    Failure::io(&std::io::Error::new(
        std::io::ErrorKind::InvalidInput,
        format!("no open file or walk {handle}"),
    ))
}

fn not_a(handle: u64, what: &str) -> Failure {
    Failure::io(&std::io::Error::new(
        std::io::ErrorKind::InvalidInput,
        format!("{handle} is not a {what}"),
    ))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::model::filesystem::StdFileSystem;

    fn p(path: &std::path::Path) -> HostPathBuf {
        HostPathBuf::from_path_buf(path.to_path_buf())
    }

    /// A writer opened by one call is written, synced and closed by the
    /// calls after it; another client cannot reach it.
    #[test]
    fn a_handle_is_its_clients_until_closed() {
        let dir = tempfile::tempdir().unwrap();
        let fs: Fs = Arc::new(StdFileSystem);
        let calls = FsCalls::default();
        let file = dir.path().join("new.txt");
        let Ok(Answer::Handle(h)) = calls.call(&fs, 1, Call::CreateNewFile { path: p(&file) })
        else {
            panic!("a new file is opened")
        };
        // The name is taken now: an exclusive create of it fails as the
        // filesystem's does.
        match calls.call(&fs, 1, Call::CreateNewFile { path: p(&file) }) {
            Err(f) => assert_eq!(f.into_io().kind(), std::io::ErrorKind::AlreadyExists),
            Ok(a) => panic!("{a:?}"),
        }
        assert!(calls
            .call(
                &fs,
                2,
                Call::Write {
                    handle: h,
                    data: Bytes(b"no".to_vec())
                }
            )
            .is_err());
        for call in [
            Call::Write {
                handle: h,
                data: Bytes(b"hello".to_vec()),
            },
            Call::SyncAll { handle: h },
            Call::Close { handle: h },
        ] {
            calls.call(&fs, 1, call).unwrap();
        }
        assert_eq!(std::fs::read(&file).unwrap(), b"hello");
        assert!(calls.call(&fs, 1, Call::SyncAll { handle: h }).is_err());

        // A reader reads and seeks.
        let Ok(Answer::Handle(r)) = calls.call(&fs, 1, Call::OpenFile { path: p(&file) }) else {
            panic!("the file is opened")
        };
        calls
            .call(
                &fs,
                1,
                Call::Seek {
                    handle: r,
                    to: crate::workspace_server::protocol::fs::SeekTo::Start(1),
                },
            )
            .unwrap();
        let Ok(Answer::Bytes(b)) = calls.call(
            &fs,
            1,
            Call::Read {
                handle: r,
                len: 100,
            },
        ) else {
            panic!("the file is read")
        };
        assert_eq!(b.0, b"ello");
        // What a client leaves open goes with it.
        calls.drop_client(1);
        assert!(calls
            .call(&fs, 1, Call::Read { handle: r, len: 1 })
            .is_err());
    }

    /// A walk's entries come a batch at a time until it says it is over.
    #[test]
    fn a_walk_comes_in_batches() {
        let dir = tempfile::tempdir().unwrap();
        for i in 0..5 {
            std::fs::write(dir.path().join(format!("f{i}")), "x").unwrap();
        }
        let fs: Fs = Arc::new(StdFileSystem);
        let calls = FsCalls::default();
        let Ok(Answer::Handle(h)) = calls.call(
            &fs,
            1,
            Call::Walk {
                root: p(dir.path()),
                opts: WalkOpts {
                    skip_dirs: Vec::new(),
                    include_hidden: false,
                    include_dirs: false,
                    max_depth: usize::MAX,
                    max_entries: usize::MAX,
                },
            },
        ) else {
            panic!("a walk starts")
        };
        let mut names = Vec::new();
        loop {
            match calls.call(&fs, 1, Call::WalkNext { handle: h, max: 2 }) {
                Ok(Answer::Walked { entries, end }) => {
                    assert!(entries.len() <= 2);
                    names.extend(entries.into_iter().map(|e| e.rel));
                    if end {
                        break;
                    }
                }
                other => panic!("{other:?}"),
            }
        }
        names.sort();
        assert_eq!(names, ["f0", "f1", "f2", "f3", "f4"]);
        // Over: its handle is gone.
        assert!(calls
            .call(&fs, 1, Call::WalkNext { handle: h, max: 2 })
            .is_err());
    }
}
