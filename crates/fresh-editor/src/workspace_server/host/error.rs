//! Errors as the protocol reports them: a stable, machine-readable code and
//! a message for people.
//!
//! An operation fails with an [`ApiError`] (made by [`err`] or the [`fail!`]
//! macro) when it knows why; an I/O error from the filesystem is coded by its
//! kind. `/api` answers `{"error": {"code", "message"}}`; clients act on the
//! code and show the message.

use std::fmt;

use crate::workspace_server::protocol::msg;
use fresh_editor_core::model::buffer::{LargeFileEncodingConfirmation, SudoSaveRequired};
use fresh_editor_core::model::host_path::HostPathBuf;

#[derive(Clone, Copy, Debug, PartialEq, Eq)]
pub enum Code {
    /// A missing or mistyped argument, or one out of range.
    BadRequest,
    UnknownOp,
    /// The client has no live event stream (it never said `hello`, or its
    /// stream ended).
    UnknownClient,
    /// The workspace is restricted: no processes, terminals or language
    /// servers until it is trusted.
    Untrusted,
    /// No such file, folder, document or terminal.
    NotFound,
    /// The target name is taken (by a file, or by an open document).
    Exists,
    /// The file changed on disk since it was loaded or last saved; saving
    /// again with `force` overwrites it.
    ChangedOnDisk,
    /// The file is in use in a way that forbids the operation: a huge
    /// file read lazily from disk cannot be moved or deleted while open.
    InUse,
    /// An edit's base version is older than the kept log: reload the
    /// document.
    Resync,
    /// `workspace.close`: the workspace holds unsaved documents; closing
    /// with `discard` gives them up.
    Unsaved,
    Binary,
    TooLarge,
    NeedsFullLoad,
    NoLanguageServer,
    /// The language server answered with an error, or did not answer.
    LanguageServer,
    PermissionDenied,
    /// A save lacks permission to write its file: the server staged it in
    /// a temp file, which the error's `sudo` hands to the client to write
    /// with sudo (or delete).
    SudoRequired,
    /// Any other I/O error.
    Io,
    /// Something this server does not do (yet): asked of it, it says so
    /// rather than doing part of it.
    Unsupported,
    /// Anything else.
    Failed,
}

impl Code {
    pub fn as_str(self) -> &'static str {
        match self {
            Code::BadRequest => "bad_request",
            Code::UnknownOp => "unknown_op",
            Code::UnknownClient => "unknown_client",
            Code::Untrusted => "untrusted",
            Code::NotFound => "not_found",
            Code::Exists => "exists",
            Code::ChangedOnDisk => "changed_on_disk",
            Code::InUse => "in_use",
            Code::Resync => "resync",
            Code::Unsaved => "unsaved",
            Code::Binary => "binary",
            Code::TooLarge => "too_large",
            Code::NeedsFullLoad => "needs_full_load",
            Code::NoLanguageServer => "no_language_server",
            Code::LanguageServer => "language_server",
            Code::PermissionDenied => "permission_denied",
            Code::SudoRequired => "sudo_required",
            Code::Io => "io",
            Code::Unsupported => "unsupported",
            Code::Failed => "failed",
        }
    }
}

#[derive(Debug)]
pub struct ApiError {
    pub code: Code,
    pub message: String,
    /// `sudo_required`: the staged save the client takes over.
    pub sudo: Option<msg::SudoStaged>,
    pub full_load: Option<msg::FullLoad>,
}

impl fmt::Display for ApiError {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        f.write_str(&self.message)
    }
}

impl std::error::Error for ApiError {}

pub fn err(code: Code, message: impl Into<String>) -> anyhow::Error {
    ApiError {
        code,
        message: message.into(),
        sudo: None,
        full_load: None,
    }
    .into()
}

/// A load that stopped at a large file read only whole, in its encoding,
/// as the `needs_full_load` error that says so; any other error as it is.
pub fn needs_full_load(e: anyhow::Error) -> anyhow::Error {
    match e.downcast::<LargeFileEncodingConfirmation>() {
        Ok(c) => ApiError {
            code: Code::NeedsFullLoad,
            message: c.to_string(),
            sudo: None,
            full_load: Some(msg::FullLoad {
                size: c.file_size as u64,
                encoding: c.encoding.display_name().to_string(),
            }),
        }
        .into(),
        Err(e) => e,
    }
}

/// `e`, or, when it is a save staged for writing with sudo
/// ([`SudoSaveRequired`]): for a client that writes with sudo (`take`), a
/// `sudo_required` error that hands the staged temp file over to it (the
/// server no longer deletes it); for any other, `permission_denied`, the
/// temp file deleted.
pub fn sudo_save(e: anyhow::Error, take: bool) -> anyhow::Error {
    match e.downcast::<SudoSaveRequired>() {
        Ok(staged) if !take => err(Code::PermissionDenied, staged.to_string()),
        Ok(staged) => {
            let message = staged.to_string();
            let (temp, dest, owner, mode) = staged.hand_over();
            ApiError {
                code: Code::SudoRequired,
                message,
                sudo: Some(msg::SudoStaged {
                    temp,
                    dest: HostPathBuf::from_path_buf(dest),
                    owner,
                    mode,
                }),
                full_load: None,
            }
            .into()
        }
        Err(e) => e,
    }
}

/// `fail!(Code, "format", args…)`: return an [`ApiError`].
macro_rules! fail {
    ($code:ident, $($t:tt)*) => {
        return Err($crate::workspace_server::host::error::err($crate::workspace_server::host::error::Code::$code, format!($($t)*)))
    };
}

/// The code of any error: the one it was raised with, or an I/O error's
/// kind, or `failed`.
pub fn code_of(e: &anyhow::Error) -> Code {
    for c in e.chain() {
        if let Some(a) = c.downcast_ref::<ApiError>() {
            return a.code;
        }
        if let Some(io) = c.downcast_ref::<std::io::Error>() {
            return match io.kind() {
                std::io::ErrorKind::NotFound => Code::NotFound,
                std::io::ErrorKind::AlreadyExists => Code::Exists,
                std::io::ErrorKind::PermissionDenied => Code::PermissionDenied,
                _ => Code::Io,
            };
        }
    }
    Code::Failed
}

/// The protocol's error object.
pub fn to_json(e: &anyhow::Error) -> serde_json::Value {
    let sudo = e
        .chain()
        .find_map(|c| c.downcast_ref::<ApiError>())
        .and_then(|a| a.sudo.as_ref());
    let full_load = e
        .chain()
        .find_map(|c| c.downcast_ref::<ApiError>())
        .and_then(|a| a.full_load.as_ref());
    let io = e
        .chain()
        .find_map(|c| c.downcast_ref::<std::io::Error>())
        .map(|io| crate::workspace_server::protocol::fs::io_kind_name(io.kind()));
    serde_json::to_value(msg::ErrorReply {
        code: code_of(e).as_str().to_string(),
        message: e.to_string(),
        io,
        sudo: sudo.cloned(),
        full_load: full_load.cloned(),
    })
    .expect("an error reply is JSON")
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn codes_come_from_the_error_or_its_io_kind() {
        let e = err(Code::ChangedOnDisk, "x changed");
        assert_eq!(to_json(&e)["code"], "changed_on_disk");
        assert_eq!(to_json(&e)["message"], "x changed");
        let io: anyhow::Error = std::io::Error::from(std::io::ErrorKind::NotFound).into();
        assert_eq!(code_of(&io), Code::NotFound);
        let wrapped = io.context("reading a");
        assert_eq!(code_of(&wrapped), Code::NotFound);
        assert_eq!(code_of(&anyhow::anyhow!("other")), Code::Failed);
    }

    /// An I/O error's exact kind travels too, for a client that acts on
    /// more than the code (a move across devices).
    #[test]
    fn an_io_errors_kind_travels() {
        let e: anyhow::Error = std::io::Error::from(std::io::ErrorKind::CrossesDevices).into();
        assert_eq!(to_json(&e)["code"], "io");
        assert_eq!(to_json(&e)["io"], "CrossesDevices");
        assert!(to_json(&err(Code::Failed, "no")).get("io").is_none());
    }

    /// A save staged for sudo is handed to a client that writes with sudo,
    /// its temp file left for it; any other gets `permission_denied`, the
    /// temp file deleted.
    #[test]
    fn a_save_staged_for_sudo_is_handed_over_only_when_taken() {
        use fresh_editor_core::model::filesystem::{FileSystem, StdFileSystem};
        let dir = tempfile::tempdir().unwrap();
        let fs: std::sync::Arc<dyn FileSystem + Send + Sync> = std::sync::Arc::new(StdFileSystem);
        let staged = |name: &str| {
            let temp = dir.path().join(name);
            std::fs::write(&temp, "new").unwrap();
            let e = anyhow::anyhow!(SudoSaveRequired::adopt(
                &fs,
                HostPathBuf::from_path_buf(temp.clone()),
                dir.path().join("dest"),
                Some((1, 2)),
                Some(0o644),
            ));
            (temp, e)
        };

        let (temp, e) = staged("taken");
        let e = sudo_save(e, true);
        let reply = to_json(&e);
        assert_eq!(reply["code"], "sudo_required");
        let sudo: msg::SudoStaged = serde_json::from_value(reply["sudo"].clone()).unwrap();
        assert_eq!(sudo.temp, HostPathBuf::from_path_buf(temp.clone()));
        assert_eq!(
            sudo.dest,
            HostPathBuf::from_path_buf(dir.path().join("dest"))
        );
        assert_eq!((sudo.owner, sudo.mode), (Some((1, 2)), Some(0o644)));
        drop(e);
        assert!(temp.exists(), "the client owns the temp file now");

        let (temp, e) = staged("refused");
        let e = sudo_save(e, false);
        assert_eq!(to_json(&e)["code"], "permission_denied");
        assert!(to_json(&e).get("sudo").is_none());
        assert!(!temp.exists(), "no client took it: deleted");
    }
}
