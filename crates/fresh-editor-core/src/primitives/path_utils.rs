//! Path utilities for path expansion and normalization.

use std::borrow::Cow;
use std::path::Path;

// `expand_tilde` lived here and asked `dirs::home_dir()` — the home of the
// machine the editor runs on, whichever filesystem the path was headed for.
// Every caller was resolving a path for a *workspace*, which may be a remote
// host with a different home, so the question moved to where the answer is:
// `FileSystem::expand_tilde`.

/// Convert a Windows verbatim path (`\\?\C:\…` or `\\?\UNC\server\share\…`)
/// into its non-verbatim equivalent (`C:\…` or `\\server\share\…`) when
/// the plain form names the same file: it keeps the verbatim form for a path
/// too long for the plain one, or with a name the plain form reads as
/// something else (one ending in a dot or a space, or a device's: `NUL`,
/// `COM1`).
///
/// Returns the input unchanged on non-Windows platforms or for paths that
/// have no verbatim prefix.
pub fn strip_verbatim_prefix(path: &Path) -> Cow<'_, Path> {
    #[cfg(windows)]
    {
        use std::path::{Component, PathBuf, Prefix};

        /// The longest path the plain form takes (`MAX_PATH`, its
        /// terminator left out).
        const MAX_PLAIN: usize = 259;

        let mut components = path.components();
        let prefix = match components.next() {
            Some(Component::Prefix(p)) => p,
            _ => return Cow::Borrowed(path),
        };

        let mut rebuilt = PathBuf::new();
        match prefix.kind() {
            Prefix::VerbatimDisk(drive) => {
                rebuilt.push(format!("{}:\\", drive as char));
            }
            Prefix::VerbatimUNC(server, share) => {
                rebuilt.push(format!(
                    r"\\{}\{}\",
                    server.to_string_lossy(),
                    share.to_string_lossy()
                ));
            }
            _ => return Cow::Borrowed(path),
        }
        let reserved = |name: &str| {
            let stem = name.split('.').next().unwrap_or(name).to_ascii_uppercase();
            matches!(stem.as_str(), "CON" | "PRN" | "AUX" | "NUL")
                || ((stem.starts_with("COM") || stem.starts_with("LPT"))
                    && stem.len() == 4
                    && stem.as_bytes()[3].is_ascii_digit())
        };
        // Skip the original RootDir (which the rebuilt prefix already includes)
        // and append the rest of the components.
        for component in components {
            match component {
                Component::RootDir => continue,
                Component::Normal(name) => {
                    let plain = name
                        .to_str()
                        .is_some_and(|n| !n.ends_with('.') && !n.ends_with(' ') && !reserved(n));
                    if !plain {
                        return Cow::Borrowed(path);
                    }
                }
                _ => {}
            }
            rebuilt.push(component.as_os_str());
        }
        if rebuilt.as_os_str().len() > MAX_PLAIN {
            return Cow::Borrowed(path);
        }
        Cow::Owned(rebuilt)
    }
    #[cfg(not(windows))]
    {
        Cow::Borrowed(path)
    }
}

/// A relative path as a `/`-separated string: the spelling the project walk,
/// the file finder and the glob matchers all name a file by.
///
/// Built from the path's components rather than by rewriting every `\` in the
/// whole string. On Windows a component boundary really is a `\`, but on Unix
/// a `\` is an ordinary character in a file name, and rewriting it renames the
/// file: `a\b.txt` came back as `a/b.txt`, a path that does not exist, and the
/// walk then disagreed with `read_dir` about the same file.
///
/// `rel` is meant to be relative, as [`Path::strip_prefix`] returns. A root or
/// prefix component is dropped and `.` segments collapse, neither of which
/// that output carries.
pub fn rel_to_slash_string(rel: &Path) -> String {
    use std::path::Component;

    let mut out = String::new();
    for component in rel.components() {
        let part: Cow<'_, str> = match component {
            Component::Normal(p) => p.to_string_lossy(),
            Component::ParentDir => Cow::Borrowed(".."),
            Component::CurDir | Component::RootDir | Component::Prefix(_) => continue,
        };
        if !out.is_empty() {
            out.push('/');
        }
        out.push_str(&part);
    }
    out
}

#[cfg(test)]
mod tests {
    use super::*;
    #[cfg(windows)]
    use std::path::PathBuf;

    // The `expand_tilde` tests moved with the function, to
    // `model::filesystem`, where they can state which filesystem's home is
    // being expanded instead of only ever testing this machine's.

    #[cfg(not(windows))]
    #[test]
    fn strip_verbatim_prefix_is_noop_on_unix() {
        let p = Path::new("/home/user/project");
        assert_eq!(strip_verbatim_prefix(p).as_ref(), p);
    }

    #[cfg(windows)]
    #[test]
    fn strip_verbatim_prefix_removes_verbatim_disk() {
        let verbatim = PathBuf::from(r"\\?\C:\Users\HP\OneDrive\Desktop\PY'PGMS");
        let stripped = strip_verbatim_prefix(&verbatim);
        assert_eq!(
            stripped.as_ref(),
            Path::new(r"C:\Users\HP\OneDrive\Desktop\PY'PGMS"),
            "verbatim disk prefix should be replaced with plain drive form"
        );
    }

    #[cfg(windows)]
    #[test]
    fn strip_verbatim_prefix_removes_verbatim_unc() {
        let verbatim = PathBuf::from(r"\\?\UNC\server\share\dir\file");
        let stripped = strip_verbatim_prefix(&verbatim);
        assert_eq!(
            stripped.as_ref(),
            Path::new(r"\\server\share\dir\file"),
            "verbatim UNC prefix should be replaced with plain UNC form"
        );
    }

    #[cfg(windows)]
    #[test]
    fn strip_verbatim_prefix_passes_plain_paths_through() {
        let plain = PathBuf::from(r"C:\Users\HP\project");
        let result = strip_verbatim_prefix(&plain);
        assert_eq!(result.as_ref(), Path::new(r"C:\Users\HP\project"));
    }
    #[test]
    fn rel_to_slash_string_joins_components_with_slashes() {
        let rel = Path::new("a").join("b").join("c.txt");
        assert_eq!(rel_to_slash_string(&rel), "a/b/c.txt");
    }

    #[test]
    fn rel_to_slash_string_of_an_empty_path_is_empty() {
        assert_eq!(rel_to_slash_string(Path::new("")), "");
    }

    /// A leading `.` is the only `CurDir` component `Path::components` keeps
    /// — it drops interior ones itself — so this is what exercises the arm.
    #[test]
    fn rel_to_slash_string_drops_a_leading_dot_segment() {
        assert_eq!(rel_to_slash_string(Path::new("./a/b.txt")), "a/b.txt");
    }

    /// Off Windows a backslash is an ordinary character in a file name, so it
    /// has to survive: rewriting it names a different, nonexistent file.
    #[cfg(not(windows))]
    #[test]
    fn rel_to_slash_string_keeps_a_backslash_in_a_name() {
        assert_eq!(rel_to_slash_string(Path::new("a\\b.txt")), "a\\b.txt");
        assert_eq!(
            rel_to_slash_string(&Path::new("dir").join("a\\b.txt")),
            "dir/a\\b.txt"
        );
    }

    /// On Windows a backslash *is* the component boundary, and the result is
    /// `/`-separated whichever separator the input used.
    #[cfg(windows)]
    #[test]
    fn rel_to_slash_string_normalizes_windows_separators() {
        assert_eq!(rel_to_slash_string(Path::new(r"a\b.txt")), "a/b.txt");
        assert_eq!(rel_to_slash_string(Path::new("a/b.txt")), "a/b.txt");
    }
}
