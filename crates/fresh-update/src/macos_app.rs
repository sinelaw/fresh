//! Updating the macOS GUI, `Fresh.app`, in place.
//!
//! The unit of an update here is the whole signed bundle, never the binary
//! inside it: a bundle's signature seals every file in it, so swapping only
//! `Contents/MacOS/fresh-gui` would leave an app macOS refuses to open.
//!
//! The update comes from the one macOS download there is, the release's
//! `fresh-gui-<version>-universal.dmg`, the same file a user drags Fresh from
//! (and the Homebrew cask installs). It is attached read-only and out of
//! Finder's sight, and the app is copied off it with `ditto`, which keeps the
//! signature intact — the way Sparkle-based apps update from a `.dmg`.
//!
//! # What is checked before anything is replaced
//!
//! The engine has already checked the `.dmg` against its `.sha256` sidecar and
//! GitHub's release attestation (see `engine::fetch_and_verify`). Then, on the
//! copied bundle:
//!
//! 1. `codesign --verify --deep --strict`: every file is the one that was
//!    signed.
//! 2. Its Team ID is the **running** app's Team ID. This is the check that does
//!    not depend on GitHub: only the holder of this project's Developer ID
//!    certificate can produce a bundle that passes it. An app without a Team ID
//!    (ad-hoc signed, as unsigned CI builds are) has nothing to pin, so it does
//!    not update itself at all. Those builds also ship no receipt, so they
//!    never get this far.
//! 3. `spctl --assess`: Gatekeeper accepts it, i.e. it is notarized.
//! 4. Its bundle identifier is the running app's and its version is the one
//!    the release announced, so a mislabelled asset cannot downgrade or
//!    replace Fresh with something else that happens to be signed.
//!
//! # How it is replaced
//!
//! The new bundle is unpacked in a private directory *next to* the installed
//! one (same volume), then exchanged with it in one `renamex_np(RENAME_SWAP)`
//! call: at every instant the path holds a complete, signed app. The running
//! process keeps the old files it has open, so it carries on until it is
//! quit, and the old bundle is removed with the staging directory. Volumes
//! without the atomic swap get two renames with a rollback.

use std::path::{Path, PathBuf};

/// The release asset carrying the bundle for `version`: the `.dmg`.
pub fn asset_name(version: &str) -> String {
    format!("fresh-gui-{version}-universal.dmg")
}

/// The installed bundle being updated.
#[derive(Debug, Clone, PartialEq, Eq)]
pub struct Bundle {
    /// `…/Fresh.app`
    pub path: PathBuf,
}

impl Bundle {
    /// The bundle the running executable belongs to, if it can be updated
    /// where it is.
    pub fn of_executable(exe: &Path) -> Result<Bundle, String> {
        let contents = crate::receipt::app_bundle_contents(exe).ok_or_else(|| {
            format!(
                "{} is not inside an app bundle, so there is no Fresh.app to update.",
                exe.display()
            )
        })?;
        let path = contents
            .parent()
            .ok_or_else(|| "the app bundle has no parent directory".to_string())?
            .to_path_buf();
        if is_translocated(&path) {
            return Err(
                "macOS is running Fresh from a temporary read-only copy (App Translocation), \
                 because it was opened where it was downloaded. Move Fresh to your \
                 Applications folder, open it from there, and update again."
                    .to_string(),
            );
        }
        Ok(Bundle { path })
    }

    /// The directory the bundle sits in (`/Applications`).
    pub fn parent(&self) -> &Path {
        self.path.parent().unwrap_or_else(|| Path::new("/"))
    }

    #[cfg(target_os = "macos")]
    fn info_plist(&self) -> PathBuf {
        self.path.join("Contents").join("Info.plist")
    }
}

/// Whether `path` is under an App Translocation mount, where Gatekeeper runs a
/// quarantined app from a randomized read-only location.
pub fn is_translocated(path: &Path) -> bool {
    path.components()
        .any(|c| c.as_os_str() == "AppTranslocation")
}

/// The Team ID in `codesign -dv` output (it prints to stderr), or `None` when
/// the code has none (`TeamIdentifier=not set`, as ad-hoc signatures do).
pub fn parse_team_id(codesign_output: &str) -> Option<String> {
    codesign_output
        .lines()
        .find_map(|line| line.trim().strip_prefix("TeamIdentifier="))
        .map(str::trim)
        .filter(|id| !id.is_empty() && *id != "not set")
        .map(str::to_string)
}

/// The single `.app` directory in a mounted release `.dmg` (which also holds a
/// link to `/Applications`, a symlink and so not a directory entry we take).
pub fn find_unpacked_app(dir: &Path) -> Result<PathBuf, String> {
    let mut apps = std::fs::read_dir(dir)
        .map_err(|e| format!("read {}: {e}", dir.display()))?
        .filter_map(Result::ok)
        .map(|e| e.path())
        .filter(|p| {
            !p.is_symlink()
                && p.is_dir()
                && p.extension()
                    .is_some_and(|ext| ext.eq_ignore_ascii_case("app"))
        });
    match (apps.next(), apps.next()) {
        (Some(app), None) => Ok(app),
        (None, _) => Err("the downloaded disk image holds no .app bundle".to_string()),
        (Some(_), Some(_)) => {
            Err("the downloaded disk image holds more than one .app bundle".to_string())
        }
    }
}

/// Why an unpacked bundle may not replace the installed one, if it may not.
///
/// The facts come from `codesign`/`plutil` on the two bundles; this is the
/// decision alone, so it is tested without a Mac.
pub fn refuse_replacement(
    installed: &BundleFacts,
    candidate: &BundleFacts,
    version: &str,
) -> Option<String> {
    let Some(team) = installed.team_id.as_deref() else {
        return Some(
            "this copy of Fresh.app is not signed with a Developer ID, so there is no \
             signer to check an update against. Download the new version from the \
             releases page instead."
                .to_string(),
        );
    };
    if candidate.team_id.as_deref() != Some(team) {
        return Some(format!(
            "the downloaded Fresh.app is signed by team {}, not {team} like this one. \
             Nothing was changed.",
            candidate.team_id.as_deref().unwrap_or("(none)")
        ));
    }
    // Both must be read, and equal: two unreadable identifiers are not a
    // match.
    let same_app = matches!(
        (&installed.bundle_id, &candidate.bundle_id),
        (Some(a), Some(b)) if a == b
    );
    if !same_app {
        return Some(format!(
            "the downloaded app is {}, not {}. Nothing was changed.",
            candidate
                .bundle_id
                .as_deref()
                .unwrap_or("(no bundle identifier)"),
            installed
                .bundle_id
                .as_deref()
                .unwrap_or("(no bundle identifier)"),
        ));
    }
    if candidate.version.as_deref() != Some(version) {
        return Some(format!(
            "the downloaded app is version {}, not {version} as the release says. \
             Nothing was changed.",
            candidate.version.as_deref().unwrap_or("(unknown)")
        ));
    }
    None
}

/// What [`refuse_replacement`] needs to know about one bundle.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub struct BundleFacts {
    /// The signing Team ID, `None` for ad-hoc or unsigned code.
    pub team_id: Option<String>,
    /// `CFBundleIdentifier`.
    pub bundle_id: Option<String>,
    /// `CFBundleShortVersionString`.
    pub version: Option<String>,
}

/// Check that the bundle can be replaced where it is, before downloading
/// anything: its folder must be writable by this user and the bundle must be
/// theirs: a copy another account installed would be left half-replaced,
/// since its files cannot be removed by this user.
#[cfg(unix)]
pub fn check_replaceable(bundle: &Bundle) -> Result<(), String> {
    use std::os::unix::ffi::OsStrExt;
    use std::os::unix::fs::MetadataExt;

    let parent = bundle.parent();
    let c_parent = std::ffi::CString::new(parent.as_os_str().as_bytes())
        .map_err(|_| format!("{} is not a valid path", parent.display()))?;
    // SAFETY: a valid NUL-terminated path; `access` only reads it.
    let writable = unsafe { libc::access(c_parent.as_ptr(), libc::W_OK) } == 0;
    if !writable {
        return Err(format!(
            "{} is not writable by this user, so Fresh.app cannot be replaced there. \
             Download the new version from the releases page, or ask an administrator \
             to install it.",
            parent.display()
        ));
    }
    let meta = std::fs::metadata(&bundle.path)
        .map_err(|e| format!("cannot read {}: {e}", bundle.path.display()))?;
    // SAFETY: geteuid cannot fail.
    let me = unsafe { libc::geteuid() };
    if meta.uid() != me {
        return Err(format!(
            "{} belongs to another user, so this user cannot replace it. Ask them to \
             update it, or remove it and drag Fresh from the new .dmg into Applications \
             yourself.",
            bundle.path.display()
        ));
    }
    Ok(())
}

#[cfg(not(unix))]
pub fn check_replaceable(_bundle: &Bundle) -> Result<(), String> {
    Err("Fresh.app updates only run on macOS".to_string())
}

/// Copy the app off `dmg`, check it (see the module note) and swap it in for
/// `bundle`.
#[cfg(target_os = "macos")]
pub fn install(bundle: &Bundle, dmg: &[u8], version: &str) -> Result<(), String> {
    let installed = facts(&bundle.path)?;
    // Decided before any work, so an unsigned copy does not mount an image it
    // can never accept.
    if installed.team_id.is_none() {
        return Err(
            refuse_replacement(&installed, &BundleFacts::default(), version).unwrap_or_default(),
        );
    }

    let work = crate::staging::ephemeral_hidden_in(bundle.parent())?;
    let image = work.path().join("update.dmg");
    std::fs::write(&image, dmg).map_err(|e| format!("write {}: {e}", image.display()))?;
    let candidate = {
        let mounted = Mounted::attach(&image, &work.path().join("mnt"))?;
        let on_image = find_unpacked_app(&mounted.point)?;
        let name = on_image
            .file_name()
            .ok_or_else(|| "the app on the disk image has no name".to_string())?;
        let copied = work.path().join("unpacked").join(name);
        run(
            "/usr/bin/ditto",
            &[on_image.as_os_str(), copied.as_os_str()],
        )
        .map_err(|e| format!("copying the app off the disk image failed: {e}"))?;
        copied
        // `mounted` is detached here, whatever happened above.
    };

    println!("Verifying the app's signature ...");
    run(
        "/usr/bin/codesign",
        &[
            "--verify".as_ref(),
            "--deep".as_ref(),
            "--strict".as_ref(),
            candidate.as_os_str(),
        ],
    )
    .map_err(|e| format!("the downloaded Fresh.app does not have a valid signature: {e}"))?;
    let new = facts(&candidate)?;
    if let Some(why) = refuse_replacement(&installed, &new, version) {
        return Err(why);
    }
    println!("Checking it with Gatekeeper ...");
    run(
        "/usr/sbin/spctl",
        &[
            "--assess".as_ref(),
            "--type".as_ref(),
            "execute".as_ref(),
            candidate.as_os_str(),
        ],
    )
    .map_err(|e| format!("Gatekeeper does not accept the downloaded Fresh.app: {e}"))?;

    println!("Installing to {} ...", bundle.path.display());
    swap(&candidate, &bundle.path)?;
    // `candidate` now holds the previous bundle; it goes with `work`.
    drop(work);
    Ok(())
}

#[cfg(not(target_os = "macos"))]
pub fn install(_bundle: &Bundle, _dmg: &[u8], _version: &str) -> Result<(), String> {
    Err("Fresh.app updates only run on macOS".to_string())
}

/// A disk image attached for the length of this value: read-only, at a mount
/// point inside the private staging directory, not shown in Finder, and never
/// opened by it. Detached on drop, forcibly if it is busy, so an error part
/// way through does not leave a "Fresh" volume on the user's desktop.
#[cfg(target_os = "macos")]
struct Mounted {
    point: PathBuf,
}

#[cfg(target_os = "macos")]
impl Mounted {
    fn attach(image: &Path, point: &Path) -> Result<Mounted, String> {
        std::fs::create_dir(point).map_err(|e| format!("create {}: {e}", point.display()))?;
        run(
            "/usr/bin/hdiutil",
            &[
                "attach".as_ref(),
                "-readonly".as_ref(),
                "-nobrowse".as_ref(),
                "-noautoopen".as_ref(),
                "-mountpoint".as_ref(),
                point.as_os_str(),
                image.as_os_str(),
            ],
        )
        .map_err(|e| format!("could not open the downloaded disk image: {e}"))?;
        Ok(Mounted {
            point: point.to_path_buf(),
        })
    }
}

#[cfg(target_os = "macos")]
impl Drop for Mounted {
    fn drop(&mut self) {
        let detach = |force: bool| {
            let mut cmd = std::process::Command::new("/usr/bin/hdiutil");
            cmd.arg("detach").arg(&self.point);
            if force {
                cmd.arg("-force");
            }
            cmd.output().is_ok_and(|o| o.status.success())
        };
        if !detach(false) && !detach(true) {
            tracing::warn!(point = %self.point.display(), "could not detach the update disk image");
        }
    }
}

/// Signer, identifier and version of the bundle at `app`.
#[cfg(target_os = "macos")]
fn facts(app: &Path) -> Result<BundleFacts, String> {
    let out = std::process::Command::new("/usr/bin/codesign")
        .args(["-d", "--verbose=2"])
        .arg(app)
        .output()
        .map_err(|e| format!("cannot run codesign: {e}"))?;
    // codesign writes the details to stderr; an unsigned bundle exits non-zero
    // and has no Team ID, which `parse_team_id` reports as `None`.
    let team_id = parse_team_id(&String::from_utf8_lossy(&out.stderr));
    let plist = Bundle {
        path: app.to_path_buf(),
    }
    .info_plist();
    Ok(BundleFacts {
        team_id,
        bundle_id: plist_string(&plist, "CFBundleIdentifier"),
        version: plist_string(&plist, "CFBundleShortVersionString"),
    })
}

#[cfg(target_os = "macos")]
fn plist_string(plist: &Path, key: &str) -> Option<String> {
    // PlistBuddy, not `plutil -extract … raw`: the `raw` format arrived in
    // macOS 12, and the app supports 11.
    let out = std::process::Command::new("/usr/libexec/PlistBuddy")
        .arg("-c")
        .arg(format!("Print :{key}"))
        .arg(plist)
        .output()
        .ok()?;
    out.status
        .success()
        .then(|| String::from_utf8_lossy(&out.stdout).trim().to_string())
        .filter(|s| !s.is_empty())
}

#[cfg(target_os = "macos")]
fn run(program: &str, args: &[&std::ffi::OsStr]) -> Result<(), String> {
    let out = std::process::Command::new(program)
        .args(args)
        .output()
        .map_err(|e| format!("cannot run {program}: {e}"))?;
    if out.status.success() {
        Ok(())
    } else {
        let detail = String::from_utf8_lossy(&out.stderr).trim().to_string();
        Err(if detail.is_empty() {
            format!("{program} exited with {}", out.status)
        } else {
            detail
        })
    }
}

/// What to say when macOS refuses to let this process replace the bundle.
///
/// From macOS 13, App Management lets an app's bundle be changed only by the
/// app's own developer team or by an app the user allowed. An update started
/// inside Fresh qualifies; one typed in Terminal is Terminal's doing, and is
/// refused unless Terminal has that permission.
#[cfg(target_os = "macos")]
fn replace_failure(app: &Path, err: &std::io::Error) -> String {
    if err.raw_os_error() == Some(libc::EPERM) {
        format!(
            "macOS did not allow replacing {}: {err}. Use \"Update now\" inside Fresh, \
             or allow your terminal app under System Settings → Privacy & Security → \
             App Management and run the update again. Nothing was changed.",
            app.display()
        )
    } else {
        format!("could not replace {}: {err}", app.display())
    }
}

/// Exchange `new` and `old` atomically, or as nearly as the volume allows.
#[cfg(target_os = "macos")]
fn swap(new: &Path, old: &Path) -> Result<(), String> {
    use std::os::unix::ffi::OsStrExt;
    let c_new = std::ffi::CString::new(new.as_os_str().as_bytes()).map_err(|e| e.to_string())?;
    let c_old = std::ffi::CString::new(old.as_os_str().as_bytes()).map_err(|e| e.to_string())?;
    // SAFETY: two valid NUL-terminated paths.
    let rc = unsafe { libc::renamex_np(c_new.as_ptr(), c_old.as_ptr(), libc::RENAME_SWAP) };
    if rc == 0 {
        return Ok(());
    }
    let err = std::io::Error::last_os_error();
    // Not every volume can swap (HFS+, network shares): two renames, putting
    // the old bundle back if the second fails.
    if !matches!(err.raw_os_error(), Some(libc::ENOTSUP) | Some(libc::EINVAL)) {
        return Err(replace_failure(old, &err));
    }
    let aside = new.with_extension("previous");
    std::fs::rename(old, &aside).map_err(|e| replace_failure(old, &e))?;
    if let Err(e) = std::fs::rename(new, old) {
        let _ = std::fs::rename(&aside, old);
        return Err(format!("could not install the new Fresh.app: {e}"));
    }
    // Leave the previous bundle where the staging cleanup removes it.
    std::fs::rename(&aside, new).map_err(|e| format!("clean up the previous bundle: {e}"))
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn the_asset_is_the_one_macos_download_the_dmg() {
        assert_eq!(asset_name("0.5.12"), "fresh-gui-0.5.12-universal.dmg");
    }

    #[test]
    fn a_running_app_names_its_bundle() {
        let b = Bundle::of_executable(Path::new(
            "/Applications/Fresh.app/Contents/MacOS/fresh-gui",
        ))
        .unwrap();
        assert_eq!(b.path, Path::new("/Applications/Fresh.app"));
        assert_eq!(b.parent(), Path::new("/Applications"));
        assert!(Bundle::of_executable(Path::new("/usr/local/bin/fresh-gui")).is_err());
    }

    #[test]
    fn a_translocated_app_is_told_to_move_first() {
        let exe = Path::new(
            "/private/var/folders/xy/T/AppTranslocation/1234-ABCD/d/Fresh.app/Contents/MacOS/fresh-gui",
        );
        let err = Bundle::of_executable(exe).unwrap_err();
        assert!(err.contains("Applications"), "{err}");
    }

    #[test]
    fn the_team_id_is_read_from_codesign_output() {
        let signed = "Executable=/Applications/Fresh.app/Contents/MacOS/fresh-gui\n\
                      Identifier=dev.getfresh.Fresh\n\
                      Authority=Developer ID Application: Someone (ABCDE12345)\n\
                      TeamIdentifier=ABCDE12345\n";
        assert_eq!(parse_team_id(signed).as_deref(), Some("ABCDE12345"));
        let adhoc = "Signature=adhoc\nTeamIdentifier=not set\n";
        assert_eq!(parse_team_id(adhoc), None);
        assert_eq!(parse_team_id("code object is not signed at all"), None);
    }

    fn facts(team: Option<&str>, id: &str, version: &str) -> BundleFacts {
        BundleFacts {
            team_id: team.map(str::to_string),
            bundle_id: Some(id.to_string()),
            version: Some(version.to_string()),
        }
    }

    #[test]
    fn only_the_same_signer_s_announced_version_replaces_the_app() {
        let installed = facts(Some("TEAM1"), "dev.getfresh.Fresh", "0.5.11");
        let good = facts(Some("TEAM1"), "dev.getfresh.Fresh", "0.5.12");
        assert_eq!(refuse_replacement(&installed, &good, "0.5.12"), None);

        // Another signer, even a valid one.
        let other = facts(Some("TEAM2"), "dev.getfresh.Fresh", "0.5.12");
        assert!(refuse_replacement(&installed, &other, "0.5.12").is_some());
        // Unsigned.
        let unsigned = facts(None, "dev.getfresh.Fresh", "0.5.12");
        assert!(refuse_replacement(&installed, &unsigned, "0.5.12").is_some());
        // Another app by the same signer.
        let other_app = facts(Some("TEAM1"), "dev.getfresh.Other", "0.5.12");
        assert!(refuse_replacement(&installed, &other_app, "0.5.12").is_some());
        // Not the version the release announced (a relabelled older build).
        let old = facts(Some("TEAM1"), "dev.getfresh.Fresh", "0.5.10");
        assert!(refuse_replacement(&installed, &old, "0.5.12").is_some());
    }

    #[test]
    fn unreadable_bundle_identifiers_are_not_a_match() {
        let mut installed = facts(Some("TEAM1"), "x", "0.5.11");
        let mut candidate = facts(Some("TEAM1"), "x", "0.5.12");
        installed.bundle_id = None;
        candidate.bundle_id = None;
        assert!(refuse_replacement(&installed, &candidate, "0.5.12").is_some());
    }

    #[test]
    fn an_unsigned_install_never_updates_itself() {
        let installed = facts(None, "dev.getfresh.Fresh", "0.5.11");
        let good = facts(Some("TEAM1"), "dev.getfresh.Fresh", "0.5.12");
        let why = refuse_replacement(&installed, &good, "0.5.12").unwrap();
        assert!(why.contains("not signed"), "{why}");
    }

    #[test]
    fn the_image_must_hold_exactly_one_app() {
        let dir = tempfile::tempdir().unwrap();
        assert!(find_unpacked_app(dir.path()).is_err());
        // The .dmg's drag target, and a symlinked app, are never taken for it.
        #[cfg(unix)]
        {
            std::os::unix::fs::symlink("/Applications", dir.path().join("Applications")).unwrap();
            let elsewhere = tempfile::tempdir().unwrap();
            std::fs::create_dir(elsewhere.path().join("Real.app")).unwrap();
            std::os::unix::fs::symlink(
                elsewhere.path().join("Real.app"),
                dir.path().join("Link.app"),
            )
            .unwrap();
            assert!(find_unpacked_app(dir.path()).is_err());
        }
        std::fs::create_dir(dir.path().join("Fresh.app")).unwrap();
        assert_eq!(
            find_unpacked_app(dir.path()).unwrap(),
            dir.path().join("Fresh.app")
        );
        std::fs::create_dir(dir.path().join("Other.app")).unwrap();
        assert!(find_unpacked_app(dir.path()).is_err());
    }

    #[cfg(unix)]
    #[test]
    fn a_bundle_this_user_owns_in_a_writable_folder_is_replaceable() {
        let dir = tempfile::tempdir().unwrap();
        let app = dir.path().join("Fresh.app");
        std::fs::create_dir(&app).unwrap();
        assert_eq!(check_replaceable(&Bundle { path: app }), Ok(()));
    }
}
