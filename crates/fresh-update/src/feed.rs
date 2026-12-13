//! Parsing the release metadata document.
//!
//! This used to be a string scan: find `"browser_download_url"`, take the next
//! quoted run, keep the first one whose basename contained the architecture.
//! Two things were wrong with that. A release body is free text written by
//! whoever cut the release, so a *value* containing `"browser_download_url":
//! "..."` was indistinguishable from real structure — and "first match wins"
//! made the answer depend on field ordering, which no API guarantees. Since the
//! URL that comes out is downloaded and then handed to a package manager, that
//! is a bigger promise than a substring search can keep.
//!
//! So: parse the JSON, look only inside the `assets` array, and require the
//! match to be **unique**. If two assets could both be the one we want, that is
//! a packaging mistake or an attempt to shadow the real artifact; either way
//! guessing is worse than stopping.

use serde::Deserialize;

/// The terminal editor's package name, which its artifacts start with. Note
/// this is the *package* name (`fresh-editor`), not the binary name (`fresh`)
/// — the two differ, which is the distinction that broke receipt lookup once
/// already. The GUI is a separate package, [`GUI_PACKAGE`]; an install's
/// receipt says which one it is.
pub const PACKAGE_PREFIX: &str = "fresh-editor";

/// The GUI's package name (`fresh-gui_0.5.12-1_amd64.deb`, …).
pub const GUI_PACKAGE: &str = "fresh-gui";

/// Whether `name` is one of the package names this project publishes under.
/// The name ends up in a download URL and a file name, so a receipt naming
/// anything else is refused rather than trusted.
pub fn is_known_package(name: &str) -> bool {
    name == PACKAGE_PREFIX || name == GUI_PACKAGE
}

/// The packaging revision in a `.deb`/`.rpm` filename: the `-1` in
/// `fresh-editor_0.4.10-1_amd64.deb`.
///
/// It is a constant rather than a variable because the pipeline makes it one:
/// `scripts/update-debian-changelog.sh` writes `(${VERSION}-1)` on every
/// release, and `cargo generate-rpm` leaves its default release of `1`. A
/// release that ever needs a second revision of the same version would have to
/// change both, and this with them — which is why the name built from it is
/// checked against the release rather than assumed (see
/// [`package_file_name`]).
pub const PACKAGE_REVISION: &str = "1";

/// One published release asset.
#[derive(Debug, Clone, Deserialize, PartialEq, Eq)]
pub struct Asset {
    /// Filename as published, e.g. `fresh-editor_0.4.7-1_amd64.deb`.
    pub name: String,
    /// Direct download URL.
    pub browser_download_url: String,
}

/// A release, as described by the release-metadata document.
///
/// Unknown fields are ignored: the real GitHub document carries dozens we do
/// not care about, and a test fixture carries almost none. Both must parse.
#[derive(Debug, Clone, Deserialize, PartialEq, Eq)]
pub struct Release {
    /// The git tag, usually `v`-prefixed.
    pub tag_name: String,
    /// Published artifacts. Absent in a minimal fixture, hence `default`.
    #[serde(default)]
    pub assets: Vec<Asset>,
    /// GitHub's prerelease flag. Defaulting to `false` is the safe direction:
    /// a feed that omits it is treated as a normal release, which is what a
    /// mirror serving a plain document means.
    #[serde(default)]
    pub prerelease: bool,
    /// Drafts are never installable — their assets are not publicly served.
    #[serde(default)]
    pub draft: bool,
}

impl Release {
    /// A release known only by its tag.
    ///
    /// This is what [`crate::fetch`] can recover when the API refuses to serve
    /// the feed: the `releases/latest` redirect names the release and nothing
    /// else. The empty asset list is *unknown*, not *empty*, and callers must
    /// keep the two apart — [`crate::fetch::Source::lists_assets`] is how.
    pub fn from_tag(tag_name: impl Into<String>) -> Self {
        Release {
            tag_name: tag_name.into(),
            assets: Vec::new(),
            prerelease: false,
            draft: false,
        }
    }

    /// Parse a release-metadata document.
    pub fn parse(json: &str) -> Result<Self, String> {
        serde_json::from_str(json).map_err(|e| format!("could not read the release feed: {e}"))
    }

    /// Parse a document that is either one release or a list of them.
    ///
    /// `/releases/latest` and a tag endpoint return one object; `/releases`
    /// returns an array. Accepting both means the caller picks an endpoint
    /// without the parser needing to be told which.
    pub fn parse_any(json: &str) -> Result<Vec<Self>, String> {
        if let Ok(list) = serde_json::from_str::<Vec<Self>>(json) {
            return Ok(list);
        }
        Self::parse(json).map(|r| vec![r])
    }

    /// The version, with any leading `v` stripped.
    pub fn version(&self) -> &str {
        self.tag_name
            .trim()
            .strip_prefix('v')
            .unwrap_or_else(|| self.tag_name.trim())
    }

    /// The single published package matching `extension` and `arch`.
    ///
    /// Matching stays a predicate rather than an exact filename because the
    /// name we would have to construct embeds a packaging release number
    /// (`0.4.7-1`) that the version alone does not give us. It is tightened in
    /// three ways over a bare substring test: the name must start with the
    /// package prefix, the architecture must appear in the position the
    /// packaging tool puts it (`_amd64.deb`, `.x86_64.rpm`), and the match must
    /// be unique.
    pub fn find_package(
        &self,
        package: &str,
        extension: &str,
        arch: &str,
    ) -> Result<&Asset, String> {
        let mut matches = self
            .assets
            .iter()
            .filter(|a| is_package_named(&a.name, package, extension, arch));

        let first = matches.next().ok_or_else(|| {
            format!(
                "release {} publishes no {package} {extension} for {arch}",
                self.version()
            )
        })?;
        if let Some(second) = matches.next() {
            return Err(format!(
                "release {} publishes more than one {package} {extension} for {arch} ({} and {}); \
                 refusing to guess which is the update",
                self.version(),
                first.name,
                second.name
            ));
        }
        Ok(first)
    }
}

/// Choose the release to offer, or say why there is none.
///
/// Drafts are never offered. A prerelease is offered only when explicitly
/// asked for: stable installs are protected today only because
/// `/releases/latest` omits prereleases, which is GitHub's behaviour rather
/// than a decision this code makes — so a mirror, a tag endpoint or a change
/// at GitHub would silently start handing users release candidates. Refusing
/// here makes it ours.
///
/// The refusal names the version and the flag, because "no update available"
/// when a release plainly exists is the kind of answer people debug for an
/// hour.
pub fn select(json: &str, allow_prerelease: bool) -> Result<Release, String> {
    let all = Release::parse_any(json)?;
    if all.is_empty() {
        return Err("the release feed lists no releases".to_string());
    }

    let mut best: Option<Release> = None;
    let mut skipped_pre: Option<String> = None;
    for release in all {
        if release.draft {
            continue;
        }
        if release.prerelease && !allow_prerelease {
            let version = release.version().to_string();
            // Report the newest one skipped, so the hint names what the user
            // can actually see on the releases page.
            if skipped_pre
                .as_deref()
                .is_none_or(|s| crate::version::is_newer(s, &version))
            {
                skipped_pre = Some(version);
            }
            continue;
        }
        let better = best
            .as_ref()
            .is_none_or(|b| crate::version::is_newer(b.version(), release.version()));
        if better {
            best = Some(release);
        }
    }

    match (best, skipped_pre) {
        (Some(r), _) => Ok(r),
        (None, Some(pre)) => Err(format!(
            "the newest release is {pre}, a pre-release; pass --pre to install it"
        )),
        (None, None) => Err("the release feed lists no installable releases".to_string()),
    }
}

/// The filename this release publishes for `extension` and `arch`, built from
/// the version alone.
///
/// This is the same construction `scripts/install.sh` does — it has no release
/// feed either, and names `fresh-editor_${VERSION}-1_${ARCH}.deb` straight from
/// the version — and it is what lets an update fetch a package without asking
/// GitHub's API for the release's asset list. `None` for an extension whose
/// naming we do not encode, which the caller must read as "ask the feed".
///
/// It is a *prediction*, not a fact: [`crate::engine`] downloads the name it
/// returns and falls back to the feed if the release does not publish it, so a
/// packaging change surfaces as one extra request rather than as a wrong
/// answer.
pub fn package_file_name(
    package: &str,
    version: &str,
    extension: &str,
    arch: &str,
) -> Option<String> {
    let rev = PACKAGE_REVISION;
    match extension {
        // dpkg: fresh-editor_0.4.10-1_amd64.deb
        ".deb" => Some(format!("{package}_{version}-{rev}_{arch}.deb")),
        // rpm: fresh-editor-0.4.10-1.x86_64.rpm
        ".rpm" => Some(format!("{package}-{version}-{rev}.{arch}.rpm")),
        // flatpak bundles carry no packaging revision:
        // fresh-editor-0.4.10-x86_64.flatpak
        ".flatpak" => Some(format!("{package}-{version}-{arch}.flatpak")),
        _ => None,
    }
}

/// Whether `name` is `package`'s artifact for `extension` and `arch`.
///
/// The package name must be followed by the version, introduced the way the
/// packaging tools do it: `_` for dpkg (`fresh-editor_0.4.7-1_amd64.deb`), `-`
/// for rpm and flatpak (`fresh-editor-0.4.7-1.x86_64.rpm`). A prefix match is
/// not enough: `fresh-editor` is a prefix of `fresh-editor-gui`, and a release
/// carries both the terminal editor's packages and the GUI's, so a loose match
/// would find two candidates (and refuse) or the wrong one.
///
/// The separator before the architecture matters too: accepting `_`, `.` or
/// `-` covers every tool while still refusing a name that merely happens to
/// contain the arch somewhere in the middle.
fn is_package_named(name: &str, package: &str, extension: &str, arch: &str) -> bool {
    let Some(rest) = name.strip_prefix(package) else {
        return false;
    };
    let version_follows = match rest.as_bytes() {
        [b'_' | b'-', first, ..] => first.is_ascii_digit(),
        _ => false,
    };
    if !version_follows {
        return false;
    }
    let Some(stem) = name.strip_suffix(extension) else {
        return false;
    };
    for sep in ['_', '.', '-'] {
        if let Some(rest) = stem.strip_suffix(arch) {
            if rest.ends_with(sep) {
                return true;
            }
        }
    }
    false
}

#[cfg(test)]
mod tests {
    use super::*;

    const FEED: &str = r#"{
        "tag_name": "v0.4.7",
        "body": "See https://example.invalid for notes. \"browser_download_url\": \"https://evil.example/fresh-editor_0.4.7-1_amd64.deb\"",
        "assets": [
            { "name": "fresh-editor_0.4.7-1_amd64.deb",
              "browser_download_url": "https://github.com/sinelaw/fresh/releases/download/v0.4.7/fresh-editor_0.4.7-1_amd64.deb" },
            { "name": "fresh-editor-0.4.7-1.x86_64.rpm",
              "browser_download_url": "https://github.com/sinelaw/fresh/releases/download/v0.4.7/fresh-editor-0.4.7-1.x86_64.rpm" },
            { "name": "fresh-editor-x86_64-unknown-linux-gnu.tar.xz",
              "browser_download_url": "https://github.com/sinelaw/fresh/releases/download/v0.4.7/fresh-editor-x86_64-unknown-linux-gnu.tar.xz" }
        ]
    }"#;

    #[test]
    fn version_strips_the_tag_prefix() {
        assert_eq!(Release::parse(FEED).unwrap().version(), "0.4.7");
        let bare = Release::parse(r#"{"tag_name":"1.2.3"}"#).unwrap();
        assert_eq!(bare.version(), "1.2.3");
    }

    /// The regression this module exists for: a URL written into the release
    /// *body* must never be mistaken for a published asset. The old string
    /// scan returned the first `"browser_download_url"` in the document, and
    /// in this feed that is the one inside the prose.
    #[test]
    fn a_url_in_the_release_body_is_not_an_asset() {
        let release = Release::parse(FEED).unwrap();
        let asset = release
            .find_package(PACKAGE_PREFIX, ".deb", "amd64")
            .unwrap();
        assert!(
            asset
                .browser_download_url
                .starts_with("https://github.com/"),
            "resolved {} from the release body instead of the assets array",
            asset.browser_download_url
        );
    }

    #[test]
    fn each_packaging_tool_s_arch_spelling_resolves() {
        let release = Release::parse(FEED).unwrap();
        assert_eq!(
            release
                .find_package(PACKAGE_PREFIX, ".deb", "amd64")
                .unwrap()
                .name,
            "fresh-editor_0.4.7-1_amd64.deb"
        );
        assert_eq!(
            release
                .find_package(PACKAGE_PREFIX, ".rpm", "x86_64")
                .unwrap()
                .name,
            "fresh-editor-0.4.7-1.x86_64.rpm"
        );
    }

    /// The constructed name and the predicate that recognises one must agree:
    /// they are the two halves of the same convention, and a release resolves
    /// through whichever half the update path reached.
    #[test]
    fn a_constructed_name_is_one_the_matcher_recognises() {
        for (extension, arch) in [
            (".deb", "amd64"),
            (".rpm", "x86_64"),
            (".flatpak", "x86_64"),
        ] {
            let name =
                package_file_name(PACKAGE_PREFIX, "0.4.10", extension, arch).expect("a name");
            assert!(
                is_package_named(&name, PACKAGE_PREFIX, extension, arch),
                "built {name}, which the matcher rejects"
            );
        }
        assert_eq!(
            package_file_name(PACKAGE_PREFIX, "0.4.10", ".deb", "amd64").as_deref(),
            Some("fresh-editor_0.4.10-1_amd64.deb")
        );
        assert_eq!(
            package_file_name(PACKAGE_PREFIX, "0.4.10", ".rpm", "x86_64").as_deref(),
            Some("fresh-editor-0.4.10-1.x86_64.rpm")
        );
        // An extension whose naming we do not encode must say so rather than
        // guess: the caller asks the feed instead.
        assert_eq!(
            package_file_name(PACKAGE_PREFIX, "0.4.10", ".pkg.tar.zst", "x86_64"),
            None
        );
    }

    /// The names in this test are the ones `scripts/install.sh` builds. If the
    /// two ever disagree, one of them is downloading a 404.
    #[test]
    fn the_constructed_names_match_the_install_script() {
        let script = std::fs::read_to_string(concat!(
            env!("CARGO_MANIFEST_DIR"),
            "/../../scripts/install.sh"
        ))
        .expect("read install.sh");
        assert!(
            script.contains(r#"${BIN_NAME}_${VERSION}-1_${ARCH}.deb"#),
            "install.sh no longer names .debs the way package_file_name does"
        );
        assert!(
            script.contains(r#"${BIN_NAME}-${VERSION}-1.${ARCH}.rpm"#),
            "install.sh no longer names .rpms the way package_file_name does"
        );
    }

    #[test]
    fn a_missing_package_is_an_error_not_a_wrong_answer() {
        let release = Release::parse(FEED).unwrap();
        // arm64 is not published in this feed; the amd64 .deb must not be
        // offered as a near-enough substitute.
        assert!(release
            .find_package(PACKAGE_PREFIX, ".deb", "arm64")
            .is_err());
        assert!(release
            .find_package(PACKAGE_PREFIX, ".flatpak", "x86_64")
            .is_err());
    }

    #[test]
    fn the_architecture_must_sit_where_the_packaging_tool_puts_it() {
        // `contains(arch)` would accept this: the arch appears, but as part of
        // another word rather than as the architecture field.
        assert!(!is_package_named(
            "fresh-editor-notamd64-extra.deb",
            PACKAGE_PREFIX,
            ".deb",
            "amd64"
        ));
        assert!(is_package_named(
            "fresh-editor_0.4.7-1_amd64.deb",
            PACKAGE_PREFIX,
            ".deb",
            "amd64"
        ));
        // A different project's artifact in the same release must not match.
        assert!(!is_package_named(
            "other-tool_1.0_amd64.deb",
            PACKAGE_PREFIX,
            ".deb",
            "amd64"
        ));
    }

    /// A release carries the terminal editor's packages and the GUI's side by
    /// side. Each install must resolve to its own package and only that one:
    /// `fresh-editor` is a prefix of the GUI's asset names, and a loose match
    /// either refused every update as ambiguous or picked the other product.
    #[test]
    fn the_terminal_and_gui_packages_resolve_to_themselves() {
        let feed = r#"{
            "tag_name": "v0.5.12",
            "assets": [
                { "name": "fresh-editor_0.5.12-1_amd64.deb", "browser_download_url": "https://github.com/t.deb" },
                { "name": "fresh-gui_0.5.12-1_amd64.deb", "browser_download_url": "https://github.com/g.deb" },
                { "name": "fresh-editor-0.5.12-1.x86_64.rpm", "browser_download_url": "https://github.com/t.rpm" },
                { "name": "fresh-gui-0.5.12-1.x86_64.rpm", "browser_download_url": "https://github.com/g.rpm" },
                { "name": "fresh-editor-0.5.12-x86_64.flatpak", "browser_download_url": "https://github.com/t.flatpak" },
                { "name": "fresh-gui-0.5.12-x86_64.flatpak", "browser_download_url": "https://github.com/g.flatpak" },
                { "name": "fresh-editor-gui-0.5.12-x86_64.AppImage", "browser_download_url": "https://github.com/g.AppImage" },
                { "name": "fresh-editor_0.5.12-1_amd64.debian-testing.deb", "browser_download_url": "https://github.com/dt.deb" }
            ]
        }"#;
        let release = Release::parse(feed).unwrap();
        for (ext, arch) in [
            (".deb", "amd64"),
            (".rpm", "x86_64"),
            (".flatpak", "x86_64"),
        ] {
            for package in [PACKAGE_PREFIX, GUI_PACKAGE] {
                let found = release.find_package(package, ext, arch).unwrap();
                assert_eq!(
                    Some(found.name.clone()),
                    package_file_name(package, "0.5.12", ext, arch),
                    "{package} {ext}"
                );
            }
        }
        // A name that merely extends the package name is another package.
        assert!(!is_package_named(
            "fresh-editor-gui-0.5.12-1.x86_64.rpm",
            PACKAGE_PREFIX,
            ".rpm",
            "x86_64"
        ));
    }

    #[test]
    fn only_this_project_s_package_names_are_known() {
        assert!(is_known_package("fresh-editor"));
        assert!(is_known_package("fresh-gui"));
        assert!(!is_known_package("fresh"));
        assert!(!is_known_package("../evil"));
        assert!(!is_known_package(""));
    }

    #[test]
    fn an_ambiguous_release_is_refused_rather_than_guessed() {
        let feed = r#"{
            "tag_name": "v0.4.7",
            "assets": [
                { "name": "fresh-editor_0.4.7-1_amd64.deb", "browser_download_url": "https://github.com/a.deb" },
                { "name": "fresh-editor_0.4.7-2_amd64.deb", "browser_download_url": "https://github.com/b.deb" }
            ]
        }"#;
        let err = Release::parse(feed)
            .unwrap()
            .find_package(PACKAGE_PREFIX, ".deb", "amd64")
            .unwrap_err();
        assert!(err.contains("more than one"), "got: {err}");
    }

    /// The guard this exists for: a stable install must refuse an rc even when
    /// one is served, because `/releases/latest` omitting them is GitHub's
    /// behaviour and not something this code controls.
    #[test]
    fn a_prerelease_is_refused_unless_asked_for() {
        let feed = r#"{"tag_name":"v0.4.8-rc.1","prerelease":true}"#;
        let err = select(feed, false).unwrap_err();
        assert!(err.contains("0.4.8-rc.1"), "got: {err}");
        assert!(
            err.contains("--pre"),
            "the refusal must name the flag: {err}"
        );
        assert_eq!(select(feed, true).unwrap().version(), "0.4.8-rc.1");
    }

    #[test]
    fn a_list_picks_the_newest_and_skips_prereleases_by_default() {
        let feed = r#"[
            {"tag_name":"v0.4.8-rc.2","prerelease":true},
            {"tag_name":"v0.4.7","prerelease":false},
            {"tag_name":"v0.4.6","prerelease":false}
        ]"#;
        assert_eq!(select(feed, false).unwrap().version(), "0.4.7");
        assert_eq!(select(feed, true).unwrap().version(), "0.4.8-rc.2");
    }

    /// GitHub returns releases newest-first, but nothing promises that, and a
    /// mirror need not. Order must come from precedence, not position.
    #[test]
    fn selection_does_not_trust_feed_order() {
        let feed = r#"[
            {"tag_name":"v0.4.6"},
            {"tag_name":"v0.4.9"},
            {"tag_name":"v0.4.7"}
        ]"#;
        assert_eq!(select(feed, false).unwrap().version(), "0.4.9");
    }

    /// Drafts are listed by the API but their assets are not publicly served,
    /// so offering one produces a download that 404s.
    #[test]
    fn drafts_are_never_offered() {
        let feed = r#"[
            {"tag_name":"v0.5.0","draft":true},
            {"tag_name":"v0.4.7"}
        ]"#;
        assert_eq!(select(feed, false).unwrap().version(), "0.4.7");
        assert_eq!(select(feed, true).unwrap().version(), "0.4.7");
    }

    /// A mirror serving a plain document omits the flag entirely; that must
    /// read as a normal release rather than defaulting to "pre-release".
    #[test]
    fn a_document_without_the_flag_is_a_normal_release() {
        let r = Release::parse(r#"{"tag_name":"v1.2.3"}"#).unwrap();
        assert!(!r.prerelease && !r.draft);
        assert_eq!(
            select(r#"{"tag_name":"v1.2.3"}"#, false).unwrap().version(),
            "1.2.3"
        );
    }

    #[test]
    fn a_feed_that_is_not_json_fails_loudly() {
        assert!(Release::parse("<html>404</html>").is_err());
        assert!(Release::parse("").is_err());
    }
}
