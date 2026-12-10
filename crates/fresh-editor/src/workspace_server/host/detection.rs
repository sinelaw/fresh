//! What tells a terminal's program is waiting on the user: the rules that
//! read a question on its screen, and the timings its output is judged by
//! (when it counts as working, as quiet, as having done work).
//!
//! One set for the process, used for every workspace's terminals and shown
//! by every client. Built in, replaced by a rules file in the data folder
//! (`orchestrator/detection-rules.json`) when there is a usable one, and by
//! a newer published set when the orchestrator asks for one from a URL
//! (`detection.load`). Agent programs redesign their screens often, so the
//! rules are data.
//!
//! A rules file: `{"version": 3, "blocked": ["regex", ...], "idleAfterMs":
//! 5000, "workMinMs": 1500, "recentLines": 6}` (the timings optional). Rules
//! are case-insensitive; one that does not compile is dropped, and a file
//! with none usable leaves the built-ins. The regex engine runs in linear
//! time, so a rule from a URL can be slow only by its size, which is
//! bounded.

use regex::{Regex, RegexBuilder};
use serde_json::{json, Value};
use std::path::{Path, PathBuf};
use std::sync::atomic::{AtomicBool, Ordering};
use std::sync::{Arc, Mutex, OnceLock, RwLock};
use std::time::Duration;

/// The lines that read as a program waiting on the user, generic across
/// Claude Code, Codex, Aider, Gemini and a shell's `read -p`.
const BUILTIN: &[&str] = &[
    r"\(y/n\)|\[y/n\]|\(yes/no\)",
    r"\bdo you want to\b",
    r"\b(proceed|continue|allow|approve|confirm|accept)\?",
    r"\bpress (enter|return)\b",
    r"[❯>]\s*1[.)]\s*yes",
    r"\bdon'?t ask again\b",
    r"\bwaiting for (your )?(input|approval|confirmation)\b",
    r"\besc(ape)? to cancel\b",
    // A selection menu's footer ("Enter to confirm · Esc to cancel").
    r"\benter to (confirm|select|continue)\b",
    // Claude Code's first-run screens, which end in nothing the rules
    // above read as a question: the theme picker and the sign-in picker.
    r"\bsyntax theme: .*\(ctrl\+t to (disable|enable)\)",
    r"\bselect login method\b",
];

const BUILTIN_VERSION: f64 = 2.0;

/// Bounds on what a rules file may ask for: a file of ten thousand rules
/// would be slow whatever they are.
const MAX_RULES: usize = 64;
const MAX_RULE_LEN: usize = 200;

/// The rules in force and the timings with them.
pub struct Rules {
    pub version: f64,
    /// Where they came from: `built-in`, `file` or `url`.
    pub source: &'static str,
    /// Their sources, in order; a rule that did not compile is not here.
    pub blocked: Vec<String>,
    compiled: Vec<Regex>,
    /// Output within this long is work going on.
    pub idle_after: Duration,
    /// A run of output at least this long is work done.
    pub work_min: Duration,
    /// How many of the screen's last lines are read for a question.
    pub recent_lines: usize,
}

/// A line on screen that reads as a question, and the rule that read it so.
#[derive(Clone, Debug, PartialEq)]
pub struct Question {
    pub line: String,
    pub rule: String,
    /// The rule's place among the rules in force.
    pub index: usize,
}

impl Question {
    pub fn json(&self) -> Value {
        json!({"line": self.line, "rule": self.rule, "index": self.index})
    }
}

impl Rules {
    pub(crate) fn builtin() -> Self {
        // Compiled once for the process: they never change, and compiling
        // them was most of what starting a workspace server cost (every
        // editor, every test harness). A compiled `Regex` is shared, not
        // copied, by `clone`.
        static COMPILED: std::sync::LazyLock<(Vec<String>, Vec<Regex>)> =
            std::sync::LazyLock::new(|| {
                let (blocked, compiled, _) =
                    compile(BUILTIN.iter().map(|s| s.to_string()).collect());
                (blocked, compiled)
            });
        let (blocked, compiled) = COMPILED.clone();
        Rules {
            version: BUILTIN_VERSION,
            source: "built-in",
            blocked,
            compiled,
            idle_after: Duration::from_millis(5000),
            work_min: Duration::from_millis(1500),
            recent_lines: 6,
        }
    }

    /// The last of `lines` that a rule reads as a question.
    pub fn question(&self, lines: &[String]) -> Option<Question> {
        lines.iter().rev().find_map(|line| {
            let index = self.compiled.iter().position(|re| re.is_match(line))?;
            Some(Question {
                line: line.clone(),
                rule: self.blocked[index].clone(),
                index,
            })
        })
    }

    /// What `detection.*` and `detection.rules` give.
    fn json(&self) -> Value {
        json!({
            "version": self.version, "source": self.source, "rules": self.blocked.len(),
            "idle_after_ms": self.idle_after.as_millis() as u64,
            "work_min_ms": self.work_min.as_millis() as u64,
            "recent_lines": self.recent_lines,
        })
    }
}

/// Compile rules case-insensitively, keeping those that compile; with what
/// was said about the rest.
fn compile(sources: Vec<String>) -> (Vec<String>, Vec<Regex>, Vec<String>) {
    let mut kept = Vec::new();
    let mut compiled = Vec::new();
    let mut said = Vec::new();
    for src in sources {
        match RegexBuilder::new(&src).case_insensitive(true).build() {
            Ok(re) => {
                kept.push(src);
                compiled.push(re);
            }
            Err(_) => said.push(format!("detection rule does not compile, skipped: {src}")),
        }
    }
    (kept, compiled, said)
}

/// A rules file as read, before its rules are compiled.
struct File {
    version: f64,
    blocked: Vec<String>,
    idle_after_ms: Option<f64>,
    work_min_ms: Option<f64>,
    recent_lines: Option<f64>,
    text: String,
}

fn parse(text: &str) -> Option<File> {
    let v: Value = serde_json::from_str(text).ok()?;
    let version = v.get("version")?.as_f64().filter(|n| n.is_finite())?;
    let blocked: Vec<String> = v
        .get("blocked")?
        .as_array()?
        .iter()
        .filter_map(Value::as_str)
        .filter(|s| !s.is_empty())
        .map(str::to_string)
        .collect();
    if blocked.is_empty() {
        return None;
    }
    let num = |k: &str| v.get(k).and_then(Value::as_f64).filter(|n| *n > 0.0);
    Some(File {
        version,
        blocked,
        idle_after_ms: num("idleAfterMs"),
        work_min_ms: num("workMinMs"),
        recent_lines: num("recentLines"),
        text: text.to_string(),
    })
}

fn clamp(v: Option<f64>, lo: f64, hi: f64, default: f64) -> f64 {
    v.map_or(default, |v| v.clamp(lo, hi))
}

/// The rules a file gives, or none when not one of its rules is usable;
/// with what was said about the ones dropped.
fn rules_of(file: &File, source: &'static str) -> (Option<Rules>, Vec<String>) {
    let mut said = Vec::new();
    let long = file
        .blocked
        .iter()
        .filter(|p| p.len() > MAX_RULE_LEN)
        .count();
    if long > 0 {
        said.push(format!(
            "{long} detection rule(s) over {MAX_RULE_LEN} characters, skipped"
        ));
    }
    let sources: Vec<String> = file
        .blocked
        .iter()
        .filter(|p| p.len() <= MAX_RULE_LEN)
        .take(MAX_RULES)
        .cloned()
        .collect();
    let (blocked, compiled, dropped) = compile(sources);
    said.extend(dropped);
    if compiled.is_empty() {
        return (None, said);
    }
    let rules = Rules {
        version: file.version,
        source,
        blocked,
        compiled,
        idle_after: Duration::from_millis(
            clamp(file.idle_after_ms, 1000.0, 120_000.0, 5000.0) as u64
        ),
        work_min: Duration::from_millis(clamp(file.work_min_ms, 200.0, 60_000.0, 1500.0) as u64),
        recent_lines: clamp(file.recent_lines, 1.0, 50.0, 6.0) as usize,
    };
    (Some(rules), said)
}

/// The process's rules, and loading them.
pub struct Detection {
    rules: RwLock<Arc<Rules>>,
    /// The folder the rules file is kept in, once known.
    dir: OnceLock<Option<PathBuf>>,
    /// The rules file the last load could not use, by name.
    problem: Mutex<Option<String>>,
    /// A download is running: another waits for none, it is skipped.
    fetching: AtomicBool,
}

impl Default for Detection {
    fn default() -> Self {
        Detection {
            rules: RwLock::new(Arc::new(Rules::builtin())),
            dir: OnceLock::new(),
            problem: Mutex::new(None),
            fetching: AtomicBool::new(false),
        }
    }
}

/// What a load said, to the user: (`warn` or `info`, text).
pub type Said = Vec<(&'static str, String)>;

impl Detection {
    /// The rules in force.
    pub fn rules(&self) -> Arc<Rules> {
        self.rules.read().unwrap().clone()
    }

    /// Keep the rules file in `dir`, and take its rules: the first call
    /// decides, later ones change nothing.
    pub fn init(&self, dir: impl FnOnce() -> Option<PathBuf>) {
        let mut first = false;
        self.dir.get_or_init(|| {
            first = true;
            dir()
        });
        if first {
            for (_, text) in self.load_file() {
                tracing::warn!("{text}");
            }
        }
    }

    fn file(&self) -> Option<PathBuf> {
        self.dir
            .get()
            .cloned()
            .flatten()
            .map(|d| d.join("detection-rules.json"))
    }

    /// Take the rules file's rules (the built-ins without one), and the
    /// version it holds.
    fn load_file(&self) -> Said {
        let mut said = Said::new();
        *self.problem.lock().unwrap() = None;
        let Some(path) = self.file() else {
            return said;
        };
        let Ok(text) = std::fs::read_to_string(&path) else {
            *self.rules.write().unwrap() = Arc::new(Rules::builtin());
            return said;
        };
        let name = path
            .file_name()
            .map(|n| n.to_string_lossy().into_owned())
            .unwrap_or_default();
        let (rules, dropped) = match parse(&text) {
            Some(file) => rules_of(&file, "file"),
            None => (None, vec![]),
        };
        said.extend(dropped.into_iter().map(|t| ("warn", t)));
        match rules {
            Some(r) => *self.rules.write().unwrap() = Arc::new(r),
            None => {
                said.push((
                    "warn",
                    format!(
                        "{} has no usable detection rules, using the built-ins",
                        path.display()
                    ),
                ));
                *self.problem.lock().unwrap() = Some(name);
                *self.rules.write().unwrap() = Arc::new(Rules::builtin());
            }
        }
        said
    }

    /// Read the rules file again, then, with `url`, download the published
    /// set and take it (and keep it in the file) when it is newer and has a
    /// usable rule. Gives the rules in force and what reading the file
    /// said; the download runs on its own thread, and `fetched` gets the
    /// same once it is over.
    pub fn load(
        self: &Arc<Self>,
        url: Option<&str>,
        fetched: impl FnOnce(Value) + Send + 'static,
    ) -> Value {
        let mut said = self.load_file();
        let Some(url) = url.map(str::trim).filter(|u| !u.is_empty()) else {
            return self.report(said);
        };
        let lower = url.to_ascii_lowercase();
        if !(lower.starts_with("http://") || lower.starts_with("https://")) {
            said.push((
                "warn",
                format!("detection_rules_url must be http(s): {url}"),
            ));
            return self.report(said);
        }
        // One at a time: two would write the same scratch file.
        if !self.fetching.swap(true, Ordering::SeqCst) {
            let me = self.clone();
            let url = url.to_string();
            std::thread::spawn(move || {
                let said = me.fetch(&url);
                me.fetching.store(false, Ordering::SeqCst);
                fetched(me.report(said));
            });
        }
        self.report(said)
    }

    fn fetch(&self, url: &str) -> Said {
        let mut said = Said::new();
        let Some(path) = self.file() else {
            return said;
        };
        let scratch = path.with_file_name("detection-rules.fetched.json");
        if let Some(dir) = path.parent() {
            let _ = std::fs::create_dir_all(dir);
        }
        let got = crate::services::http::download_to_file(url, &scratch, &[]);
        let text = match got {
            Ok(status) if (200..300).contains(&status) => {
                std::fs::read_to_string(&scratch).unwrap_or_default()
            }
            Ok(status) => {
                said.push((
                    "warn",
                    format!("could not fetch detection rules from {url}: HTTP {status}"),
                ));
                return said;
            }
            Err(e) => {
                said.push((
                    "warn",
                    format!("could not fetch detection rules from {url}: {e}"),
                ));
                return said;
            }
        };
        let _ = std::fs::remove_file(&scratch);
        let Some(remote) = parse(&text) else {
            said.push((
                "warn",
                format!("could not fetch detection rules from {url}: not a rules file"),
            ));
            return said;
        };
        let local = std::fs::read_to_string(&path)
            .ok()
            .and_then(|t| parse(&t))
            .map_or(0.0, |f| f.version);
        if remote.version <= local {
            return said;
        }
        let (rules, dropped) = rules_of(&remote, "url");
        said.extend(dropped.into_iter().map(|t| ("warn", t)));
        // Kept only once it is known to work, or every start would read
        // and refuse it again.
        match rules {
            Some(r) => {
                let version = r.version;
                *self.rules.write().unwrap() = Arc::new(r);
                *self.problem.lock().unwrap() = None;
                if let Err(e) = std::fs::write(&path, &remote.text) {
                    said.push(("warn", format!("could not keep {}: {e}", path.display())));
                }
                said.push((
                    "info",
                    format!("detection rules v{version} fetched from {url}"),
                ));
            }
            None => said.push((
                "warn",
                format!("detection rules from {url} had no usable rule, not saved"),
            )),
        }
        said
    }

    /// The rules in force, the file problem, and what was said.
    pub fn report(&self, said: Said) -> Value {
        let mut v = self.rules().json();
        v["problem"] = json!(*self.problem.lock().unwrap());
        v["messages"] = json!(said
            .into_iter()
            .map(|(level, text)| json!({"level": level, "text": text}))
            .collect::<Vec<_>>());
        v
    }
}

/// The rules folder under the data folder.
pub fn folder(data_dir: &Path) -> PathBuf {
    data_dir.join("orchestrator")
}

#[cfg(test)]
mod tests {
    use super::*;

    fn lines(v: &[&str]) -> Vec<String> {
        v.iter().map(|s| s.to_string()).collect()
    }

    #[test]
    fn the_builtins_read_questions() {
        let r = Rules::builtin();
        let asks = |l: &str| r.question(&lines(&[l])).is_some();
        assert!(asks("Do you want to proceed?"));
        assert!(asks("Overwrite file [y/N]"));
        assert!(asks("Continue (yes/no)"));
        assert!(asks("❯ 1. Yes"));
        assert!(asks("Enter to confirm · Esc to cancel"));
        assert!(!asks("user@host:~/src$"));
        assert!(!asks("done: 3 files"));
        // The last line that asks, with its rule.
        let q = r
            .question(&lines(&["Do you want to proceed?", "❯ 1. Yes", "  2. No"]))
            .unwrap();
        assert_eq!((q.line.as_str(), q.index), ("❯ 1. Yes", 4));
    }

    #[test]
    fn a_file_is_bounded_and_falls_back() {
        let file = parse(
            r#"{"version": 7, "blocked": ["(unclosed", "ready\\?", ""], "idleAfterMs": 99, "recentLines": 3}"#,
        )
        .unwrap();
        let (r, said) = rules_of(&file, "file");
        let r = r.unwrap();
        assert_eq!(r.blocked, ["ready\\?"]);
        assert_eq!(said.len(), 1);
        assert_eq!(r.idle_after, Duration::from_millis(1000));
        assert_eq!(r.recent_lines, 3);
        let none = parse(r#"{"version": 8, "blocked": ["(x"]}"#).unwrap();
        assert!(rules_of(&none, "file").0.is_none());
        assert!(parse(r#"{"version": 1e999, "blocked": ["x"]}"#).is_none());
    }

    #[test]
    fn the_file_replaces_the_builtins() {
        let dir = tempfile::tempdir().unwrap();
        let d = Detection::default();
        d.init(|| Some(dir.path().to_path_buf()));
        assert_eq!(d.rules().source, "built-in");
        std::fs::write(
            dir.path().join("detection-rules.json"),
            r#"{"version": 5, "blocked": ["ship it\\?"]}"#,
        )
        .unwrap();
        d.load_file();
        assert_eq!((d.rules().source, d.rules().version), ("file", 5.0));
        std::fs::write(dir.path().join("detection-rules.json"), "nonsense").unwrap();
        d.load_file();
        assert_eq!(d.rules().source, "built-in");
        assert_eq!(
            d.problem.lock().unwrap().as_deref(),
            Some("detection-rules.json")
        );
    }
}
