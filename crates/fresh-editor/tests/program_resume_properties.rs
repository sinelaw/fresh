//! Property tests for both sides of OSC 7577: the program side round-trips
//! and can't be tampered with, and the terminal side's record matches a model
//! of the spec's rules for any mix of reports, output and read boundaries.

use fresh::services::program_resume::{
    check_report, encode_body, encode_sequence, new_token, Ignored, ProgramReporter,
    Report, ResumeCommand, ResumeRecord, ResumeTracker, Verdict, MIN_ACCEPTED_SEQUENCE_BYTES,
    TIME_WINDOW_SECS,
};
use fresh::services::terminal::TerminalState;
use proptest::prelude::*;
use std::path::PathBuf;
use std::time::Instant;

/// A fixed clock, so nothing depends on when the test runs.
const NOW: u64 = 1_800_000_000;

fn fixed_clock() -> u64 {
    NOW
}

// ---------------------------------------------------------------------------
// Generators
// ---------------------------------------------------------------------------

fn token() -> impl Strategy<Value = String> {
    "[A-Za-z0-9_-]{22,64}"
}

fn program() -> impl Strategy<Value = String> {
    prop_oneof![
        "[a-z][a-z0-9_.+]{0,12}",
        "(/[a-zA-Z0-9_. -]{1,10}){1,4}",
    ]
}

/// Anything but control characters.
fn argument() -> impl Strategy<Value = String> {
    "\\PC{0,16}"
}

fn command() -> impl Strategy<Value = ResumeCommand> {
    (
        program(),
        prop::collection::vec(argument(), 0..6),
        prop::option::of("/\\PC{0,24}"),
    )
        .prop_map(|(program, args, cwd)| ResumeCommand {
            argv: std::iter::once(program).chain(args).collect(),
            cwd: cwd.map(PathBuf::from),
        })
}

fn payload(seq: &str) -> &str {
    seq.strip_prefix("\x1b]7577;")
        .and_then(|s| s.strip_suffix("\x1b\\"))
        .expect("a report is framed as ESC ] 7577 ; … ESC \\")
}

// ---------------------------------------------------------------------------
// Program side
// ---------------------------------------------------------------------------

#[derive(Debug, Clone)]
enum ProgramOp {
    Report(ResumeCommand),
    /// A relative program path.
    ReportInexpressible,
    Refresh,
    Clear,
}

fn program_op() -> impl Strategy<Value = ProgramOp> {
    prop_oneof![
        4 => command().prop_map(ProgramOp::Report),
        1 => Just(ProgramOp::ReportInexpressible),
        2 => Just(ProgramOp::Refresh),
        1 => Just(ProgramOp::Clear),
    ]
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(256))]

    /// Anything not read back unchanged must have been too long to send.
    #[test]
    fn program_reports_round_trip(
        cmd in command(),
        pid in 1u32..,
        time in 1u64..4_000_000_000,
        token in token(),
    ) {
        match encode_sequence(pid, time, Report::Resume(&cmd), &token) {
            Some(seq) => {
                prop_assert!(seq.len() <= MIN_ACCEPTED_SEQUENCE_BYTES);
                prop_assert!(!payload(&seq).bytes().any(|b| b.is_ascii_control()));
                let checked = check_report(payload(&seq), &token, time).unwrap();
                prop_assert_eq!(checked.pid, pid);
                prop_assert_eq!(checked.time, time);
                prop_assert_eq!(checked.verdict, Verdict::Resume(cmd));
            }
            None => {
                let body = encode_body(pid, time, Report::Resume(&cmd))
                    .expect("generated commands are expressible");
                // ESC ] 7577 ; <body> :mac= <64 hex> ESC \
                prop_assert!(7 + body.len() + 5 + 64 + 2 > MIN_ACCEPTED_SEQUENCE_BYTES);
            }
        }
    }

    #[test]
    fn program_reports_cannot_be_altered_or_replayed_elsewhere(
        cmd in command(),
        pid in 1u32..,
        token in token(),
        other in token(),
        index in any::<prop::sample::Index>(),
        replacement in 0x20u8..0x7f,
    ) {
        let now = NOW;
        let Some(seq) = encode_sequence(pid, now, Report::Resume(&cmd), &token) else {
            return Ok(());
        };
        let mut bytes = payload(&seq).as_bytes().to_vec();
        let i = index.index(bytes.len());
        prop_assume!(bytes[i] != replacement);
        bytes[i] = replacement;
        let tampered = String::from_utf8(bytes).unwrap();
        prop_assert!(check_report(&tampered, &token, now).is_err());

        prop_assume!(other != token);
        prop_assert_eq!(check_report(payload(&seq), &other, now), Err(Ignored::BadMac));
        prop_assert_eq!(
            check_report(payload(&seq), &token, now + TIME_WINDOW_SECS + 1),
            Err(Ignored::Stale)
        );
    }

    /// Times strictly increase, and `clear` is sent only to withdraw a
    /// standing report.
    #[test]
    fn program_reporter_matches_its_model(
        ops in prop::collection::vec(program_op(), 1..24),
        pid in 1u32..,
        token in token(),
    ) {
        let mut reporter = ProgramReporter::with_clock(token.clone(), pid, fixed_clock);
        let mut model: Option<ResumeCommand> = None;
        let mut last_time = 0u64;
        for op in ops {
            let (sent, expected) = match op {
                ProgramOp::Report(cmd) => {
                    let sent = reporter.report(cmd.clone());
                    // Too long to send: the reporter withdraws instead.
                    let fits = encode_sequence(pid, 1, Report::Resume(&cmd), &token).is_some();
                    let expected = if fits {
                        Some(Verdict::Resume(cmd.clone()))
                    } else {
                        model.as_ref().map(|_| Verdict::Clear)
                    };
                    model = fits.then_some(cmd);
                    (sent, expected)
                }
                ProgramOp::ReportInexpressible => {
                    let expected = model.take().map(|_| Verdict::Clear);
                    let cmd = ResumeCommand { argv: vec!["./relative".into()], cwd: None };
                    (reporter.report(cmd), expected)
                }
                ProgramOp::Refresh => {
                    (reporter.refresh(), model.clone().map(Verdict::Resume))
                }
                ProgramOp::Clear => {
                    let expected = model.take().map(|_| Verdict::Clear);
                    (reporter.clear(), expected)
                }
            };
            match (sent, expected) {
                (None, None) => {}
                (Some(seq), Some(expected)) => {
                    let checked = check_report(payload(&seq), &token, NOW).unwrap();
                    prop_assert_eq!(checked.pid, pid);
                    prop_assert!(checked.time > last_time, "times must strictly increase");
                    last_time = checked.time;
                    prop_assert_eq!(checked.verdict, expected);
                }
                (sent, expected) => {
                    prop_assert!(false, "sent {:?}, model expected {:?}", sent, expected);
                }
            }
        }
    }
}

// ---------------------------------------------------------------------------
// Terminal side
// ---------------------------------------------------------------------------

#[derive(Debug, Clone)]
enum TerminalOp {
    Report(ResumeCommand),
    Forged(ResumeCommand),
    Replay(prop::sample::Index),
    Clear,
    /// Signed, but with a relative program path: drops the owner's record.
    Malformed,
    Noise(Vec<u8>),
    /// An unterminated introducer; must not swallow the next report.
    Stray,
}

fn terminal_op() -> impl Strategy<Value = TerminalOp> {
    prop_oneof![
        4 => command().prop_map(TerminalOp::Report),
        2 => command().prop_map(TerminalOp::Forged),
        2 => any::<prop::sample::Index>().prop_map(TerminalOp::Replay),
        1 => Just(TerminalOp::Clear),
        1 => Just(TerminalOp::Malformed),
        3 => prop::collection::vec(
            any::<u8>().prop_filter("no ESC or BEL", |b| *b != 0x1b && *b != 0x07),
            0..40,
        )
        .prop_map(TerminalOp::Noise),
        1 => Just(TerminalOp::Stray),
    ]
}

proptest! {
    #![proptest_config(ProptestConfig::with_cases(128))]

    // Needs Unix process information to accept a report at all.
    #[cfg(unix)]
    #[test]
    fn terminal_record_matches_its_model(
        ops in prop::collection::vec(terminal_op(), 1..30),
        cuts in prop::collection::vec(1usize..64, 1..200),
    ) {
        // The owner must be a live process; this test's own is.
        let pid = std::process::id();
        let token = new_token();
        let forger = new_token();
        let base = NOW;
        let mut time = base;
        let mut next_time = || { time += 1; time };

        let mut stream: Vec<u8> = Vec::new();
        let mut sent: Vec<String> = Vec::new();
        let mut model: Option<ResumeCommand> = None;
        for op in ops {
            match op {
                TerminalOp::Report(cmd) => {
                    let Some(seq) = encode_sequence(pid, next_time(), Report::Resume(&cmd), &token)
                    else {
                        continue;
                    };
                    model = Some(cmd);
                    stream.extend_from_slice(seq.as_bytes());
                    sent.push(seq);
                }
                TerminalOp::Forged(cmd) => {
                    if let Some(seq) = encode_sequence(pid, next_time(), Report::Resume(&cmd), &forger) {
                        stream.extend_from_slice(seq.as_bytes());
                    }
                }
                TerminalOp::Replay(index) => {
                    if !sent.is_empty() {
                        stream.extend_from_slice(sent[index.index(sent.len())].as_bytes());
                    }
                }
                TerminalOp::Clear => {
                    let seq = encode_sequence(pid, next_time(), Report::Clear, &token).unwrap();
                    model = None;
                    stream.extend_from_slice(seq.as_bytes());
                    sent.push(seq);
                }
                TerminalOp::Malformed => {
                    let body = format!("pid={pid}:time={}:argv=Li92aW0=", next_time());
                    let mac = fresh::services::program_resume::compute_mac(&body, &token);
                    model = None;
                    stream.extend_from_slice(format!("\x1b]7577;{body}:mac={mac}\x07").as_bytes());
                }
                TerminalOp::Noise(bytes) => stream.extend_from_slice(&bytes),
                TerminalOp::Stray => stream.extend_from_slice(b"\x1b]7577;pid=1:time=1:argv=e"),
            }
        }
        // Every report in this run must still be inside the time window.
        prop_assume!(time - base < TIME_WINDOW_SECS);

        let mut state = TerminalState::with_scrollback(80, 24, 100);
        state.set_program_resume_clock(fixed_clock);
        state.enable_program_resume(ResumeTracker::new(token));
        let mut rest = stream.as_slice();
        let mut cuts = cuts.into_iter().cycle();
        while !rest.is_empty() {
            let n = cuts.next().unwrap().min(rest.len());
            state.process_output(&rest[..n]);
            rest = &rest[n..];
        }
        // Where the owner's directory can be read.
        let owner_cwd = if cfg!(any(target_os = "linux", target_os = "macos")) {
            std::env::current_dir().ok()
        } else {
            None
        };
        let model = model.map(|command| ResumeRecord {
            owner_cwd: if command.cwd.is_none() { owner_cwd } else { None },
            command,
        });
        prop_assert_eq!(state.program_resume_command(Instant::now()), model);
    }
}
