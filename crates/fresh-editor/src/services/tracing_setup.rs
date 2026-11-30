//! Tracing subscriber setup
//!
//! This module provides shared tracing configuration used by both
//! the main application and tests.

use std::fs::File;
use std::path::Path;
use std::sync::Arc;
use tracing_subscriber::filter::{filter_fn, LevelFilter};
use tracing_subscriber::prelude::*;
use tracing_subscriber::{fmt, EnvFilter};

use super::status_log::{StatusLogHandle, StatusLogLayer};
use super::warning_log::{WarningLogHandle, WarningLogLayer};

/// Combined handles for all log layers
pub struct TracingHandles {
    pub warning: WarningLogHandle,
    pub status: StatusLogHandle,
}

/// Initialize the global tracing subscriber with file logging and warning/status capture.
///
/// This sets up:
/// - File-based logging with the given log file
/// - Environment-based filtering: `RUST_LOG` when set, else [`DEFAULT_LOG_FILTER`]
/// - Warning log layer that captures WARN+ to a separate file
/// - Status log layer that captures status messages to a separate file
///
/// Returns the tracing handles if successful, None if setup failed.
pub fn init_global(log_file_path: &Path) -> Option<TracingHandles> {
    let (warning_layer, warning_handle) = super::warning_log::create().ok()?;
    let (status_layer, status_handle) = super::status_log::create().ok()?;
    let log_file = File::create(log_file_path).ok()?;

    let subscriber = build_subscriber(log_file, Some(warning_layer), Some(status_layer));
    subscriber.init();

    Some(TracingHandles {
        warning: warning_handle,
        status: status_handle,
    })
}

/// The editor's default log filter, as a `RUST_LOG`-style directive string.
pub const DEFAULT_LOG_FILTER: &str = "debug,swc_ecma_transforms_base=info,swc_common=info";

/// The log filter for a `RUST_LOG` value: the value itself when it is set
/// and parses, [`DEFAULT_LOG_FILTER`] otherwise.
///
/// `RUST_LOG` replaces the default rather than being added to it, so it can
/// lower the level as well as raise it — `RUST_LOG=warn` keeps only
/// problems, `RUST_LOG=off` turns the log off (#3899).
fn log_filter(rust_log: Option<&str>) -> EnvFilter {
    rust_log
        .filter(|v| !v.trim().is_empty())
        .and_then(|v| EnvFilter::try_new(v).ok())
        .unwrap_or_else(|| EnvFilter::new(DEFAULT_LOG_FILTER))
}

/// Build a subscriber with file logging and optional warning/status layers.
///
/// This is the core subscriber configuration shared between production and tests.
pub fn build_subscriber(
    log_file: File,
    warning_layer: Option<WarningLogLayer>,
    status_layer: Option<StatusLogLayer>,
) -> impl tracing::Subscriber + Send + Sync {
    let rust_log = std::env::var(EnvFilter::DEFAULT_ENV).ok();
    build_subscriber_with_filter(
        log_file,
        warning_layer,
        status_layer,
        log_filter(rust_log.as_deref()),
    )
}

fn build_subscriber_with_filter(
    log_file: File,
    warning_layer: Option<WarningLogLayer>,
    status_layer: Option<StatusLogLayer>,
    env_filter: EnvFilter,
) -> impl tracing::Subscriber + Send + Sync {
    let span_events = if std::env::var("FRESH_LOG_SPANS").is_ok() {
        fmt::format::FmtSpan::CLOSE
    } else {
        fmt::format::FmtSpan::NONE
    };

    let fmt_layer = fmt::layer()
        .with_writer(Arc::new(log_file))
        .with_span_events(span_events);

    // `RUST_LOG` governs the log file only. The warning and status layers
    // back editor features (the warnings indicator, Show Status Log), so
    // they keep their own fixed filters whatever `RUST_LOG` says.
    tracing_subscriber::registry()
        .with(fmt_layer.with_filter(env_filter))
        .with(warning_layer.map(|l| l.with_filter(LevelFilter::WARN)))
        .with(status_layer.map(|l| l.with_filter(filter_fn(|m| m.target() == "status"))))
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::time::Duration;
    use tempfile::{NamedTempFile, TempPath};

    struct TestSubscriber {
        subscriber: Box<dyn tracing::Subscriber + Send + Sync>,
        warning_handle: WarningLogHandle,
        // Keep tempfiles alive so they don't get deleted
        _log_file: NamedTempFile,
        _warning_log_path: TempPath,
        _status_log_path: TempPath,
    }

    fn create_test_subscriber() -> TestSubscriber {
        let log_file = NamedTempFile::new().unwrap();
        let warning_log_file = NamedTempFile::new().unwrap();
        let warning_log_path = warning_log_file.into_temp_path();
        let status_log_file = NamedTempFile::new().unwrap();
        let status_log_path = status_log_file.into_temp_path();

        let (warning_layer, warning_handle) =
            super::super::warning_log::create_with_path(warning_log_path.to_path_buf()).unwrap();
        let (status_layer, _status_handle) =
            super::super::status_log::create_with_path(status_log_path.to_path_buf()).unwrap();

        let subscriber = build_subscriber(
            log_file.reopen().unwrap(),
            Some(warning_layer),
            Some(status_layer),
        );

        TestSubscriber {
            subscriber: Box::new(subscriber),
            warning_handle,
            _log_file: log_file,
            _warning_log_path: warning_log_path,
            _status_log_path: status_log_path,
        }
    }

    #[test]
    fn test_warning_log_captures_warn_level() {
        let test = create_test_subscriber();
        let path = test.warning_handle.path.clone();

        tracing::subscriber::with_default(test.subscriber, || {
            tracing::warn!("Test warning message");
        });

        let result = test
            .warning_handle
            .receiver
            .recv_timeout(Duration::from_secs(1));
        assert!(result.is_ok(), "Should receive notification for WARN");

        let contents = std::fs::read_to_string(&path).expect("Failed to read log");
        assert!(contents.contains("WARN"), "Log should contain WARN level");
        assert!(
            contents.contains("Test warning message"),
            "Log should contain message"
        );
    }

    #[test]
    fn test_warning_log_captures_error_level() {
        let test = create_test_subscriber();
        let path = test.warning_handle.path.clone();

        tracing::subscriber::with_default(test.subscriber, || {
            tracing::error!("Test error message");
        });

        let result = test
            .warning_handle
            .receiver
            .recv_timeout(Duration::from_secs(1));
        assert!(result.is_ok(), "Should receive notification for ERROR");

        let contents = std::fs::read_to_string(&path).expect("Failed to read log");
        assert!(contents.contains("ERROR"), "Log should contain ERROR level");
        assert!(
            contents.contains("Test error message"),
            "Log should contain message"
        );
    }

    #[test]
    fn test_warning_log_ignores_info_level() {
        let test = create_test_subscriber();
        let path = test.warning_handle.path.clone();

        tracing::subscriber::with_default(test.subscriber, || {
            tracing::info!("Test info message");
        });

        let result = test
            .warning_handle
            .receiver
            .recv_timeout(Duration::from_millis(100));
        assert!(result.is_err(), "Should NOT receive notification for INFO");

        let contents = std::fs::read_to_string(&path).unwrap_or_default();
        assert!(
            !contents.contains("Test info message"),
            "Log should NOT contain INFO message"
        );
    }

    #[test]
    fn test_warning_log_ignores_debug_level() {
        let test = create_test_subscriber();

        tracing::subscriber::with_default(test.subscriber, || {
            tracing::debug!("Test debug message");
        });

        let result = test
            .warning_handle
            .receiver
            .recv_timeout(Duration::from_millis(100));
        assert!(result.is_err(), "Should NOT receive notification for DEBUG");
    }

    #[test]
    fn test_warning_log_multiple_warnings() {
        let test = create_test_subscriber();
        let path = test.warning_handle.path.clone();

        tracing::subscriber::with_default(test.subscriber, || {
            tracing::warn!("First warning");
            tracing::error!("An error");
            tracing::warn!("Second warning");
        });

        for i in 0..3 {
            let result = test
                .warning_handle
                .receiver
                .recv_timeout(Duration::from_secs(1));
            assert!(result.is_ok(), "Should receive notification {}", i + 1);
        }

        let contents = std::fs::read_to_string(&path).expect("Failed to read log");
        assert!(
            contents.contains("First warning"),
            "Log should contain first warning"
        );
        assert!(contents.contains("An error"), "Log should contain error");
        assert!(
            contents.contains("Second warning"),
            "Log should contain second warning"
        );
    }

    /// What `filter` lets through: (debug, info, warn) for an ordinary
    /// target, and (debug, info) for `swc_common`, which the default quiets.
    fn enabled(filter: EnvFilter) -> ((bool, bool, bool), (bool, bool)) {
        use tracing::Level;
        let subscriber = tracing_subscriber::registry().with(filter);
        tracing::subscriber::with_default(subscriber, || {
            (
                (
                    tracing::enabled!(target: "fresh", Level::DEBUG),
                    tracing::enabled!(target: "fresh", Level::INFO),
                    tracing::enabled!(target: "fresh", Level::WARN),
                ),
                (
                    tracing::enabled!(target: "swc_common", Level::DEBUG),
                    tracing::enabled!(target: "swc_common", Level::INFO),
                ),
            )
        })
    }

    #[test]
    fn test_log_filter_default_when_rust_log_unset_or_empty() {
        let default = ((true, true, true), (false, true));
        assert_eq!(enabled(log_filter(None)), default);
        assert_eq!(enabled(log_filter(Some(""))), default);
        assert_eq!(enabled(log_filter(Some("  "))), default);
    }

    #[test]
    fn test_log_filter_rust_log_can_lower_the_level() {
        assert_eq!(
            enabled(log_filter(Some("warn"))),
            ((false, false, true), (false, false))
        );
        assert_eq!(
            enabled(log_filter(Some("off"))),
            ((false, false, false), (false, false))
        );
    }

    #[test]
    fn test_log_filter_rust_log_can_raise_the_level() {
        assert_eq!(
            enabled(log_filter(Some("trace"))),
            ((true, true, true), (true, true))
        );
    }

    #[test]
    fn test_warning_log_kept_when_rust_log_is_off() {
        // The warnings indicator must not depend on the file's verbosity.
        let warning_log_path = NamedTempFile::new().unwrap().into_temp_path();
        let status_log_path = NamedTempFile::new().unwrap().into_temp_path();
        let (warning_layer, warning_handle) =
            super::super::warning_log::create_with_path(warning_log_path.to_path_buf()).unwrap();
        let (status_layer, _status_handle) =
            super::super::status_log::create_with_path(status_log_path.to_path_buf()).unwrap();
        let log_file = NamedTempFile::new().unwrap();
        let subscriber = build_subscriber_with_filter(
            log_file.reopen().unwrap(),
            Some(warning_layer),
            Some(status_layer),
            log_filter(Some("off")),
        );

        tracing::subscriber::with_default(subscriber, || {
            tracing::warn!("still reported");
            tracing::info!(target: "status", "still in the status log");
        });

        assert!(warning_handle
            .receiver
            .recv_timeout(Duration::from_secs(1))
            .is_ok());
        assert!(std::fs::read_to_string(&warning_log_path)
            .unwrap()
            .contains("still reported"));
        assert!(std::fs::read_to_string(&status_log_path)
            .unwrap()
            .contains("still in the status log"));
        assert_eq!(std::fs::read_to_string(log_file.path()).unwrap(), "");
    }
}
