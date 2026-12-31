//! Asynchronous services and external integrations
//!
//! This module contains all code that deals with external processes,
//! I/O, and async operations.

pub mod async_bridge;
pub mod authority;
pub mod clipboard;
pub mod completion;
/// Running code whose panic is an error, not the end of the editor.
pub mod contained_panic;
pub mod disk_change;
pub use fresh_editor_core::counters;
pub mod editorconfig;
pub mod env_provider;
#[cfg(unix)]
pub mod fd_wait;
pub mod file_watcher;
pub mod fs;
/// Git's ignore rules, as git applies them (the explorer, file finding).
pub mod gitignore;
#[cfg(target_os = "linux")]
pub use fresh_input_parser::gpm;
/// Outbound HTTP(S); the only place `ureq`/TLS is used (gated by `http`).
pub mod http;
/// GIF, JPEG, WebP and BMP to pixels: the only place `image` is used.
#[cfg(feature = "image-formats")]
pub mod image_decode;
/// The typesetter "Export…" makes PDFs and previews with.
#[cfg(feature = "pdf-export")]
pub mod typeset;
pub use fresh_editor_core::log_dirs;
pub mod lsp;
pub use fresh_editor_core::packages;
pub mod diff_baseline;
pub mod plugins;
pub mod program_resume;
/// The project's file list, shared by Quick Open and project search.
pub mod project_files;
pub mod project_search;
pub use fresh_editor_core::process_hidden;
// Lives in `fresh-editor-core`: the impl blocks hang off `types::ProcessLimits`,
// which is defined down there.
pub use fresh_editor_core::process_limits;
pub mod recovery;
pub mod release_checker;
pub mod remote;
/// Owning handles to a Tokio runtime (see [`runtime::LiveRuntime`]).
pub mod runtime;
pub mod signal_handler;
pub mod status_log;
pub mod stderr_redirect;
pub mod stdin_spool;
pub mod styled_html;
pub mod telemetry;
pub mod terminal;
pub mod terminal_modes;
pub mod terminal_title;
pub mod time_source;
pub mod tracing_setup;
/// Moving to the trash: the file explorer's removal, in both clients.
#[cfg(feature = "runtime")]
pub mod trash;
#[cfg(all(unix, feature = "runtime"))]
pub mod tty_input;
pub mod warning_log;
pub mod workspace_trust;

/// Hint to the OS scheduler that the calling thread performs low-priority
/// background housekeeping:
/// - **macOS** (Apple Silicon & Intel): `QOS_CLASS_BACKGROUND` pins to E-cores
///   and enables timer coalescing / suppresses Turbo Boost.
/// - **Windows** (Intel 12th-gen+ hybrid, AMD, ARM): enables EcoQoS
///   (`ThreadPowerThrottling` / `EXECUTION_SPEED`) and `BELOW_NORMAL` priority
///   so Intel Thread Director steers the thread onto E-cores.
/// - **Linux** (Intel hybrid, AMD, ARM): raises timer slack (`10 ms`) for
///   kernel timer coalescing and sets the calling thread's nice value to `10`
///   so Energy Aware Scheduling / ITMT prefers E-cores.
pub(crate) fn set_background_thread_qos() {
    #[cfg(target_os = "macos")]
    {
        // SAFETY: `pthread_set_qos_class_self_np` operates only on the calling
        // thread with a valid QoS class constant and relative priority 0.
        unsafe {
            libc::pthread_set_qos_class_self_np(libc::qos_class_t::QOS_CLASS_BACKGROUND, 0);
        }
    }
    #[cfg(windows)]
    {
        use windows_sys::Win32::System::Threading::{
            GetCurrentThread, SetThreadInformation, SetThreadPriority, ThreadPowerThrottling,
            THREAD_POWER_THROTTLING_CURRENT_VERSION, THREAD_POWER_THROTTLING_EXECUTION_SPEED,
            THREAD_POWER_THROTTLING_STATE, THREAD_PRIORITY_BELOW_NORMAL,
        };
        let state = THREAD_POWER_THROTTLING_STATE {
            Version: THREAD_POWER_THROTTLING_CURRENT_VERSION,
            ControlMask: THREAD_POWER_THROTTLING_EXECUTION_SPEED,
            StateMask: THREAD_POWER_THROTTLING_EXECUTION_SPEED,
        };
        // SAFETY: `GetCurrentThread()` returns a pseudo-handle valid for the
        // calling thread; `state` is properly initialized and sized.
        unsafe {
            let thread = GetCurrentThread();
            SetThreadInformation(
                thread,
                ThreadPowerThrottling,
                (&raw const state).cast(),
                std::mem::size_of::<THREAD_POWER_THROTTLING_STATE>() as u32,
            );
            SetThreadPriority(thread, THREAD_PRIORITY_BELOW_NORMAL);
        }
    }
    #[cfg(target_os = "linux")]
    {
        // SAFETY: `prctl(PR_SET_TIMERSLACK)` and `setpriority(PRIO_PROCESS, 0, ...)`
        // apply only to the calling thread on Linux; varargs are `c_ulong`.
        unsafe {
            libc::prctl(
                libc::PR_SET_TIMERSLACK,
                10_000_000 as libc::c_ulong,
                0 as libc::c_ulong,
                0 as libc::c_ulong,
                0 as libc::c_ulong,
            );
            libc::setpriority(libc::PRIO_PROCESS, 0, 10);
        }
    }
}

/// Hint to the OS scheduler that the calling thread performs user-visible
/// utility work (e.g. IPC accept or LSP message routing), preferring E-cores
/// and energy-efficient clock speeds without stalling behind heavy loads.
pub(crate) fn set_utility_thread_qos() {
    #[cfg(target_os = "macos")]
    {
        // SAFETY: `pthread_set_qos_class_self_np` operates only on the calling
        // thread with a valid QoS class constant and relative priority 0.
        unsafe {
            libc::pthread_set_qos_class_self_np(libc::qos_class_t::QOS_CLASS_UTILITY, 0);
        }
    }
    #[cfg(windows)]
    {
        use windows_sys::Win32::System::Threading::{
            GetCurrentThread, SetThreadInformation, ThreadPowerThrottling,
            THREAD_POWER_THROTTLING_CURRENT_VERSION, THREAD_POWER_THROTTLING_EXECUTION_SPEED,
            THREAD_POWER_THROTTLING_STATE,
        };
        let state = THREAD_POWER_THROTTLING_STATE {
            Version: THREAD_POWER_THROTTLING_CURRENT_VERSION,
            ControlMask: THREAD_POWER_THROTTLING_EXECUTION_SPEED,
            StateMask: THREAD_POWER_THROTTLING_EXECUTION_SPEED,
        };
        // SAFETY: `GetCurrentThread()` returns a pseudo-handle valid for the
        // calling thread; `state` is properly initialized and sized.
        unsafe {
            SetThreadInformation(
                GetCurrentThread(),
                ThreadPowerThrottling,
                (&raw const state).cast(),
                std::mem::size_of::<THREAD_POWER_THROTTLING_STATE>() as u32,
            );
        }
    }
    #[cfg(target_os = "linux")]
    {
        // SAFETY: `prctl(PR_SET_TIMERSLACK)` applies only to the calling thread.
        unsafe {
            libc::prctl(
                libc::PR_SET_TIMERSLACK,
                1_000_000 as libc::c_ulong,
                0 as libc::c_ulong,
                0 as libc::c_ulong,
                0 as libc::c_ulong,
            );
        }
    }
}

#[cfg(all(test, target_os = "macos"))]
mod qos_tests {
    use super::*;

    #[test]
    fn thread_qos_helpers_apply_background_and_utility_classes() {
        let bg = std::thread::spawn(|| {
            set_background_thread_qos();
            let mut qos = libc::qos_class_t::QOS_CLASS_UNSPECIFIED;
            let mut prio: libc::c_int = 0;
            // SAFETY: querying the calling thread's QoS class into valid locals.
            let rc = unsafe {
                libc::pthread_get_qos_class_np(libc::pthread_self(), &mut qos, &mut prio)
            };
            assert_eq!(rc, 0);
            qos
        })
        .join()
        .unwrap();
        assert!(matches!(bg, libc::qos_class_t::QOS_CLASS_BACKGROUND));

        let util = std::thread::spawn(|| {
            set_utility_thread_qos();
            let mut qos = libc::qos_class_t::QOS_CLASS_UNSPECIFIED;
            let mut prio: libc::c_int = 0;
            // SAFETY: querying the calling thread's QoS class into valid locals.
            let rc = unsafe {
                libc::pthread_get_qos_class_np(libc::pthread_self(), &mut qos, &mut prio)
            };
            assert_eq!(rc, 0);
            qos
        })
        .join()
        .unwrap();
        assert!(matches!(util, libc::qos_class_t::QOS_CLASS_UTILITY));
    }
}
