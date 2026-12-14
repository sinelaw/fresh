//! Per-platform process-level setup that has to run before any window is
//! created, plus per-platform window decoration helpers.  Currently only
//! Windows has work here (in `windows::identity`); the macOS bundle
//! already provides identity via `Info.plist` and Linux has no equivalent
//! concept.

#[cfg(target_os = "windows")]
pub use crate::windows::identity::APP_USER_MODEL_ID;

use winit::window::Window;

/// Run process-level platform setup.  Call once, before constructing the
/// winit `EventLoop`.  Failures are logged but not propagated — the app
/// can still run with a degraded taskbar identity.
pub fn init() {
    #[cfg(target_os = "windows")]
    crate::windows::identity::init();
}

/// Apply a high-quality, size-correct icon to the running window's small and
/// large slots.
///
/// On Windows this loads the multi-size HICON from the .exe's embedded
/// `RT_GROUP_ICON` resource (the same one Explorer / Properties / Alt-Tab
/// see) and sends `WM_SETICON` for both `ICON_SMALL` and `ICON_BIG`, so the
/// taskbar gets a crisp icon at every DPI without upscaling a single PNG.
///
/// On other platforms this is a no-op — the cross-platform `winit` icon set
/// at window construction time is enough.  Call after `create_window`.
pub fn set_window_icon(window: &Window) {
    #[cfg(target_os = "windows")]
    crate::windows::identity::set_window_icon(window);
    #[cfg(not(target_os = "windows"))]
    let _ = window;
}
