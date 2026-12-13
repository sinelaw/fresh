//! Windows-specific GUI integration.
//!
//! Everything here compiles only on Windows; the platform-neutral halves
//! live beside the rest of the GUI and call in through `cfg`'d paths:
//!
//! - [`identity`]: the taskbar AppUserModelID and the window icon from the
//!   executable's resources (behind [`crate::platform`]).
//! - [`titlebar`]: the window-procedure subclass that makes the frame's
//!   first row the window caption (behind [`crate::titlebar`], which decides
//!   the layout and paints it on every platform).

pub mod identity;
pub mod titlebar;

use windows_sys::Win32::Foundation::HWND;
use winit::raw_window_handle::{HasWindowHandle, RawWindowHandle};
use winit::window::Window;

/// The Win32 handle behind a winit window, if it has one.
fn hwnd_of(window: &Window) -> Option<HWND> {
    match window.window_handle().ok()?.as_raw() {
        RawWindowHandle::Win32(h) => Some(h.hwnd.get() as HWND),
        _ => None,
    }
}
