//! The Windows half: a window-procedure subclass that removes the system
//! caption and hit-tests the menu row.
//!
//! Follows Microsoft's "Custom Window Frame Using DWM" and "Support snap
//! layouts for desktop apps on Windows 11": keep `WS_CAPTION` /
//! `WS_THICKFRAME` (so DWM still draws the border and shadow and Aero Snap
//! works), move only the *top* of the client rectangle up in
//! `WM_NCCALCSIZE`, answer `WM_NCHITTEST` with `HTCAPTION` /
//! `HTMINBUTTON` / `HTMAXBUTTON` / `HTCLOSE` / `HTTOP*`, and handle the
//! non-client button messages ourselves, because `DefWindowProc` would
//! paint the legacy caption buttons over our client area.

use super::hwnd_of;
use crate::titlebar::{CaptionButton, CaptionLayout};
use std::sync::atomic::{AtomicBool, AtomicI32, AtomicU8, Ordering};
use std::sync::{Arc, Mutex};
use windows_sys::Win32::Foundation::{HWND, LPARAM, LRESULT, POINT, RECT, WPARAM};
use windows_sys::Win32::Graphics::Dwm::{DwmSetWindowAttribute, DWMWA_USE_IMMERSIVE_DARK_MODE};
use windows_sys::Win32::Graphics::Gdi::ScreenToClient;
use windows_sys::Win32::UI::HiDpi::{GetDpiForWindow, GetSystemMetricsForDpi};
use windows_sys::Win32::UI::Input::KeyboardAndMouse::{
    TrackMouseEvent, TME_LEAVE, TME_NONCLIENT, TRACKMOUSEEVENT,
};
use windows_sys::Win32::UI::Shell::{DefSubclassProc, RemoveWindowSubclass, SetWindowSubclass};
use windows_sys::Win32::UI::WindowsAndMessaging::{
    GetClientRect, IsZoomed, PostMessageW, SetWindowPos, HTCAPTION, HTCLIENT, HTCLOSE, HTMAXBUTTON,
    HTMINBUTTON, HTTOP, HTTOPLEFT, HTTOPRIGHT, NCCALCSIZE_PARAMS, SC_CLOSE, SC_MAXIMIZE,
    SC_MINIMIZE, SC_RESTORE, SM_CXPADDEDBORDER, SM_CYFRAME, SWP_FRAMECHANGED, SWP_NOACTIVATE,
    SWP_NOMOVE, SWP_NOOWNERZORDER, SWP_NOSIZE, SWP_NOZORDER, WM_MOUSEMOVE, WM_NCCALCSIZE,
    WM_NCDESTROY, WM_NCHITTEST, WM_NCLBUTTONDBLCLK, WM_NCLBUTTONDOWN, WM_NCLBUTTONUP,
    WM_NCMOUSELEAVE, WM_NCMOUSEMOVE, WM_SYSCOMMAND,
};
use winit::window::Window;

/// Identifies our subclass on the HWND ("FRSH").
const SUBCLASS_ID: usize = 0x4652_5348;

/// State shared between the render loop and the window procedure.
///
/// Both run on the UI thread, but the procedure is a free function that
/// only gets a pointer, so the fields are atomics rather than cells.
/// Geometry is in physical client pixels.
#[derive(Default)]
struct Shared {
    /// The integrated frame is in effect (caption removed).
    enabled: AtomicBool,
    /// The render loop has a layout to hit-test against.
    has_layout: AtomicBool,
    /// Height of the caption row (the first cell row).
    caption_h: AtomicI32,
    /// Left edge of the minimize button.
    buttons_left: AtomicI32,
    /// Width of one caption button.
    button_w: AtomicI32,
    /// Draggable runs of the caption row, `[left, right)` in pixels.
    /// Only the UI thread touches it (the render loop writes, the window
    /// procedure reads), so the lock is never contended; the procedure
    /// still only `try_lock`s, so it can never block.
    drag: Mutex<Vec<(i32, i32)>>,
    /// Hovered / pressed button (`CaptionButton::to_u8`, 0 = none).
    hovered: AtomicU8,
    pressed: AtomicU8,
    /// Hover/press changed; the frame needs repainting.
    dirty: AtomicBool,
    /// A `TME_NONCLIENT` leave notification is armed.
    tracking: AtomicBool,
}

pub struct Subclass {
    hwnd: HWND,
    shared: Arc<Shared>,
}

impl Subclass {
    pub fn install(window: &Window) -> Option<Self> {
        let hwnd = hwnd_of(window)?;
        let shared = Arc::new(Shared::default());
        // The procedure owns one strong reference, released on WM_NCDESTROY.
        let raw = Arc::into_raw(shared.clone());
        // SAFETY: `hwnd` is a live window owned by this thread (winit
        // creates it on the event-loop thread, which is this one), and
        // `raw` stays valid until the procedure reclaims it.
        let ok = unsafe { SetWindowSubclass(hwnd, Some(subclass_proc), SUBCLASS_ID, raw as usize) };
        if ok == 0 {
            // SAFETY: the subclass was not installed, so the reference we
            // handed over is still ours to drop.
            unsafe { drop(Arc::from_raw(raw)) };
            tracing::warn!("SetWindowSubclass failed; keeping the system title bar");
            return None;
        }
        tracing::debug!("integrated title bar subclass installed");
        Some(Self { hwnd, shared })
    }

    pub fn has_layout(&self) -> bool {
        self.shared.has_layout.load(Ordering::Relaxed)
    }

    pub fn publish(&self, layout: Option<&CaptionLayout>, cell_size: (f64, f64)) {
        let s = &self.shared;
        match layout {
            Some(l) => {
                let (cw, ch) = cell_size;
                let px = |cols: u16| (cols as f64 * cw).round() as i32;
                s.caption_h.store(ch.round() as i32, Ordering::Relaxed);
                s.buttons_left.store(px(l.buttons_start), Ordering::Relaxed);
                s.button_w
                    .store(px(l.button_cols).max(1), Ordering::Relaxed);
                if let Ok(mut drag) = s.drag.lock() {
                    drag.clear();
                    drag.extend(l.drag.iter().map(|&(a, b)| (px(a), px(b))));
                }
                s.has_layout.store(true, Ordering::Relaxed);
            }
            None => s.has_layout.store(false, Ordering::Relaxed),
        }
    }

    /// Turn the integrated frame on or off, and make Windows recompute
    /// the frame (`WM_NCCALCSIZE`) so the client area grows or shrinks.
    pub fn set_enabled(&self, enabled: bool) {
        self.shared.enabled.store(enabled, Ordering::Relaxed);
        if !enabled {
            self.shared.hovered.store(0, Ordering::Relaxed);
            self.shared.pressed.store(0, Ordering::Relaxed);
        }
        tracing::debug!(enabled, "integrated title bar frame");
        // SAFETY: a live HWND owned by this thread.
        unsafe {
            SetWindowPos(
                self.hwnd,
                std::ptr::null_mut(),
                0,
                0,
                0,
                0,
                SWP_FRAMECHANGED
                    | SWP_NOMOVE
                    | SWP_NOSIZE
                    | SWP_NOZORDER
                    | SWP_NOOWNERZORDER
                    | SWP_NOACTIVATE,
            );
        }
    }

    pub fn button_state(&self) -> (Option<CaptionButton>, Option<CaptionButton>) {
        (
            CaptionButton::from_u8(self.shared.hovered.load(Ordering::Relaxed)),
            CaptionButton::from_u8(self.shared.pressed.load(Ordering::Relaxed)),
        )
    }

    pub fn take_dirty(&self) -> bool {
        self.shared.dirty.swap(false, Ordering::Relaxed)
    }
}

pub fn set_dark_mode(window: &Window, dark: bool) {
    let Some(hwnd) = hwnd_of(window) else { return };
    let value: i32 = dark.into();
    // SAFETY: `value` outlives the call; the size matches a BOOL.
    let hr = unsafe {
        DwmSetWindowAttribute(
            hwnd,
            DWMWA_USE_IMMERSIVE_DARK_MODE as u32,
            &value as *const i32 as *const _,
            std::mem::size_of::<i32>() as u32,
        )
    };
    if hr < 0 {
        // Windows 10 before 20H1 does not know the attribute; harmless.
        tracing::debug!("DWMWA_USE_IMMERSIVE_DARK_MODE failed: 0x{:08X}", hr as u32);
    }
}

fn button_for_hit(code: u32) -> Option<CaptionButton> {
    match code {
        HTMINBUTTON => Some(CaptionButton::Minimize),
        HTMAXBUTTON => Some(CaptionButton::Maximize),
        HTCLOSE => Some(CaptionButton::Close),
        _ => None,
    }
}

fn hit_for_button(button: CaptionButton) -> u32 {
    match button {
        CaptionButton::Minimize => HTMINBUTTON,
        CaptionButton::Maximize => HTMAXBUTTON,
        CaptionButton::Close => HTCLOSE,
    }
}

/// Thickness of the resize frame at this window's DPI. `padded` adds the
/// padded border, which is how far a maximized window overhangs its
/// monitor.
unsafe fn frame_thickness(hwnd: HWND, padded: bool) -> i32 {
    let dpi = GetDpiForWindow(hwnd);
    let mut t = GetSystemMetricsForDpi(SM_CYFRAME, dpi);
    if padded {
        t += GetSystemMetricsForDpi(SM_CXPADDEDBORDER, dpi);
    }
    t
}

fn point_from_lparam(lparam: LPARAM) -> POINT {
    POINT {
        x: (lparam & 0xFFFF) as u16 as i16 as i32,
        y: ((lparam >> 16) & 0xFFFF) as u16 as i16 as i32,
    }
}

/// The hit-test result for a client-area point, given the published
/// geometry. `None` means "ordinary client area".
unsafe fn caption_hit(hwnd: HWND, s: &Shared, pt: POINT) -> Option<u32> {
    if pt.y < 0 {
        return None;
    }
    let maximized = IsZoomed(hwnd) != 0;
    // The caption no longer has a top frame, so give the resize edge
    // back: a band as thick as the system's resize frame.
    if !maximized {
        let band = frame_thickness(hwnd, false);
        if pt.y < band {
            let mut rc: RECT = std::mem::zeroed();
            GetClientRect(hwnd, &mut rc);
            let corner = band * 2;
            return Some(if pt.x < corner {
                HTTOPLEFT
            } else if pt.x >= rc.right - corner {
                HTTOPRIGHT
            } else {
                HTTOP
            });
        }
    }
    if !s.has_layout.load(Ordering::Relaxed) || pt.y >= s.caption_h.load(Ordering::Relaxed) {
        return None;
    }
    let left = s.buttons_left.load(Ordering::Relaxed);
    let width = s.button_w.load(Ordering::Relaxed).max(1);
    if pt.x >= left {
        // Anything right of the minimize button's left edge is a button;
        // the last one runs to the window's edge (Fitts's law for close).
        let index = ((pt.x - left) / width).min(2) as usize;
        return Some(hit_for_button(CaptionButton::ALL[index]));
    }
    let on_drag = s
        .drag
        .try_lock()
        .is_ok_and(|drag| drag.iter().any(|&(a, b)| pt.x >= a && pt.x < b));
    on_drag.then_some(HTCAPTION)
}

fn set_hovered(s: &Shared, button: Option<CaptionButton>) {
    let v = button.map_or(0, CaptionButton::to_u8);
    if s.hovered.swap(v, Ordering::Relaxed) != v {
        s.dirty.store(true, Ordering::Relaxed);
    }
}

unsafe extern "system" fn subclass_proc(
    hwnd: HWND,
    msg: u32,
    wparam: WPARAM,
    lparam: LPARAM,
    _id: usize,
    refdata: usize,
) -> LRESULT {
    // SAFETY: `refdata` is the pointer `install` leaked; it stays valid
    // until the WM_NCDESTROY arm below reclaims it.
    let s = &*(refdata as *const Shared);
    let enabled = s.enabled.load(Ordering::Relaxed);

    match msg {
        WM_NCCALCSIZE if enabled && wparam != 0 => {
            // Let the default frame be computed (side and bottom resize
            // borders, DWM shadow), then put the top back where the
            // window starts: that removes the caption and its top border.
            let params = &mut *(lparam as *mut NCCALCSIZE_PARAMS);
            let top = params.rgrc[0].top;
            let r = DefSubclassProc(hwnd, msg, wparam, lparam);
            if r != 0 {
                return r;
            }
            // A maximized window overhangs the monitor by the frame; keep
            // the first row on screen.
            let inset = if IsZoomed(hwnd) != 0 {
                frame_thickness(hwnd, true)
            } else {
                0
            };
            params.rgrc[0].top = top + inset;
            0
        }

        WM_NCHITTEST if enabled => {
            let r = DefSubclassProc(hwnd, msg, wparam, lparam);
            if r != HTCLIENT as LRESULT {
                // The side/bottom resize borders, as the system decided.
                return r;
            }
            let mut pt = point_from_lparam(lparam);
            ScreenToClient(hwnd, &mut pt);
            caption_hit(hwnd, s, pt).map_or(r, |hit| hit as LRESULT)
        }

        WM_NCMOUSEMOVE if enabled => {
            set_hovered(s, button_for_hit(wparam as u32));
            if !s.tracking.swap(true, Ordering::Relaxed) {
                let mut tme = TRACKMOUSEEVENT {
                    cbSize: std::mem::size_of::<TRACKMOUSEEVENT>() as u32,
                    dwFlags: TME_LEAVE | TME_NONCLIENT,
                    hwndTrack: hwnd,
                    dwHoverTime: 0,
                };
                TrackMouseEvent(&mut tme);
            }
            DefSubclassProc(hwnd, msg, wparam, lparam)
        }

        WM_NCMOUSELEAVE => {
            s.tracking.store(false, Ordering::Relaxed);
            set_hovered(s, None);
            if s.pressed.swap(0, Ordering::Relaxed) != 0 {
                s.dirty.store(true, Ordering::Relaxed);
            }
            DefSubclassProc(hwnd, msg, wparam, lparam)
        }

        WM_MOUSEMOVE if enabled => {
            // Into the client area: no caption button is hovered any more
            // (covers a missed WM_NCMOUSELEAVE).
            set_hovered(s, None);
            DefSubclassProc(hwnd, msg, wparam, lparam)
        }

        // Swallow presses on our buttons: DefWindowProc would start its
        // own modal tracking and paint the legacy caption buttons.
        WM_NCLBUTTONDOWN | WM_NCLBUTTONDBLCLK
            if enabled && button_for_hit(wparam as u32).is_some() =>
        {
            let b = button_for_hit(wparam as u32).map_or(0, CaptionButton::to_u8);
            s.pressed.store(b, Ordering::Relaxed);
            s.dirty.store(true, Ordering::Relaxed);
            0
        }

        WM_NCLBUTTONUP if enabled && button_for_hit(wparam as u32).is_some() => {
            let button = button_for_hit(wparam as u32);
            let was = CaptionButton::from_u8(s.pressed.swap(0, Ordering::Relaxed));
            s.dirty.store(true, Ordering::Relaxed);
            if button == was {
                // WM_SYSCOMMAND rather than ShowWindow, so the window
                // animates and anything watching system commands sees it.
                let command = match button {
                    Some(CaptionButton::Minimize) => SC_MINIMIZE,
                    Some(CaptionButton::Maximize) if IsZoomed(hwnd) != 0 => SC_RESTORE,
                    Some(CaptionButton::Maximize) => SC_MAXIMIZE,
                    _ => SC_CLOSE,
                };
                PostMessageW(hwnd, WM_SYSCOMMAND, command as WPARAM, 0);
            }
            0
        }

        WM_NCDESTROY => {
            RemoveWindowSubclass(hwnd, Some(subclass_proc), SUBCLASS_ID);
            // SAFETY: reclaims the reference `install` leaked; nothing
            // calls this procedure again after it is removed.
            drop(Arc::from_raw(refdata as *const Shared));
            DefSubclassProc(hwnd, msg, wparam, lparam)
        }

        _ => DefSubclassProc(hwnd, msg, wparam, lparam),
    }
}
