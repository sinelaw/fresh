//! Running code whose panic is to be an error rather than the end of the
//! editor: code that reads untrusted data with a third-party library
//! ([`super::image_decode`]).
//!
//! `catch_unwind` alone is not enough here. The process's panic hook
//! (`main`) gives the terminal back to the shell before the panic unwinds —
//! raw mode off, the alternate screen left — so the editor would carry on
//! drawing into a terminal it no longer owns. The hook asks [`is_contained`]
//! first: a contained panic is logged, and nothing else happens.
//!
//! A build with `panic = "abort"` (the `min-size` profile) cannot contain a
//! panic: it ends the process there, as any other panic does.

use std::cell::Cell;
use std::panic::{catch_unwind, AssertUnwindSafe};

thread_local! {
    /// How many [`contain`] calls this thread is inside.
    static DEPTH: Cell<u32> = const { Cell::new(0) };
}

/// `f`'s value, or the message it panicked with.
///
/// `f` must leave nothing it shares half-updated if it panics: it is given
/// up on, and whatever it was building dropped. Owned inputs and outputs
/// only.
pub fn contain<T>(f: impl FnOnce() -> T) -> Result<T, String> {
    DEPTH.with(|d| d.set(d.get() + 1));
    let result = catch_unwind(AssertUnwindSafe(f));
    DEPTH.with(|d| d.set(d.get() - 1));
    result.map_err(|payload| {
        payload
            .downcast_ref::<&str>()
            .map(|s| (*s).to_string())
            .or_else(|| payload.downcast_ref::<String>().cloned())
            .unwrap_or_else(|| "a panic without a message".into())
    })
}

/// Whether a panic on this thread now would be caught by [`contain`]. For
/// the panic hook.
pub fn is_contained() -> bool {
    DEPTH.with(|d| d.get() > 0)
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn a_panic_is_an_error_and_the_thread_goes_on() {
        assert!(!is_contained());
        let why = contain(|| -> u32 {
            assert!(is_contained());
            panic!("bad data at {}", 7)
        })
        .unwrap_err();
        assert_eq!(why, "bad data at 7");
        assert!(!is_contained());
        assert_eq!(contain(|| 5), Ok(5));
        assert_eq!(contain(|| -> () { panic!("plain") }).unwrap_err(), "plain");
    }
}
