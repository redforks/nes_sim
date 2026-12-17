//! OS shutdown signals for windowless video runs.
//!
//! The wgpu window exits through window/keys; windowless video (`Sixel`,
//! `Kitty`, `None`) runs with no native event source, so `SIGINT` (Ctrl-C) and
//! `SIGTERM` (`kill`) are the only way to stop it. The default disposition
//! terminates without unwinding, which skips `TerminalGuard::drop` and leaves
//! the alternate screen active (needs `reset`). The handler here only sets an
//! atomic flag; `run_loop::run` polls it once per frame and breaks so RAII
//! cleanup (terminal restore, ffmpeg finalize) runs. A second signal while
//! shutting down force-exits with code 130 at once.
//!
//! Named `shutdown`, not `interrupt`/`signal`: `interrupt` already means
//! CPU IRQ/NMI in this codebase.

use std::sync::{
    Arc,
    atomic::{AtomicBool, Ordering},
};

/// Install the `SIGINT`/`SIGTERM` handler. Returns the flag the event loop
/// polls. First signal sets the flag; a second signal force-exits (130).
/// `ctrlc` allows one handler per process; a repeated install (tests)
/// returns a fresh unset flag and keeps the first handler.
pub fn install_shutdown_flag() -> Arc<AtomicBool> {
    let flag = Arc::new(AtomicBool::new(false));
    let handler_flag = Arc::clone(&flag);
    // `ctrlc` fires for SIGINT/SIGTERM/SIGHUP; the second delivery while
    // the flag is already set means cleanup is hanging, so exit at once.
    let result = ctrlc::set_handler(move || {
        if handler_flag.swap(true, Ordering::SeqCst) {
            std::process::exit(130);
        }
    });
    if let Err(e) = result {
        log::warn!("shutdown handler already installed: {e}");
    }
    flag
}

/// True when a shutdown signal arrived since install.
pub fn is_shutdown(flag: &AtomicBool) -> bool {
    flag.load(Ordering::SeqCst)
}
