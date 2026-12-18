//! Wayland shm video sink.
//!
//! winit owns the window, the event loop and keyboard input; this front end
//! only attaches 1x shm frames to winit's surface and lets the compositor
//! scale them to the window through `wp_viewporter`.

#[cfg(all(feature = "wayland", target_os = "linux"))]
mod app;
#[cfg(all(feature = "wayland", target_os = "linux"))]
mod presenter;

#[cfg(all(feature = "wayland", target_os = "linux"))]
pub use app::run_wayland_loop;
