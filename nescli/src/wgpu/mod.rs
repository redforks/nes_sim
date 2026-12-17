//! wgpu video sink: pure presentation geometry plus (with the `wgpu`
//! feature) the presenter and the winit front end.

#[cfg_attr(not(feature = "wgpu"), allow(dead_code))]
pub mod geometry;

/// One-slot frame mailbox between the shared render path and the wgpu
/// presenter: the renderer copies the logical 1x RGBA frame in, and the winit
/// front end reads it after each driver tick. The buffer is reused across
/// frames.
#[cfg(feature = "wgpu")]
pub(crate) type FrameMailbox = std::rc::Rc<std::cell::RefCell<Option<Vec<u8>>>>;

#[cfg(feature = "wgpu")]
mod app;
#[cfg(feature = "wgpu")]
mod input;
#[cfg(feature = "wgpu")]
mod presenter;

#[cfg(feature = "wgpu")]
pub use app::run_wgpu_loop;
