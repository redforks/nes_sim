//! wgpu video sink: pure presentation geometry plus (with the `wgpu`
//! feature) the presenter and the winit front end.

#[cfg_attr(not(feature = "wgpu"), allow(dead_code))]
pub mod geometry;

#[cfg(feature = "wgpu")]
mod app;
#[cfg(feature = "wgpu")]
mod input;
#[cfg(feature = "wgpu")]
mod presenter;

#[cfg(feature = "wgpu")]
pub use app::run_wgpu_loop;
