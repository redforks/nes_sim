//! Library surface for benches: terminal encoders plus presentation upscale.
//!
//! The binary (`src/main.rs`) keeps its own `mod` tree; this lib exposes
//! only the benchable pure functions so `benches/` calls the real code
//! without dragging in the SDL driver tree.

#[path = "sdl/presentation.rs"]
pub mod presentation;
pub mod terminal;
