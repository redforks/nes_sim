use crate::actions::{ConvertAction, InfoAction, RunAction};
use clap::Parser;

mod actions;
mod audio;
mod frame_driver;
#[cfg(feature = "gamepad")]
mod gamepad;
#[cfg(any(feature = "wgpu", feature = "wayland"))]
mod input;
#[cfg_attr(not(any(feature = "wgpu", feature = "wayland")), allow(dead_code))]
mod pad_key;
mod presentation;
mod recording_send;
mod render;
mod run_loop;
mod save_state;
mod shutdown;
mod terminal;
mod video;
#[cfg(all(feature = "wayland", target_os = "linux"))]
mod wayland;
mod wgpu;
#[cfg(any(feature = "wgpu", feature = "wayland"))]
mod window_app;

/// NES emulator cli tools
#[derive(clap::Parser)]
struct Args {
    #[command(subcommand)]
    action: Action,
}

type AppResult<T> = Result<T, anyhow::Error>;

#[derive(clap::Subcommand)]
enum Action {
    /// Show information about the ines file
    Info(InfoAction),
    /// Run the NES simulator with a display or terminal output
    Run(RunAction),
    /// Convert an FCEUX .fm2 movie to a Mesen .mmo movie
    Convert(ConvertAction),
}

impl Action {
    fn run(&self) -> AppResult<()> {
        match self {
            Action::Info(action) => action.run(),
            Action::Run(action) => action.run(),
            Action::Convert(action) => action.run(),
        }
    }
}

fn main() -> AppResult<()> {
    env_logger::Builder::from_env(env_logger::Env::default().default_filter_or("info"))
        .format_timestamp(None)
        .init();
    Args::parse().action.run()
}
