//! Entry point for the eframe NES front end.

// Windows GUI subsystem: launch without a console window (stderr logging
// is discarded on Windows). Non-Windows builds are unchanged.
#![cfg_attr(windows, windows_subsystem = "windows")]

use eframe::egui;
use nes_gui::NesGuiApp;

fn main() -> eframe::Result {
    env_logger::Builder::from_env(env_logger::Env::default().default_filter_or("info"))
        .format_timestamp(None)
        .init();

    let options = eframe::NativeOptions {
        // 768x720 is the 256x240 frame at 3x; the extra height leaves room
        // for the menu bar and the status line. The minimum keeps the menu
        // and status bar usable when fixed Window Zoom 1x is tiny on a hidpi
        // display.
        viewport: egui::ViewportBuilder::default()
            .with_title("nes_gui")
            .with_inner_size([768.0, 800.0])
            .with_min_inner_size([320.0, 240.0]),
        // The persisted Adapter Selection, applied before device
        // creation; Automatic leaves the default choice untouched.
        wgpu_options: nes_gui::wgpu_configuration(),
        ..Default::default()
    };

    eframe::run_native(
        "nes_gui",
        options,
        Box::new(|cc| Ok(Box::new(NesGuiApp::new(cc)))),
    )
}
