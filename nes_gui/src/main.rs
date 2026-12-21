//! Entry point for the eframe NES front end.

use eframe::egui;
use nes_gui::NesGuiApp;

fn main() -> eframe::Result {
    env_logger::Builder::from_env(env_logger::Env::default().default_filter_or("info"))
        .format_timestamp(None)
        .init();

    let options = eframe::NativeOptions {
        // 768x720 is the 256x240 frame at 3x; the extra height leaves room
        // for the menu bar and the status line.
        viewport: egui::ViewportBuilder::default()
            .with_title("nes_gui")
            .with_inner_size([768.0, 800.0]),
        ..Default::default()
    };

    eframe::run_native(
        "nes_gui",
        options,
        Box::new(|cc| Ok(Box::new(NesGuiApp::new(cc)))),
    )
}
