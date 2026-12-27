# Larger Zapper Cursor as a Custom OS Cursor Bitmap

## Status

accepted (supersedes the stock OS crosshair decision of
[ADR 0063](0063-port2-zapper-host-state.md) while its host-state,
input, snapshot and reapply contracts stand).

## Context

With Port 2 set to the Zapper, `nes_gui` showed the standard OS
crosshair (`CursorIcon::Crosshair`) over the game picture. Stock
cursor icons have no size control in egui or winit, and the OS theme
sets their size, so the crosshair is too small and hard to aim with
over the scaled NES picture. The request is a larger Zapper cursor
without pointer capture or a drawn reticle.

egui exposes `Context::set_cursor_image(CustomCursorImage)`; eframe
forwards the bitmap to winit, which implements real custom cursors on
X11, Wayland, Windows and macOS. The bitmap is an OS cursor, so it is
not clipped by the picture or window edge, has no repaint lag, and is
observable as `platform_output.cursor_image` in the headless harness.
egui-winit passes its size and hotspot as physical pixels, so the app
must scale by `pixels_per_point` and regenerate the bitmap when that
scale changes. An unsupported backend falls back to the requested
stock cursor icon.

## Decision

- **Use the Zapper cursor instead of the stock crosshair over the
  picture.** While Port 2 device is Zapper and the pointer is over the
  uncovered game picture, request a larger app-supplied OS cursor
  bitmap. Clear it and keep the normal OS cursor everywhere else:
  over GUI surfaces (menus, popups and windows), outside the
  picture or in its letterbox, on Home/Empty views, and whenever
  Gamepad is selected. In-picture painted overlays are not GUI
  surfaces: the rewind/status overlays are painted on the picture
  layer, so the existing predicate below keeps the Zapper cursor over
  the uncovered game picture beneath them. The visibility predicate is the existing
  Zapper-cursor predicate, not the live-aim gate: the cursor remains
  visible while paused/frozen and over an uncovered part of the
  picture while a config window is open, even though aim is
  off-screen there. Keep requesting the stock `Crosshair` under the
  same predicate as the fallback where custom cursor images are
  unsupported.
- **Draw a fixed logical-size crosshair bitmap.** The cursor is a
  classic crosshair in a 32x32 logical-point canvas: light arms with
  a dark outline and a small center gap, with the hotspot at the
  exact center. The logical size is fixed across Fit, fixed Window
  Zoom, fullscreen and letterbox layouts; it scales only with HiDPI
  (`pixels_per_point`) into physical pixels and is regenerated when
  `pixels_per_point` changes. The hotspot stays at the pointer
  position, so aim mapping and the trigger contract are unchanged.
- **No pointer lock, capture or drawn reticle.** The pointer stays
  unlocked and usable for menus, config windows and window chrome.
  The Zapper cursor is a real OS cursor and may extend past the
  picture edge onto letterboxing or window chrome when the pointer is
  near an edge.
- **No size setting.** The larger cursor is always used whenever
  Zapper is selected; there is no new persisted setting or UI control.
- **Documentation follows the new decision.** `GLOSSARY.md` defines
  **Zapper cursor**; ADR 0063 is amended to point here; `README.md`,
  `README_CN.md` and the GUI crate guide describe the larger Zapper
  cursor consistently in both languages.

## Consequences

- Zapper players get a visibly larger cursor regardless of the OS
  cursor theme, while Gamepad users and non-picture cursors are
  unchanged.
- The bitmap depends on `pixels_per_point`; changing scale must mint a
  new image so egui/winit does not keep a stale cached cursor.
- The e2e harness can assert the requested cursor bitmap directly;
  drawn shape checks stay at the pure bitmap-builder unit seam.
- Web and other backends without custom cursor image support fall back
  to the stock crosshair, and `nes_web`/`nescli` remain untouched.

## Alternatives

- **Hide the OS cursor and paint a reticle in egui.** Rejected: it
  gets clipped at the picture/window edge, depends on repaint timing
  and is not an OS cursor; the e2e harness also cannot observe the
  painted shape without a new seam.
- **Keep the stock crosshair or rely on OS accessibility cursor
  size.** Rejected: stock cursor icons have no size parameter and OS
  pointer size is system-wide, so the app cannot guarantee a larger
  cursor.
- **Add a persisted cursor-size setting.** Rejected for this change:
  a fixed larger cursor keeps the Port 2 device selector as the
  single source of truth and avoids new settings/UI surface; a future
  need can add a sizing choice without changing the cursor mechanism.
