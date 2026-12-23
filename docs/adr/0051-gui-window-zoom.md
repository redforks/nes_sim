# GUI Window Zoom: Fit or a fixed physical-pixel scale

## Context

`nes_gui` always fit the 256x240 frame fractionally into the central panel
(`frame_rect`), so the picture scale changed with the window and there was no
way to ask for an exact 1x..Nx picture. `nescli` already had Window Zoom: an
integer `--zoom N` (1-8, default 2) that sizes the window and the recorded or
terminal frames to `256*N x 240*N`. The GUI needs the same vocabulary plus a
Fit mode, and the two front ends should not disagree about the range.

## Decision

- **One Window Zoom term, range 1-9.** The GUI offers Fit plus fixed 1x..9x;
  `nescli`'s `--zoom` parser, help and docs extend from 1-8 to 1-9 in the same
  change. Fit is a GUI-only mode.

- **A fixed level is a physical-pixel scale.** One NES pixel is N device
  pixels, drawn as `N / pixels_per_point` egui points. Fit stays exactly the
  old behavior: the largest fractional aspect-preserving fill, centered.
  Zoom never touches the PPU or the texture, which stays 256x240 and is drawn
  nearest-sampled.

- **Picking a fixed level sizes the window.** The window inner size becomes the
  Nx frame plus the menu and status chrome, clamped to the monitor size (egui
  exposes no work area), with a 320x240-point minimum so the menu and status
  bar stay usable when 1x is tiny on a hidpi display. Fit never resizes the
  window. This makes every level meaningful instead of clipping at the default
  768x800 window.

- **A smaller window caps the picture, not the choice.** A manual shrink, or a
  monitor clamp, draws `min(N, fit)` while the menu keeps N selected; growing
  the window back restores exact Nx. Re-picking N re-applies its window size.

- **Persist one value.** `[video] zoom` is `"fit"` or an integer 1..9 in the
  shared `settings.toml`; missing or unknown means Fit. A saved fixed level is
  applied and its window size restored on the first pass.

- **Menu only.** Config > Zoom holds the radio items; no new configurable
  hotkeys in this change.

- **The Rewind overlay never exceeds the frame.** Its text wraps to the frame
  width and the overlay is skipped when it cannot fit, because physical-pixel
  zoom can make the picture smaller than the fixed UI text (1x on a 2x display
  is a 128x120-point frame).

## Consequences

- On a 2x display, 1x is 128x120 points: exact device pixels, physically half
  the size of the same level on a 1x display. That is what a physical-pixel
  scale means; Fit remains the responsive default.
- The fixed zoom window may still be clamped by the OS or window manager; the
  cap rule keeps the picture fully visible when it is.
- Overlay text can disappear at very small frames rather than being drawn
  clipped or illegible.

## Alternatives

- **Clip an oversized frame.** Rejected: the user would see only the middle of
  the game.
- **Cap without resizing.** Rejected: at the default window almost every level
  above 3x would look identical to Fit.
- **Scale in egui points.** Rejected: pixel art at a fractional device-pixel
  ratio, and the same level would mean different device sizes per display.
- **Integer Fit.** Rejected: it changes the existing fill behavior and wastes
  window space for no requested gain.
- **Session-only zoom.** Rejected: every other GUI display preference persists.

## Amendment (fullscreen, spec #323)

Fullscreen keeps this decision's zoom vocabulary but not its window sizing:
Fit fills the monitor and a fixed N still means N physical device pixels,
centered and capped by the available area. Choosing a fixed level while
fullscreen persists and draws it but never resizes the window, because the
viewport already owns the size; leaving fullscreen restores the windowed size
from before the excursion. Fullscreen also adds one hotkey command
(`Fullscreen`, F11 by default), so "Menu only" above no longer holds for it,
though no other zoom hotkey was added. See `GLOSSARY.md` for the `Fullscreen`
term.
