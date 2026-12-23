# NES GUI

The eframe GUI front end: menus, settings, input mapping, audio output and the
wgpu frame renderer. Source lives in `nes_gui/src/`; the frame shader is
`nes_gui/src/frame.wgsl`.

## Licensing and shader provenance

`nes_gui` is GPL-3.0-or-later (`nes_gui/Cargo.toml`); the full license text is
`nes_gui/LICENSE`.

Before adapting any shader or weight table for a Video Filter:

- Use only GPL-3-compatible references. GPL-2.0-only sources are excluded; a
  source with no explicit license is not adapted.
- Record the source URL, commit and license in a comment near the adapted
  algorithm.
- Check the Video Filter contract in `docs/adr/0053-video-filter.md` first; it
  is the single home for filter behaviour and provenance policy.
