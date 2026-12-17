# GPU palette conversion for the wgpu sink

## Status

accepted

## Context

The PPU resolves its flat palette-index buffer to RGBA once per frame at the VBL set dot (`Ppu::flush_palette_index_buffer`), applying the color theme plus each flush segment's grayscale/emphasis mask. The wgpu sink then uploads the RGBA frame and draws it. When the wgpu window is the only video consumer, that host conversion is wasted work: the GPU can do the 64-entry table lookup per fragment, and uploading one 8-bit index per pixel is a quarter of the RGBA bytes.

## Decision

- `Ppu::set_palette_convert_on_gpu(true)` makes the VBL set dot skip the host flush; the palette index buffer, the mid-frame color splits and the PPUMASK latched at that dot stay readable for the front end.
- The wgpu presenter uploads the index plane as an `R8Uint` texture, a 64x256 palette table (one 64-entry final-color LUT per PPUMASK byte, built once from `Ppu::final_color_lut`) and the frame's splits. Its fragment shader selects the LUT row per pixel and resolves the color.
- The mode is enabled only when no host-side consumer needs the RGBA frame: recording (`--output`) and terminal sinks keep the normal flush because they read `FrameOutput.frame`. `NesRender::needs_host_frame` makes that call in `run_wgpu_loop`.

## Considered Options

- **Always skip the flush under wgpu, even with `--output`.** Rejected: recording and terminal sinks read the RGBA framebuffer, so they would record a stale frame.
- **Convert indices to RGBA on the CPU for the recording path while the GPU presents indices.** Rejected: it duplicates the flush logic in the front end, and the PPU already has one correct flush.
- **Upload only the final segment's LUT and ignore mid-frame `$2001` splits.** Rejected: raster effects would lose their per-segment grayscale/emphasis.

## Consequences

- The wgpu-only path uploads 61,440 index bytes per frame instead of 245,760 RGBA bytes; the palette table is uploaded once per presenter.
- A frame with many mid-frame `$2001` writes carries one 8-byte split record each; the shader walks them per fragment, so pathological raster splits are slower on the GPU than the host batch gather.
- The RGBA pipeline is retained for the recording/terminal case.
