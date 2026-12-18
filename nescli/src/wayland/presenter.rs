//! wl_shm presentation on winit's Wayland surface.
//!
//! winit owns the `wl_display`, the `wl_surface` and keyboard input. This
//! presenter wraps that same connection, keeps two 256x240 XRGB shm buffers,
//! and attaches each 1x frame. When winit has a `wp_viewport` on the surface
//! (fractional scaling support) its destination is already the logical window
//! size, so the compositor scales our frame; otherwise the presenter creates
//! the viewport itself. The emulator never bakes an Nx frame for this sink.

use anyhow::{Context as _, Result, anyhow};
use memmap2::MmapMut;
use std::{
    fs::File,
    os::fd::AsFd,
    sync::{
        Arc,
        atomic::{AtomicBool, Ordering},
    },
};
use wayland_client::{
    Connection, Dispatch, EventQueue, Proxy, QueueHandle,
    backend::{Backend, ObjectId},
    delegate_noop,
    globals::{GlobalListContents, registry_queue_init},
    protocol::{wl_buffer, wl_registry, wl_shm, wl_shm_pool, wl_surface},
};
use wayland_protocols::wp::viewporter::client::{wp_viewport, wp_viewporter};
use winit::{
    dpi::PhysicalSize,
    raw_window_handle::{HasDisplayHandle, HasWindowHandle, RawDisplayHandle, RawWindowHandle},
    window::Window,
};

const FRAME_WIDTH: i32 = 256;
const FRAME_HEIGHT: i32 = 240;
const FRAME_BYTES: usize = FRAME_WIDTH as usize * FRAME_HEIGHT as usize * 4;
const FRAME_STRIDE: i32 = FRAME_WIDTH * 4;

/// Presenter state for events that need a `Dispatch` implementation.
#[derive(Default)]
struct State {
    /// Formats advertised by `wl_shm` after binding.
    formats: Vec<wl_shm::Format>,
}

impl Dispatch<wl_registry::WlRegistry, GlobalListContents> for State {
    fn event(
        _: &mut Self,
        _: &wl_registry::WlRegistry,
        _: wl_registry::Event,
        _: &GlobalListContents,
        _: &Connection,
        _: &QueueHandle<Self>,
    ) {
        // Dynamic globals are not needed after the initial bind.
    }
}

impl Dispatch<wl_shm::WlShm, ()> for State {
    fn event(
        state: &mut Self,
        _: &wl_shm::WlShm,
        event: wl_shm::Event,
        _: &(),
        _: &Connection,
        _: &QueueHandle<Self>,
    ) {
        if let wl_shm::Event::Format { format } = event
            && let wayland_client::WEnum::Value(format) = format
        {
            state.formats.push(format);
        }
    }
}

impl Dispatch<wl_buffer::WlBuffer, Arc<AtomicBool>> for State {
    fn event(
        _: &mut Self,
        _: &wl_buffer::WlBuffer,
        event: wl_buffer::Event,
        released: &Arc<AtomicBool>,
        _: &Connection,
        _: &QueueHandle<Self>,
    ) {
        if let wl_buffer::Event::Release = event {
            released.store(true, Ordering::Release);
        }
    }
}

delegate_noop!(State: ignore wl_shm_pool::WlShmPool);
delegate_noop!(State: ignore wp_viewporter::WpViewporter);
delegate_noop!(State: ignore wp_viewport::WpViewport);

/// One double-buffered shm slot: mapped pixels plus its `wl_buffer`.
struct ShmBuffer {
    buffer: wl_buffer::WlBuffer,
    map: MmapMut,
    released: Arc<AtomicBool>,
}

impl ShmBuffer {
    fn new(shm: &wl_shm::WlShm, qh: &QueueHandle<State>, format: wl_shm::Format) -> Result<Self> {
        let file = rustix::fs::memfd_create(
            "nes-wayland-frame",
            rustix::fs::MemfdFlags::CLOEXEC | rustix::fs::MemfdFlags::ALLOW_SEALING,
        )
        .context("create shm memfd")?;
        let file = File::from(file);
        file.set_len(FRAME_BYTES as u64).context("size shm memfd")?;
        // SAFETY: the mapping is private to this process and the file lives
        // as long as `map`.
        let map = unsafe { MmapMut::map_mut(&file) }.context("map shm memfd")?;
        let pool = shm.create_pool(file.as_fd(), FRAME_BYTES as i32, qh, ());
        let released = Arc::new(AtomicBool::new(true));
        let buffer = pool.create_buffer(
            0,
            FRAME_WIDTH,
            FRAME_HEIGHT,
            FRAME_STRIDE,
            format,
            qh,
            released.clone(),
        );
        pool.destroy();
        Ok(Self {
            buffer,
            map,
            released,
        })
    }

    /// Overwrite the mapped slot with `frame` (logical 1x RGBA).
    fn write(&mut self, frame: &[u8], format: wl_shm::Format) {
        let len = FRAME_WIDTH as usize * FRAME_HEIGHT as usize;
        // SAFETY: the mmap is page-aligned and at least `FRAME_BYTES` long;
        // `u32` has no invalid bit patterns.
        let pixels =
            unsafe { std::slice::from_raw_parts_mut(self.map.as_mut_ptr() as *mut u32, len) };
        write_rgba(frame, pixels, format);
    }
}

/// A winit Wayland surface presenting 1x shm frames scaled by the compositor.
pub(crate) struct WaylandPresenter {
    connection: Connection,
    event_queue: EventQueue<State>,
    surface: wl_surface::WlSurface,
    /// `None` when winit already owns the surface's only `wp_viewport` and
    /// keeps its destination at the logical window size.
    viewport: Option<wp_viewport::WpViewport>,
    format: wl_shm::Format,
    buffers: [ShmBuffer; 2],
    next_buffer: usize,
    /// Last destination we set; unused while winit owns the viewport.
    destination: (i32, i32),
    /// Kept last so winit's display outlives the foreign-display wrappers.
    window: Arc<Window>,
}

impl WaylandPresenter {
    pub(crate) fn new(window: Arc<Window>) -> Result<Self> {
        let RawDisplayHandle::Wayland(display) = window
            .display_handle()
            .context("read winit display handle")?
            .as_raw()
        else {
            return Err(anyhow!(
                "--video-out wayland needs winit to run on Wayland (it is using another backend)"
            ));
        };
        let RawWindowHandle::Wayland(surface) = window
            .window_handle()
            .context("read winit window handle")?
            .as_raw()
        else {
            return Err(anyhow!(
                "--video-out wayland needs a Wayland window handle from winit"
            ));
        };

        // SAFETY: winit owns the display for the whole run, and `window` is
        // stored in `Self` after every wrapper so it cannot be dropped first.
        let backend = unsafe { Backend::from_foreign_display(display.display.as_ptr().cast()) };
        let connection = Connection::from_backend(backend);
        let (globals, mut event_queue) =
            registry_queue_init::<State>(&connection).context("read Wayland globals")?;
        let qh = event_queue.handle();
        let shm: wl_shm::WlShm = globals.bind(&qh, 1..=1, ()).context("bind wl_shm")?;
        let viewporter: wp_viewporter::WpViewporter =
            globals.bind(&qh, 1..=1, ()).context("bind wp_viewporter")?;

        let mut state = State::default();
        event_queue
            .roundtrip(&mut state)
            .context("collect wl_shm formats")?;
        let format = choose_format(&state.formats)
            .ok_or_else(|| anyhow!("wl_shm advertises neither XRGB8888 nor ARGB8888"))?;

        // SAFETY: the surface pointer is winit's live surface; we only send
        // requests through the wrapper and never take over its event queue.
        let surface_id = unsafe {
            ObjectId::from_ptr(
                wl_surface::WlSurface::interface(),
                surface.surface.as_ptr().cast(),
            )
        }
        .context("wrap winit wl_surface")?;
        let surface = wl_surface::WlSurface::from_id(&connection, surface_id)
            .context("wrap winit wl_surface")?;
        // A surface may have only one wp_viewport. winit creates one whenever
        // the compositor offers fractional scaling, and keeps its destination
        // at the logical window size; creating a second is a protocol error.
        let winit_owns_viewport = globals.contents().with_list(|list| {
            list.iter()
                .any(|global| global.interface == "wp_fractional_scale_manager_v1")
        });
        let destination = view_destination(window.inner_size(), window.scale_factor());
        let viewport = if winit_owns_viewport {
            None
        } else {
            let viewport = viewporter.get_viewport(&surface, &qh, ());
            viewport.set_destination(destination.0, destination.1);
            Some(viewport)
        };

        let buffers = [
            ShmBuffer::new(&shm, &qh, format)?,
            ShmBuffer::new(&shm, &qh, format)?,
        ];

        Ok(Self {
            connection,
            event_queue,
            surface,
            viewport,
            format,
            buffers,
            next_buffer: 0,
            destination,
            window,
        })
    }

    /// Follow a winit resize: the shm frame stays 1x, only the compositor's
    /// destination changes. winit updates its own viewport, so only our
    /// fallback viewport is touched here.
    pub(crate) fn resize(&mut self, size: PhysicalSize<u32>) {
        let Some(viewport) = self.viewport.as_ref() else {
            return;
        };
        let destination = view_destination(size, self.window.scale_factor());
        if destination == self.destination {
            return;
        }
        viewport.set_destination(destination.0, destination.1);
        self.destination = destination;
        self.surface.commit();
        let _ = self.connection.flush();
    }

    /// Present one logical 1x RGBA frame, if a shm buffer has been released.
    pub(crate) fn present(&mut self, frame: &[u8]) {
        if frame.len() != FRAME_BYTES {
            return;
        }
        let mut state = State::default();
        let _ = self.event_queue.dispatch_pending(&mut state);
        let start = self.next_buffer;
        let Some(index) = (0..self.buffers.len())
            .map(|offset| (start + offset) % self.buffers.len())
            .find(|&index| self.buffers[index].released.load(Ordering::Acquire))
        else {
            // Both buffers are still held by the compositor: drop this frame
            // rather than blocking emulation on a compositor round trip.
            return;
        };

        let format = self.format;
        let surface = &self.surface;
        let buffer = &mut self.buffers[index];
        buffer.write(frame, format);
        buffer.released.store(false, Ordering::Release);
        surface.attach(Some(&buffer.buffer), 0, 0);
        surface.damage_buffer(0, 0, FRAME_WIDTH, FRAME_HEIGHT);
        surface.commit();
        self.next_buffer = (index + 1) % self.buffers.len();
        let _ = self.connection.flush();
    }
}

impl std::fmt::Debug for WaylandPresenter {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_struct("WaylandPresenter").finish_non_exhaustive()
    }
}

/// Logical surface-local destination for a physical window size.
fn view_destination(size: PhysicalSize<u32>, scale: f64) -> (i32, i32) {
    let scale = if scale > 0.0 { scale } else { 1.0 };
    let width = (f64::from(size.width) / scale).round().max(1.0) as i32;
    let height = (f64::from(size.height) / scale).round().max(1.0) as i32;
    (width, height)
}

/// Prefer opaque XRGB; ARGB8888 is the fallback when that is all there is.
fn choose_format(formats: &[wl_shm::Format]) -> Option<wl_shm::Format> {
    [wl_shm::Format::Xrgb8888, wl_shm::Format::Argb8888]
        .into_iter()
        .find(|format| formats.contains(format))
}

/// Convert RGBA bytes into the native-endian shm pixel format.
fn write_rgba(frame: &[u8], out: &mut [u32], format: wl_shm::Format) {
    let (rgba_pixels, _) = frame.as_chunks::<4>();
    for (pixel, rgba) in out.iter_mut().zip(rgba_pixels) {
        *pixel = pack_rgba(format, rgba[0], rgba[1], rgba[2], rgba[3]);
    }
}

fn pack_rgba(format: wl_shm::Format, r: u8, g: u8, b: u8, a: u8) -> u32 {
    let (r, g, b, a) = (u32::from(r), u32::from(g), u32::from(b), u32::from(a));
    match format {
        wl_shm::Format::Argb8888 => (a << 24) | (r << 16) | (g << 8) | b,
        _ => (r << 16) | (g << 8) | b,
    }
}

#[cfg(test)]
mod tests {
    use super::*;

    #[test]
    fn destination_is_logical_window_size() {
        assert_eq!(
            view_destination(PhysicalSize::new(512, 480), 1.0),
            (512, 480)
        );
        assert_eq!(
            view_destination(PhysicalSize::new(512, 480), 2.0),
            (256, 240)
        );
        assert_eq!(view_destination(PhysicalSize::new(0, 0), 1.0), (1, 1));
        assert_eq!(
            view_destination(PhysicalSize::new(1024, 960), 1.5),
            (683, 640)
        );
    }

    #[test]
    fn xrgb_is_preferred_over_argb() {
        let formats = [wl_shm::Format::Argb8888, wl_shm::Format::Xrgb8888];
        assert_eq!(choose_format(&formats), Some(wl_shm::Format::Xrgb8888));
        assert_eq!(
            choose_format(&[wl_shm::Format::Argb8888]),
            Some(wl_shm::Format::Argb8888)
        );
        assert_eq!(choose_format(&[wl_shm::Format::Rgb565]), None);
    }

    #[test]
    fn rgba_packs_into_the_shm_format() {
        assert_eq!(
            pack_rgba(wl_shm::Format::Xrgb8888, 0x11, 0x22, 0x33, 0x44),
            0x0011_2233
        );
        assert_eq!(
            pack_rgba(wl_shm::Format::Argb8888, 0x11, 0x22, 0x33, 0x44),
            0x4411_2233
        );
        let frame = [0x11, 0x22, 0x33, 0x44, 0x55, 0x66, 0x77, 0x88];
        let mut out = [0u32; 2];
        write_rgba(&frame, &mut out, wl_shm::Format::Xrgb8888);
        assert_eq!(out, [0x0011_2233, 0x0055_6677]);
    }
}
