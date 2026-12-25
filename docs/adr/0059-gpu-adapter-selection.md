# Adapter Selection for the wgpu Adapter

## Status

accepted (spec #393; persistence and startup selector implemented in
#394, this record completed for #396).

## Context

egui-wgpu chooses the wgpu **Adapter** at startup by power preference
alone (environment `WGPU_POWER_PREFERENCE`, else high-performance), so
on multi-GPU machines the user cannot pin the GUI to a specific
Adapter. The choice must survive restarts, must be findable again on
the next launch even when two Adapters share a display name, and must
never brick startup when the saved Adapter is gone.

The glossary terms apply throughout: an **Adapter** is one enumerated
wgpu adapter — a physical GPU seen through one backend, or a CPU
software device — not "the GPU" itself, and an **Adapter Selection**
is the persisted choice for the `nes_gui` Eframe Front End: Automatic
or one specific Adapter. This is a `nes_gui`-only feature under spec
#393; the `nescli` wgpu sink keeps its existing default Adapter path.

## Decision

- **Persisted Adapter identity.** The selected Adapter's identity is
  stored in the shared `settings.toml` as one field per identity
  component under `[gpu.adapter]`: `backend`, `vendor`, `device`,
  `device_type`, `pci_bus_id`, `name`
  (`AdapterSelectionConfig` / `PersistedAdapter` in
  `nes_gui/src/adapter.rs`). The backend is written with wgpu's
  `Backend::to_str` spellings and the device type in kebab-case
  (`discrete-gpu`, `integrated-gpu`, and so on), so a hand-edited file
  stays inspectable. An empty `pci_bus_id` is a real field value on
  platforms that report none; it is persisted empty and matched
  exactly, not treated as partial. Driver name and driver info are
  deliberately excluded: they change with driver updates while the
  hardware identity does not, so they must not be part of the match,
  and a driver update must not orphan the saved selection.
- **Absent means Automatic.** With no `[gpu.adapter]` table the launch
  keeps today's behaviour exactly: no native adapter selector is
  installed, so egui-wgpu applies the environment power preference,
  else high-performance. Persisting Automatic likewise removes the
  table: an absent table is the canonical representation of Automatic.
- **Exact match, first wins.** An explicit selection matches an
  enumerated adapter only when every persisted component equals the
  adapter's `AdapterInfo` component; driver fields never participate.
  When duplicates are identical, the first in enumeration order wins;
  the PCI bus ID is what disambiguates same-named adapters.
- **Explicit overrides the environment; Automatic preserves it.**
  Installing egui-wgpu's native adapter selector makes it ignore the
  power preference while the selector is installed, so an explicit
  Adapter Selection wins over `WGPU_POWER_PREFERENCE`; with Automatic
  no selector is installed and the environment preference is honoured
  exactly as today. The one use of the environment preference beside
  an explicit selection is ranking the in-selector Automatic fallback
  below (the preference Automatic would honour: environment, else
  high-performance), when the saved Adapter cannot be used.
- **Keep-on-disk fallback to Automatic, never a bricked launch.**
  A saved selection falls back to Automatic for that launch, with a
  warning logged, in two stages, and the saved text is never rewritten
  by a fallback read:
  - At load, a malformed table (unparseable, or naming an unknown
    backend or device-type word) or a partial table (fields missing)
    means Automatic for this launch and no selector is installed.
  - Inside the native selector, an otherwise valid explicit identity
    that matches no enumerated adapter, or whose first exact match
    cannot present to the window, falls back to Automatic for this
    launch with a warning. The fallback happens inside the selector
    because a selector error would abort startup instead. It ranks
    presentable adapters the way wgpu-core ranks `request_adapter`:
    by device-type rank for the power preference (discrete before
    integrated for high-performance, the reverse for low-power,
    enumeration order for none), first in enumeration order within a
    rank.

  An adapter can present to the surface when it is supported by the
  adapter and at least one suitable surface format exists; with no
  surface (headless) every adapter counts as compatible. The
  fallback never bricks a launch because of a stale saved selection
  while any surface-compatible adapter exists. Only when no
  surface-compatible adapter exists at all does selection fail, with
  the same startup error Automatic would produce for having no
  suitable adapter.
- **Restart-only application through the startup selector.** The
  selection is read at startup (`nes_gui::wgpu_configuration()`, wired
  into the `NativeOptions` in `nes_gui/src/main.rs`) and applied by
  the native adapter selector before the device is created. egui-wgpu
  creates the wgpu device once at startup, so a selection changed
  while running — by the later Config > GPU window (#395) — takes
  effect on the next launch only, never live; the user restarts
  manually.
- **Consistent with the wgpu renderer ADR.** This changes only which
  Adapter the device is created on, earlier than the point
  [ADR 0052](0052-gui-wgpu-renderer.md) governs: selection happens at
  adapter choice, and device-creation failure after selection remains
  a startup error, unchanged. The fallback above does not soften that
  contract, and the frame pipelines are still built from whatever
  device eframe created.

## Consequences

- A saved selection whose Adapter is removed or disconnected starts
  the app on Automatic with the saved text kept on disk, so
  reconnecting the Adapter restores the choice without re-picking.
- A driver update does not orphan the saved selection, because driver
  name/info are not part of the identity.
- The saved selection is hand-inspectable and hand-fixable, one field
  per component, like the rest of the shared settings file.
- An explicit selection is authoritative over the environment power
  preference; the environment variable keeps working only through
  Automatic (and to rank the Automatic fallback), exactly as today.
- Changing the selection has no visible effect until the user
  restarts `nes_gui` manually; there is no live swap to surprise a
  running session.
- The in-selector Automatic fallback ranks adapters by hand
  (`automatic_adapter_index`): egui-wgpu's native selector receives
  only the enumerated adapters and the surface, offers no way to
  delegate to its own `request_adapter`/power-preference path, and
  returning `Err` aborts startup, so there is no safe delegation.
  The hand ranking mirrors wgpu-core's `get_order` (discrete before
  integrated under high-performance, swapped under low-power, then
  other/virtual/cpu, stable within a rank). That coupling must be
  re-checked on every wgpu upgrade: the ranking unit tests pin the
  order, and the ignored real-hardware test
  `automatic_pick_matches_request_adapter_on_real_hardware`
  (`cargo test -p nes_gui --lib adapter -- --ignored`) checks the
  pick against wgpu itself.
- `nescli` is unchanged: its wgpu sink keeps the current default
  adapter path, with no selection UI or flag.

## Alternatives

- **Live device swap.** Rejected: the wgpu device is created once at
  startup on the chosen Adapter, and every GPU resource is built on
  that device; recreating it mid-session is a renderer change, not a
  settings change. Adapter Selection applies at startup only.
- **Auto-relaunch.** Rejected: the user restarts `nes_gui` manually to
  apply a changed selection. Automatically killing and relaunching the
  app from the settings change would discard the running session
  without an explicit request.
- **Name-only identity.** Rejected: the same physical GPU can appear
  once per backend, and two identical GPUs share a name. Persisting
  only the name could not tell those entries apart; the full identity
  (with the PCI bus ID disambiguating identical models) can.
- **Single opaque encoded string.** Rejected: one field per identity
  component keeps `settings.toml` inspectable and fixable by hand,
  lets a partial table be detected field-by-field, and matches how
  the rest of the shared settings file is written. Decoding an opaque
  string to fix a stale selection is exactly the hand-edit trap spec
  #393 set out to avoid.
- **Fail-fast startup on a missing Adapter.** Rejected: a removed,
  disconnected, or docked Adapter would brick every launch until the
  user hand-edited `settings.toml`. Falling back to Automatic for
  that launch, keeping the saved text, and logging a warning keeps
  the app startable and lets the saved choice take effect again when
  the Adapter returns.
- **Separate backend/power-preference picker.** Rejected: the backend
  is already part of each listed Adapter entry (the same physical GPU
  appears once per backend), and Automatic already covers the
  power-preference default (environment, else high-performance). A
  separate picker would duplicate the Adapter list and could conflict
  with an explicit Adapter Selection.
