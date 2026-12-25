# GPU adapter selection

## Status

accepted (spec #393, ticket #394).

## Context

egui-wgpu chooses the GPU adapter at startup by power preference alone
(environment `WGPU_POWER_PREFERENCE`, else high-performance), so on
multi-GPU machines the user cannot pin the GUI to a specific adapter.
The choice must survive restarts, must be findable again on the next
launch even when two adapters share a display name, and must never
brick startup when the saved adapter is gone.

## Decision

- **Persisted Adapter identity.** The selected adapter's identity is
  stored in the shared `settings.toml` as one field per identity
  component under `[gpu.adapter]`: `backend`, `vendor`, `device`,
  `device_type`, `pci_bus_id`, `name`
  (`AdapterSelectionConfig` in `nes_gui/src/adapter.rs`). Driver name
  and driver info are deliberately excluded: they change with driver
  updates while the hardware identity does not, so they must not be
  part of the match.
- **Absent means Automatic.** With no `[gpu.adapter]` table the launch
  keeps today's behaviour exactly: no native adapter selector is
  installed, so egui-wgpu applies the environment power preference,
  else high-performance.
- **Exact match, first wins.** An explicit selection matches an
  enumerated adapter only when every persisted component equals the
  adapter's `AdapterInfo` component; driver fields never participate.
  When duplicates are identical, the first in enumeration order wins;
  the PCI bus ID is what disambiguates same-named adapters.
- **Explicit overrides the environment.** Installing egui-wgpu's
  native adapter selector makes it ignore the power preference while
  the selector is installed, so an explicit Adapter Selection wins
  over `WGPU_POWER_PREFERENCE`.
- **Fallback, never a bricked launch.** A saved selection that is
  malformed (unparseable table, unknown backend or device-type word),
  partial (a table missing fields), missing (no enumerated adapter
  matches), or matched but unable to present to the window selects
  Automatic for that launch with a warning logged; the saved text is
  not rewritten on read. The fallback happens inside the native
  adapter selector (a selector error would abort startup) and ranks
  presentable adapters the way wgpu-core ranks `request_adapter`:
  by device-type rank for the power preference, stable in enumeration
  order. Device creation failure after selection remains a startup
  error, unchanged.
- **Next launch applies.** The wgpu device is created once at startup,
  so a selection changed while running takes effect on the next
  launch; the Config > GPU window that changes it is a later ticket.
