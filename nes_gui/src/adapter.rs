//! GPU Adapter Selection for the GUI: Automatic, or one specific wgpu
//! **Adapter** (see `GLOSSARY.md`), persisted as `[gpu.adapter]` in the
//! shared `settings.toml` and applied at startup through egui-wgpu's
//! native adapter selector.
//!
//! The persisted identity is one field per identity component — backend,
//! vendor, device, device type, PCI bus ID and adapter name — so a
//! hand-edited file stays inspectable. Driver name/info are deliberately
//! excluded: a driver update must not orphan the saved selection (ADR
//! 0059). An absent table means Automatic; a malformed or partial table,
//! a saved Adapter that is missing at launch, or one that cannot present
//! to the window also fall back to Automatic for that launch with a
//! warning, and the saved text is never rewritten by a fallback.

use std::path::PathBuf;
use std::sync::Arc;

use eframe::egui_wgpu::{self, WgpuConfiguration, WgpuSetup, WgpuSetupCreateNew};
use eframe::wgpu;
use serde::{Deserialize, Serialize};

use crate::config::{self, CommitOutcome, Store};

/// The identity of one enumerated wgpu **Adapter**: every component a
/// saved Adapter Selection matches on, exactly. Driver name and driver
/// info are not part of the identity.
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct AdapterIdentity {
    /// The backend the Adapter was enumerated through.
    pub(crate) backend: wgpu::Backend,
    /// Backend-specific vendor ID.
    pub(crate) vendor: u32,
    /// Backend-specific device ID.
    pub(crate) device: u32,
    /// The kind of device behind the Adapter.
    pub(crate) device_type: wgpu::DeviceType,
    /// Backend-specific PCI bus ID (`bus:device.function`), empty where
    /// the backend does not report one.
    pub(crate) pci_bus_id: String,
    /// The Adapter's name.
    pub(crate) name: String,
}

impl AdapterIdentity {
    /// The identity of a live wgpu Adapter, projected from its
    /// [`wgpu::AdapterInfo`]; driver fields are dropped.
    pub(crate) fn from_info(info: &wgpu::AdapterInfo) -> Self {
        Self {
            backend: info.backend,
            vendor: info.vendor,
            device: info.device,
            device_type: info.device_type,
            pci_bus_id: info.device_pci_bus_id.clone(),
            name: info.name.clone(),
        }
    }
}

/// One enumerated Adapter as the pure selection logic sees it: its
/// identity plus whether it can present to the window's surface (no
/// suitable surface formats means it cannot).
#[derive(Debug, Clone, PartialEq, Eq)]
pub(crate) struct EnumeratedAdapter {
    /// The Adapter's identity (driver name/info excluded).
    pub(crate) identity: AdapterIdentity,
    /// Whether the Adapter can present to the window's surface.
    pub(crate) surface_compatible: bool,
}

/// The persisted Adapter Selection: Automatic, or one specific Adapter.
#[derive(Debug, Clone, Default, PartialEq, Eq)]
pub(crate) enum AdapterSelection {
    /// Today's default: the environment power preference, else
    /// high-performance.
    #[default]
    Automatic,
    /// Render on this Adapter at the next launch.
    Explicit(AdapterIdentity),
}

/// What [`select_adapter`] decided for one launch.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum SelectionOutcome {
    /// The saved Adapter is present and compatible; use this index into
    /// the enumerated adapters.
    Selected(usize),
    /// No explicit selection: Automatic.
    Automatic,
    /// An explicit selection matched no enumerated Adapter.
    Missing,
    /// The first exact match cannot present to the surface.
    Incompatible(usize),
}

/// Select the Adapter for one launch: an exact identity match (backend,
/// vendor, device, device type, PCI bus ID and name), first match wins.
/// A missing or surface-incompatible match falls back to Automatic for
/// that launch; the caller logs the warning and keeps the saved text.
pub(crate) fn select_adapter(
    selection: &AdapterSelection,
    adapters: &[EnumeratedAdapter],
) -> SelectionOutcome {
    let AdapterSelection::Explicit(saved) = selection else {
        return SelectionOutcome::Automatic;
    };
    match adapters
        .iter()
        .position(|adapter| &adapter.identity == saved)
    {
        None => SelectionOutcome::Missing,
        Some(index) if adapters[index].surface_compatible => SelectionOutcome::Selected(index),
        Some(index) => SelectionOutcome::Incompatible(index),
    }
}

/// The index Automatic would pick under `power_preference`: the first
/// surface-compatible Adapter in wgpu's device-type preference order
/// (discrete before integrated for high-performance, the reverse for
/// low-power, enumeration order for no preference), or `None` when no
/// enumerated Adapter can present.
pub(crate) fn automatic_adapter_index(
    adapters: &[EnumeratedAdapter],
    power_preference: wgpu::PowerPreference,
) -> Option<usize> {
    // Hand-ranked to mirror wgpu-core's `get_order` (instance.rs,
    // wgpu-core 30.0.2) behind `request_adapter`, stable by enumeration
    // order within a rank: the explicit (rank, index) key keeps the
    // first enumerated adapter of the best rank. The native selector
    // API offers no delegation to that `request_adapter` path: it
    // hands us the enumerated adapters plus the surface, and returning
    // an error aborts startup, so the fallback must rank this list
    // itself. Coupling obligation: on a wgpu upgrade, re-check
    // `get_order` and update these ranks, the pinned ranking tests
    // (`automatic_ranking_*` below) and the ignored real-hardware test
    // together.
    fn rank(device_type: wgpu::DeviceType, prefer_integrated: bool) -> u8 {
        match device_type {
            wgpu::DeviceType::IntegratedGpu if prefer_integrated => 1,
            wgpu::DeviceType::DiscreteGpu if prefer_integrated => 2,
            wgpu::DeviceType::DiscreteGpu => 1,
            wgpu::DeviceType::IntegratedGpu => 2,
            wgpu::DeviceType::Other => 3,
            wgpu::DeviceType::VirtualGpu => 4,
            wgpu::DeviceType::Cpu => 5,
        }
    }
    adapters
        .iter()
        .enumerate()
        .filter(|(_, adapter)| adapter.surface_compatible)
        .min_by_key(|(index, adapter)| {
            let rank = match power_preference {
                wgpu::PowerPreference::LowPower => rank(adapter.identity.device_type, true),
                wgpu::PowerPreference::HighPerformance => rank(adapter.identity.device_type, false),
                wgpu::PowerPreference::None => 0,
            };
            (rank, *index)
        })
        .map(|(index, _)| index)
}

/// Whether `adapter` can present to `surface`: supported by the adapter,
/// with at least one suitable surface format. With no surface (headless)
/// every Adapter counts as compatible.
fn surface_compatible(adapter: &wgpu::Adapter, surface: Option<&wgpu::Surface<'_>>) -> bool {
    surface.is_none_or(|surface| {
        adapter.is_surface_supported(surface)
            && !surface.get_capabilities(adapter).formats.is_empty()
    })
}

/// The persisted Adapter Selection. `store` is where mutations write; it
/// is not part of the value.
#[derive(Debug, Clone, Default)]
pub(crate) struct AdapterSelectionConfig {
    selection: AdapterSelection,
    store: Store,
}

impl AdapterSelectionConfig {
    /// Load `[gpu.adapter]` from the shared settings file, falling back
    /// to Automatic.
    pub(crate) fn load() -> Self {
        Self::load_from(config::settings_path())
    }

    /// The test seam behind [`Self::load`].
    ///
    /// An absent table means Automatic. A present but partial table, or
    /// one naming an unknown backend or device type, logs a warning and
    /// means Automatic for this launch; the saved text is left on disk
    /// unchanged. The store is kept so the next change writes the file.
    pub(crate) fn load_from(store: Option<PathBuf>) -> Self {
        let store = Store::at(store);
        let selection = match store
            .read_section::<PersistedAdapter>(&["gpu", "adapter"], "gpu adapter config")
        {
            // Absent table: Automatic. A table that fails to deserialize
            // also lands here, already warned about by the store.
            None => AdapterSelection::Automatic,
            Some(persisted) => match persisted.identity() {
                Some(identity) => AdapterSelection::Explicit(identity),
                None => {
                    log::warn!(
                        "incomplete gpu.adapter in gpu adapter config {}; using Automatic for this launch",
                        store.path().display()
                    );
                    AdapterSelection::Automatic
                }
            },
        };
        Self { selection, store }
    }

    /// The current choice.
    pub(crate) fn selection(&self) -> &AdapterSelection {
        &self.selection
    }

    /// Commit a selection as one action and report the outcome: an
    /// explicit Adapter writes every identity field under
    /// `[gpu.adapter]`; Automatic removes the table (an absent table
    /// is Automatic), so obsolete-key removal rides the same commit.
    /// Re-choosing the current selection is `Unchanged`.
    pub(crate) fn set(&mut self, selection: AdapterSelection) -> CommitOutcome {
        if selection == self.selection {
            return CommitOutcome::Unchanged;
        }
        self.selection = selection.clone();
        match &selection {
            AdapterSelection::Automatic => {
                let empty = PersistedAdapter::default();
                self.store.commit_section_removing(
                    &["gpu"],
                    &empty,
                    &[&["adapter"]],
                    "gpu adapter config",
                )
            }
            AdapterSelection::Explicit(identity) => {
                let persisted = PersistedAdapter::from_identity(identity);
                self.store
                    .commit_section(&["gpu", "adapter"], &persisted, "gpu adapter config")
            }
        }
    }
}

/// Two configs are equal when their settings are: the store path is where
/// they live, not what they mean.
impl PartialEq for AdapterSelectionConfig {
    fn eq(&self, other: &Self) -> bool {
        self.selection == other.selection
    }
}

impl Eq for AdapterSelectionConfig {}

/// The `[gpu.adapter]` document: one field per identity component, each
/// optional so a hand-edited partial table reads as partial (Automatic)
/// instead of failing the whole section's other readers. Driver
/// name/info have no fields here by design.
#[derive(Debug, Default, Serialize, Deserialize)]
struct PersistedAdapter {
    #[serde(default, skip_serializing_if = "Option::is_none")]
    backend: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    vendor: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    device: Option<u32>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    device_type: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    pci_bus_id: Option<String>,
    #[serde(default, skip_serializing_if = "Option::is_none")]
    name: Option<String>,
}

impl PersistedAdapter {
    /// The identity this table names, when every field is present and
    /// the backend and device type are known words.
    fn identity(&self) -> Option<AdapterIdentity> {
        Some(AdapterIdentity {
            backend: parse_backend(self.backend.as_deref()?)?,
            vendor: self.vendor?,
            device: self.device?,
            device_type: parse_device_type(self.device_type.as_deref()?)?,
            pci_bus_id: self.pci_bus_id.clone()?,
            name: self.name.clone()?,
        })
    }

    /// The table persisting `identity`, every field present.
    fn from_identity(identity: &AdapterIdentity) -> Self {
        Self {
            backend: Some(identity.backend.to_str().to_owned()),
            vendor: Some(identity.vendor),
            device: Some(identity.device),
            device_type: Some(device_type_str(identity.device_type).to_owned()),
            pci_bus_id: Some(identity.pci_bus_id.clone()),
            name: Some(identity.name.clone()),
        }
    }
}

/// A saved backend word: the [`wgpu::Backend::to_str`] spellings a
/// previous launch wrote. An unknown word is a malformed selection.
fn parse_backend(word: &str) -> Option<wgpu::Backend> {
    Some(match word {
        "noop" => wgpu::Backend::Noop,
        "vulkan" => wgpu::Backend::Vulkan,
        "metal" => wgpu::Backend::Metal,
        "dx12" => wgpu::Backend::Dx12,
        "gl" => wgpu::Backend::Gl,
        "webgpu" => wgpu::Backend::BrowserWebGpu,
        _ => return None,
    })
}

/// The saved word for a device type: kebab-case, as hand-edited settings
/// elsewhere in the file are spelled.
fn device_type_str(device_type: wgpu::DeviceType) -> &'static str {
    match device_type {
        wgpu::DeviceType::Other => "other",
        wgpu::DeviceType::IntegratedGpu => "integrated-gpu",
        wgpu::DeviceType::DiscreteGpu => "discrete-gpu",
        wgpu::DeviceType::VirtualGpu => "virtual-gpu",
        wgpu::DeviceType::Cpu => "cpu",
    }
}

/// The i18n catalog key for a device type's display label, in the
/// `gpu.device_type.*` namespace: the GPU window looks the word up
/// with `t!` where the runtime translation is available. Derived
/// from the saved word ([`device_type_str`]) so the two spellings
/// have a single source and cannot drift.
pub(crate) fn device_type_label_key(device_type: wgpu::DeviceType) -> String {
    format!("gpu.device_type.{}", device_type_str(device_type))
}

/// The power preference Automatic honours at startup: the
/// `WGPU_POWER_PREFERENCE` environment variable, else high-performance.
pub(crate) fn automatic_power_preference() -> wgpu::PowerPreference {
    wgpu::PowerPreference::from_env().unwrap_or(wgpu::PowerPreference::HighPerformance)
}

/// Whether `selection` would render on a different Adapter than the
/// one in use now (`in_use`), so the GPU window must show its
/// restart-required note. An explicit selection differs exactly when
/// it is not the in-use Adapter. Automatic differs when the Adapter
/// Automatic would pick next launch is not the in-use one —
/// normally it is the in-use Adapter, because Automatic launched
/// this device. Automatic resolution uses the same ranking inputs
/// as the startup selector ([`automatic_adapter_index`] over the
/// enumerated adapters' `surface_compatible` flags), so a
/// higher-ranked Adapter that cannot present to the surface does
/// not manufacture a restart note.
pub(crate) fn restart_required(
    selection: &AdapterSelection,
    adapters: &[EnumeratedAdapter],
    in_use: Option<&AdapterIdentity>,
    power_preference: wgpu::PowerPreference,
) -> bool {
    let effective = match selection {
        AdapterSelection::Explicit(identity) => Some(identity.clone()),
        AdapterSelection::Automatic => automatic_adapter_index(adapters, power_preference)
            .map(|index| adapters[index].identity.clone()),
    };
    match (&effective, in_use) {
        (Some(effective), Some(in_use)) => effective != in_use,
        (None, None) => false,
        _ => true,
    }
}

/// A saved device-type word (see [`device_type_str`]). An unknown word
/// is a malformed selection.
fn parse_device_type(word: &str) -> Option<wgpu::DeviceType> {
    Some(match word {
        "other" => wgpu::DeviceType::Other,
        "integrated-gpu" => wgpu::DeviceType::IntegratedGpu,
        "discrete-gpu" => wgpu::DeviceType::DiscreteGpu,
        "virtual-gpu" => wgpu::DeviceType::VirtualGpu,
        "cpu" => wgpu::DeviceType::Cpu,
        _ => return None,
    })
}

/// The wgpu configuration for one launch of the GUI.
///
/// Automatic installs no selector, so egui-wgpu keeps today's behaviour
/// exactly (environment power preference, else high-performance). An
/// explicit selection installs the native adapter selector, which makes
/// egui-wgpu ignore the power preference: the explicit Adapter wins, and
/// a missing or surface-incompatible saved Adapter falls back inside the
/// selector to the Automatic ranking (with a warning) instead of failing
/// startup. Device creation afterwards is unchanged, so its failure
/// remains a startup error.
pub(crate) fn wgpu_configuration(selection: &AdapterSelection) -> WgpuConfiguration {
    let mut configuration = WgpuConfiguration::default();
    if let AdapterSelection::Explicit(identity) = selection {
        // The preference Automatic honours today; the selector uses it
        // only to rank its own fallback, and egui-wgpu ignores it while
        // a selector is installed (the explicit Adapter wins).
        let power_preference = automatic_power_preference();
        configuration.wgpu_setup =
            WgpuSetup::CreateNew(selector_setup(identity.clone(), power_preference));
    }
    configuration
}

/// Whether `adapter` can present to `surface` (see
/// [`surface_compatible`]), as an [`EnumeratedAdapter`].
fn enumerated_adapter(
    adapter: &wgpu::Adapter,
    surface: Option<&wgpu::Surface<'_>>,
) -> EnumeratedAdapter {
    EnumeratedAdapter {
        identity: AdapterIdentity::from_info(&adapter.get_info()),
        surface_compatible: surface_compatible(adapter, surface),
    }
}

/// The Automatic fallback inside the native selector: the adapter
/// Automatic would pick under `power_preference`, or the startup error
/// egui-wgpu would have produced for no suitable adapter at all.
fn automatic_fallback_adapter(
    adapters: &[wgpu::Adapter],
    listed: &[EnumeratedAdapter],
    power_preference: wgpu::PowerPreference,
) -> Result<wgpu::Adapter, String> {
    automatic_adapter_index(listed, power_preference)
        .map(|index| adapters[index].clone())
        .ok_or_else(|| "no suitable wgpu adapter found".to_owned())
}

/// Install `identity` as the native adapter selector on a fresh
/// [`WgpuSetupCreateNew`]: the exact match wins; missing or
/// surface-incompatible falls back to Automatic for this launch with a
/// warning (the saved text is not rewritten here — the selector only
/// reads), never to a startup error while any compatible adapter
/// exists. `power_preference` is the one Automatic would honour today
/// (environment, else high-performance) and only ranks the fallback.
fn selector_setup(
    identity: AdapterIdentity,
    power_preference: wgpu::PowerPreference,
) -> WgpuSetupCreateNew {
    let mut setup = WgpuSetupCreateNew::without_display_handle();
    setup.power_preference = power_preference;
    setup.native_adapter_selector = Some(native_selector(identity, power_preference));
    setup
}

/// The native adapter selector applying one explicit `identity` (see
/// [`selector_setup`]) at device creation.
fn native_selector(
    identity: AdapterIdentity,
    power_preference: wgpu::PowerPreference,
) -> egui_wgpu::NativeAdapterSelectorMethod {
    Arc::new(move |adapters, surface| {
        let listed: Vec<EnumeratedAdapter> = adapters
            .iter()
            .map(|adapter| enumerated_adapter(adapter, surface))
            .collect();
        let selection = AdapterSelection::Explicit(identity.clone());
        match select_adapter(&selection, &listed) {
            SelectionOutcome::Selected(index) => {
                let info = adapters[index].get_info();
                log::info!(
                    "using saved Adapter Selection: {} ({}/{:?})",
                    info.name,
                    info.backend,
                    info.device_type
                );
                Ok(adapters[index].clone())
            }
            SelectionOutcome::Missing => {
                log::warn!(
                    "saved Adapter Selection {} not found among {} adapters; using Automatic for this launch",
                    identity.name,
                    adapters.len()
                );
                automatic_fallback_adapter(adapters, &listed, power_preference)
            }
            SelectionOutcome::Incompatible(index) => {
                let info = adapters[index].get_info();
                log::warn!(
                    "saved Adapter Selection {} cannot present to the window; using Automatic for this launch",
                    info.name
                );
                automatic_fallback_adapter(adapters, &listed, power_preference)
            }
            // An explicit selection never selects Automatic here; the
            // arm keeps the fallback total if that ever changes.
            SelectionOutcome::Automatic => {
                automatic_fallback_adapter(adapters, &listed, power_preference)
            }
        }
    })
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::config::test_support::{cleanup, temp_store, write_store};

    fn identity(backend: wgpu::Backend, device_type: wgpu::DeviceType) -> AdapterIdentity {
        AdapterIdentity {
            backend,
            vendor: 0x10de,
            device: 0x2484,
            device_type,
            pci_bus_id: "0000:01:00.0".to_owned(),
            name: "NVIDIA RTX 3070".to_owned(),
        }
    }

    fn discrete() -> AdapterIdentity {
        identity(wgpu::Backend::Vulkan, wgpu::DeviceType::DiscreteGpu)
    }

    fn adapter(identity: AdapterIdentity, surface_compatible: bool) -> EnumeratedAdapter {
        EnumeratedAdapter {
            identity,
            surface_compatible,
        }
    }

    fn info(driver: &str, driver_info: &str) -> wgpu::AdapterInfo {
        wgpu::AdapterInfo {
            name: "NVIDIA RTX 3070".to_owned(),
            vendor: 0x10de,
            device: 0x2484,
            device_type: wgpu::DeviceType::DiscreteGpu,
            device_pci_bus_id: "0000:01:00.0".to_owned(),
            driver: driver.to_owned(),
            driver_info: driver_info.to_owned(),
            backend: wgpu::Backend::Vulkan,
            subgroup_min_size: 32,
            subgroup_max_size: 32,
            transient_saves_memory: None,
            limit_bucket: None,
        }
    }

    #[test]
    fn exact_match_selects_the_saved_adapter() {
        let integrated = identity(wgpu::Backend::Vulkan, wgpu::DeviceType::IntegratedGpu);
        let selection = AdapterSelection::Explicit(discrete());
        let adapters = [adapter(integrated, true), adapter(discrete(), true)];

        assert_eq!(
            select_adapter(&selection, &adapters),
            SelectionOutcome::Selected(1)
        );
    }

    #[test]
    fn pci_bus_id_disambiguates_identical_duplicates() {
        let mut second_slot = discrete();
        second_slot.pci_bus_id = "0000:02:00.0".to_owned();
        let selection = AdapterSelection::Explicit(second_slot.clone());
        let adapters = [adapter(discrete(), true), adapter(second_slot, true)];

        assert_eq!(
            select_adapter(&selection, &adapters),
            SelectionOutcome::Selected(1)
        );
    }

    #[test]
    fn first_match_wins_when_duplicates_are_identical() {
        let selection = AdapterSelection::Explicit(discrete());
        let adapters = [adapter(discrete(), true), adapter(discrete(), true)];

        assert_eq!(
            select_adapter(&selection, &adapters),
            SelectionOutcome::Selected(0)
        );
    }

    #[test]
    fn driver_change_still_matches_the_saved_adapter() {
        // The saved identity was projected from the old driver's info;
        // the enumerated Adapter carries the new driver's.
        let saved = AdapterIdentity::from_info(&info("nvidia", "535.01"));
        let current = AdapterIdentity::from_info(&info("nvidia", "560.02"));
        assert_eq!(saved, current);

        let selection = AdapterSelection::Explicit(saved);
        let adapters = [adapter(current, true)];

        assert_eq!(
            select_adapter(&selection, &adapters),
            SelectionOutcome::Selected(0)
        );
    }

    #[test]
    fn missing_saved_adapter_falls_back_to_automatic() {
        let selection = AdapterSelection::Explicit(discrete());
        let adapters = [adapter(
            identity(wgpu::Backend::Gl, wgpu::DeviceType::Cpu),
            true,
        )];

        assert_eq!(
            select_adapter(&selection, &adapters),
            SelectionOutcome::Missing
        );
        // Automatic still has the CPU adapter to fall back to.
        assert_eq!(
            automatic_adapter_index(&adapters, wgpu::PowerPreference::HighPerformance),
            Some(0)
        );
    }

    #[test]
    fn surface_incompatible_match_falls_back_to_automatic() {
        let integrated = identity(wgpu::Backend::Vulkan, wgpu::DeviceType::IntegratedGpu);
        let selection = AdapterSelection::Explicit(discrete());
        let adapters = [adapter(discrete(), false), adapter(integrated, true)];

        assert_eq!(
            select_adapter(&selection, &adapters),
            SelectionOutcome::Incompatible(0)
        );
        // Automatic skips the incompatible saved Adapter.
        assert_eq!(
            automatic_adapter_index(&adapters, wgpu::PowerPreference::HighPerformance),
            Some(1)
        );
    }

    #[test]
    fn automatic_is_the_outcome_without_a_selection() {
        let adapters = [adapter(discrete(), true)];

        assert_eq!(
            select_adapter(&AdapterSelection::Automatic, &adapters),
            SelectionOutcome::Automatic
        );
    }

    #[test]
    fn automatic_ranks_by_power_preference() {
        let integrated = adapter(
            identity(wgpu::Backend::Vulkan, wgpu::DeviceType::IntegratedGpu),
            true,
        );
        let discrete_adapter = adapter(discrete(), true);
        let cpu = adapter(identity(wgpu::Backend::Gl, wgpu::DeviceType::Cpu), true);
        let adapters = [integrated.clone(), discrete_adapter, cpu];

        assert_eq!(
            automatic_adapter_index(&adapters, wgpu::PowerPreference::HighPerformance),
            Some(1),
            "high-performance prefers the discrete Adapter"
        );
        assert_eq!(
            automatic_adapter_index(&adapters, wgpu::PowerPreference::LowPower),
            Some(0),
            "low-power prefers the integrated Adapter"
        );
        assert_eq!(
            automatic_adapter_index(&adapters, wgpu::PowerPreference::None),
            Some(0),
            "no preference keeps enumeration order"
        );
        assert_eq!(
            automatic_adapter_index(&[], wgpu::PowerPreference::HighPerformance),
            None
        );
        assert_eq!(
            automatic_adapter_index(
                &[adapter(discrete(), false)],
                wgpu::PowerPreference::HighPerformance
            ),
            None,
            "no compatible Adapter means no Automatic pick"
        );
        let _ = integrated;
    }

    #[test]
    fn absent_table_means_automatic() {
        let store = temp_store("adapter_missing");

        let config = AdapterSelectionConfig::load_from(Some(store.clone()));

        assert_eq!(config.selection(), &AdapterSelection::Automatic);
        // Nothing was written, so there is no store directory to clean.
        let _ = std::fs::remove_dir_all(store.parent().unwrap());
    }

    #[test]
    fn absent_adapter_table_in_an_existing_file_means_automatic() {
        let store = write_store("adapter_no_gpu", "[video]\nzoom = 2\n");

        let config = AdapterSelectionConfig::load_from(Some(store.clone()));

        assert_eq!(config.selection(), &AdapterSelection::Automatic);
        cleanup(&store);
    }

    #[test]
    fn partial_table_means_automatic_and_the_saved_text_is_kept() {
        let body = "[gpu.adapter]\nbackend = \"vulkan\"\nvendor = 4318\n";
        let store = write_store("adapter_partial", body);

        let config = AdapterSelectionConfig::load_from(Some(store.clone()));

        assert_eq!(config.selection(), &AdapterSelection::Automatic);
        assert_eq!(std::fs::read_to_string(&store).unwrap(), body);
        cleanup(&store);
    }

    #[test]
    fn malformed_table_means_automatic_and_the_saved_text_is_kept() {
        let body = "[gpu.adapter]\nbackend = \"vulkan\"\nvendor = \"oops\"\ndevice = 0x2484\ndevice_type = \"discrete-gpu\"\npci_bus_id = \"0000:01:00.0\"\nname = \"NVIDIA RTX 3070\"\n";
        let store = write_store("adapter_malformed", body);

        let config = AdapterSelectionConfig::load_from(Some(store.clone()));

        assert_eq!(config.selection(), &AdapterSelection::Automatic);
        assert_eq!(std::fs::read_to_string(&store).unwrap(), body);
        cleanup(&store);
    }

    #[test]
    fn unknown_backend_word_means_automatic_and_the_saved_text_is_kept() {
        let body = "[gpu.adapter]\nbackend = \"future-backend\"\nvendor = 4318\ndevice = 9320\ndevice_type = \"discrete-gpu\"\npci_bus_id = \"0000:01:00.0\"\nname = \"NVIDIA RTX 3070\"\n";
        let store = write_store("adapter_unknown_backend", body);

        let config = AdapterSelectionConfig::load_from(Some(store.clone()));

        assert_eq!(config.selection(), &AdapterSelection::Automatic);
        assert_eq!(std::fs::read_to_string(&store).unwrap(), body);
        cleanup(&store);
    }

    #[test]
    fn empty_identity_fields_still_round_trip() {
        // Integrated adapters on some platforms report no PCI bus ID.
        let identity = AdapterIdentity {
            backend: wgpu::Backend::Metal,
            vendor: 0x106b,
            device: 0x3c03,
            device_type: wgpu::DeviceType::IntegratedGpu,
            pci_bus_id: String::new(),
            name: "Apple M1".to_owned(),
        };
        let store = temp_store("adapter_empty_pci");
        let mut config = AdapterSelectionConfig::load_from(Some(store.clone()));

        config.set(AdapterSelection::Explicit(identity.clone()));

        assert_eq!(
            AdapterSelectionConfig::load_from(Some(store.clone())).selection(),
            &AdapterSelection::Explicit(identity)
        );
        cleanup(&store);
    }

    #[test]
    fn persistence_round_trip_writes_one_field_per_component() {
        let store = temp_store("adapter_round_trip");
        let mut config = AdapterSelectionConfig::load_from(Some(store.clone()));

        config.set(AdapterSelection::Explicit(discrete()));

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(body.contains("[gpu.adapter]"), "{body}");
        assert!(body.contains("backend = \"vulkan\""), "{body}");
        assert!(body.contains("vendor = 4318"), "{body}");
        assert!(body.contains("device = 9348"), "{body}");
        assert!(body.contains("device_type = \"discrete-gpu\""), "{body}");
        assert!(body.contains("pci_bus_id = \"0000:01:00.0\""), "{body}");
        assert!(body.contains("name = \"NVIDIA RTX 3070\""), "{body}");
        assert!(!body.contains("535"), "no driver info is persisted: {body}");
        assert_eq!(
            AdapterSelectionConfig::load_from(Some(store.clone())),
            config
        );
        cleanup(&store);
    }

    #[test]
    fn automatic_clears_the_saved_table() {
        let store = temp_store("adapter_clear");
        let mut config = AdapterSelectionConfig::load_from(Some(store.clone()));
        config.set(AdapterSelection::Explicit(discrete()));

        config.set(AdapterSelection::Automatic);

        let body = std::fs::read_to_string(&store).unwrap();
        assert!(!body.contains("backend"), "{body}");
        assert_eq!(
            AdapterSelectionConfig::load_from(Some(store.clone())).selection(),
            &AdapterSelection::Automatic
        );
        cleanup(&store);
    }

    #[test]
    fn explicit_selection_installs_a_selector_automatic_installs_none() {
        // With a selector installed egui-wgpu ignores the power
        // preference, so an explicit selection overrides the environment;
        // without one Automatic keeps today's environment behaviour.
        fn has_selector(configuration: &WgpuConfiguration) -> bool {
            match &configuration.wgpu_setup {
                WgpuSetup::CreateNew(create_new) => create_new.native_adapter_selector.is_some(),
                WgpuSetup::Existing(_) => false,
            }
        }

        assert!(has_selector(&wgpu_configuration(
            &AdapterSelection::Explicit(discrete())
        )));
        assert!(!has_selector(&wgpu_configuration(
            &AdapterSelection::Automatic
        )));
    }

    #[test]
    fn restart_is_required_exactly_when_the_selection_differs_from_the_in_use_adapter() {
        let integrated = identity(wgpu::Backend::Vulkan, wgpu::DeviceType::IntegratedGpu);
        let discrete_adapter = discrete();
        // Both presentable: Automatic resolves by device-type rank.
        let adapters = [
            adapter(integrated.clone(), true),
            adapter(discrete_adapter.clone(), true),
        ];
        let high = wgpu::PowerPreference::HighPerformance;

        // Explicit: the in-use Adapter itself needs no restart,
        // any other Adapter does.
        assert!(!restart_required(
            &AdapterSelection::Explicit(discrete_adapter.clone()),
            &adapters,
            Some(&discrete_adapter),
            high,
        ));
        assert!(restart_required(
            &AdapterSelection::Explicit(integrated.clone()),
            &adapters,
            Some(&discrete_adapter),
            high,
        ));
        assert!(restart_required(
            &AdapterSelection::Explicit(discrete_adapter.clone()),
            &adapters,
            None,
            high,
        ));

        // Automatic resolves to the Adapter it would pick: discrete
        // under high-performance, integrated under low-power.
        assert!(!restart_required(
            &AdapterSelection::Automatic,
            &adapters,
            Some(&discrete_adapter),
            high,
        ));
        assert!(restart_required(
            &AdapterSelection::Automatic,
            &adapters,
            Some(&integrated),
            high,
        ));
        assert!(!restart_required(
            &AdapterSelection::Automatic,
            &adapters,
            Some(&integrated),
            wgpu::PowerPreference::LowPower,
        ));

        // No enumerated adapters and nothing in use (headless, and
        // web where no enumeration is exposed): Automatic is what
        // is in use, so no note.
        assert!(!restart_required(
            &AdapterSelection::Automatic,
            &[],
            None,
            high,
        ));
    }

    #[test]
    fn automatic_restart_note_ignores_a_higher_ranked_incompatible_adapter() {
        // Regression: Automatic used to resolve assuming every
        // enumerated Adapter could present, so a top-ranked discrete
        // Adapter that cannot present manufactured a restart note
        // even though Automatic at the next launch picks the in-use
        // integrated Adapter.
        let integrated = identity(wgpu::Backend::Vulkan, wgpu::DeviceType::IntegratedGpu);
        let adapters = [
            adapter(discrete(), false),
            adapter(integrated.clone(), true),
        ];

        assert!(!restart_required(
            &AdapterSelection::Automatic,
            &adapters,
            Some(&integrated),
            wgpu::PowerPreference::HighPerformance,
        ));
        // The compatible discrete Adapter still wins the resolution
        // when it can present.
        let adapters = [adapter(discrete(), true), adapter(integrated.clone(), true)];
        assert!(restart_required(
            &AdapterSelection::Automatic,
            &adapters,
            Some(&integrated),
            wgpu::PowerPreference::HighPerformance,
        ));
    }

    #[test]
    fn device_type_label_keys_cover_every_device_type() {
        // Explicit catalog keys: the derivation from `device_type_str`
        // is pinned by these spellings, not by a parity loop.
        assert_eq!(
            device_type_label_key(wgpu::DeviceType::DiscreteGpu),
            "gpu.device_type.discrete-gpu"
        );
        assert_eq!(
            device_type_label_key(wgpu::DeviceType::IntegratedGpu),
            "gpu.device_type.integrated-gpu"
        );
        assert_eq!(
            device_type_label_key(wgpu::DeviceType::Cpu),
            "gpu.device_type.cpu"
        );
        assert_eq!(
            device_type_label_key(wgpu::DeviceType::VirtualGpu),
            "gpu.device_type.virtual-gpu"
        );
        assert_eq!(
            device_type_label_key(wgpu::DeviceType::Other),
            "gpu.device_type.other"
        );
    }

    /// Drain `adapters` by repeatedly taking the Automatic pick:
    /// the names in pick order, pinning the full ranking.
    fn automatic_pick_order(
        adapters: &[EnumeratedAdapter],
        power_preference: wgpu::PowerPreference,
    ) -> Vec<String> {
        let mut remaining: Vec<EnumeratedAdapter> = adapters.to_vec();
        let mut order = Vec::new();
        while let Some(index) = automatic_adapter_index(&remaining, power_preference) {
            order.push(remaining.remove(index).identity.name);
        }
        order
    }

    fn named_adapter(
        name: &str,
        device_type: wgpu::DeviceType,
        compatible: bool,
    ) -> EnumeratedAdapter {
        let mut named = identity(wgpu::Backend::Vulkan, device_type);
        named.name = name.to_owned();
        adapter(named, compatible)
    }

    #[test]
    fn automatic_ranking_pins_device_type_order_under_each_preference() {
        // Enumeration order deliberately scrambled (worst first) so
        // only the rank key can produce these orders. This pins the
        // hand-ranked mirror of wgpu-core's `get_order` (see the
        // coupling comment on `automatic_adapter_index`): update
        // ranks and these expectations together on a wgpu upgrade.
        let adapters = [
            named_adapter("cpu", wgpu::DeviceType::Cpu, true),
            named_adapter("virtual", wgpu::DeviceType::VirtualGpu, true),
            named_adapter("other", wgpu::DeviceType::Other, true),
            named_adapter("integrated", wgpu::DeviceType::IntegratedGpu, true),
            named_adapter("discrete", wgpu::DeviceType::DiscreteGpu, true),
        ];

        assert_eq!(
            automatic_pick_order(&adapters, wgpu::PowerPreference::HighPerformance),
            ["discrete", "integrated", "other", "virtual", "cpu"],
            "high-performance: discrete, integrated, other, virtual, cpu"
        );
        assert_eq!(
            automatic_pick_order(&adapters, wgpu::PowerPreference::LowPower),
            ["integrated", "discrete", "other", "virtual", "cpu"],
            "low-power swaps only discrete/integrated"
        );
        assert_eq!(
            automatic_pick_order(&adapters, wgpu::PowerPreference::None),
            ["cpu", "virtual", "other", "integrated", "discrete"],
            "no preference keeps enumeration order"
        );
    }

    #[test]
    fn automatic_ranking_is_stable_within_a_rank_and_skips_incompatible() {
        let adapters = [
            named_adapter("discrete-b", wgpu::DeviceType::DiscreteGpu, true),
            named_adapter("discrete-a", wgpu::DeviceType::DiscreteGpu, true),
            named_adapter("integrated-b", wgpu::DeviceType::IntegratedGpu, true),
            named_adapter("integrated-a", wgpu::DeviceType::IntegratedGpu, true),
        ];
        // Stable: within a rank the earliest enumerated wins, under
        // both orientations of the discrete/integrated swap.
        assert_eq!(
            automatic_pick_order(&adapters, wgpu::PowerPreference::HighPerformance),
            ["discrete-b", "discrete-a", "integrated-b", "integrated-a"]
        );
        assert_eq!(
            automatic_pick_order(&adapters, wgpu::PowerPreference::LowPower),
            ["integrated-b", "integrated-a", "discrete-b", "discrete-a"]
        );

        // Surface filter: an incompatible Adapter is skipped even
        // when it outranks every compatible one.
        let adapters = [
            named_adapter("discrete-off", wgpu::DeviceType::DiscreteGpu, false),
            named_adapter("integrated-on", wgpu::DeviceType::IntegratedGpu, true),
            named_adapter("discrete-on", wgpu::DeviceType::DiscreteGpu, true),
        ];
        assert_eq!(
            automatic_adapter_index(&adapters, wgpu::PowerPreference::HighPerformance),
            Some(2),
            "the incompatible discrete Adapter must not win"
        );
        assert_eq!(
            automatic_pick_order(&adapters, wgpu::PowerPreference::HighPerformance),
            ["discrete-on", "integrated-on"]
        );
    }

    /// Opt-in real-hardware smoke (the ignored-GPU-test pattern used
    /// by the video-filter GPU tests in `tests.rs`): the hand-ranked
    /// Automatic pick must agree with wgpu's own `request_adapter`
    /// on the machine it runs on. Run with:
    /// `cargo test -p nes_gui --lib adapter -- --ignored`
    #[test]
    #[ignore = "needs a wgpu adapter; run with: cargo test -p nes_gui --lib adapter -- --ignored"]
    fn automatic_pick_matches_request_adapter_on_real_hardware() {
        let instance = wgpu::Instance::default();
        let adapters = pollster::block_on(instance.enumerate_adapters(wgpu::Backends::all()));
        assert!(
            !adapters.is_empty(),
            "enumeration found no adapters on this machine"
        );
        let listed: Vec<EnumeratedAdapter> = adapters
            .iter()
            .map(|a| enumerated_adapter(a, None))
            .collect();
        for power_preference in [
            wgpu::PowerPreference::HighPerformance,
            wgpu::PowerPreference::LowPower,
        ] {
            let pick = automatic_adapter_index(&listed, power_preference)
                .expect("a compatible adapter exists");
            let requested =
                pollster::block_on(instance.request_adapter(&wgpu::RequestAdapterOptions {
                    power_preference,
                    force_fallback_adapter: false,
                    compatible_surface: None,
                    apply_limit_buckets: false,
                }))
                .expect("wgpu to grant an adapter");
            assert_eq!(
                AdapterIdentity::from_info(&requested.get_info()),
                listed[pick].identity,
                "hand-ranked Automatic pick must match request_adapter under {power_preference:?}"
            );
        }
        // Selection smoke on the same live enumeration: the second
        // enumerated Adapter (or the only one) selects exactly.
        let saved = listed[0].identity.clone();
        assert_eq!(
            select_adapter(&AdapterSelection::Explicit(saved), &listed),
            SelectionOutcome::Selected(0)
        );
    }
}
