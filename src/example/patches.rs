//! Patches to be used in integration tests.
//!
//! This is used to test small variations on existing example models.
use crate::patch::FilePatch;
use anyhow::{Context, Result};
use std::{collections::BTreeMap, sync::LazyLock};
/// Holds patch information for a patched example model
pub struct PatchInfo {
    /// The base example to patch
    pub base_example: &'static str,
    /// File patches to apply to the base example
    pub file_patches: Vec<FilePatch>,
    /// An optional TOML patch to apply to the base example
    pub toml_patch: Option<&'static str>,
}

impl PatchInfo {
    /// Create a new `PatchInfo` with the specified base example, file patches, and optional TOML patch
    pub fn new(
        base_example: &'static str,
        file_patches: Vec<FilePatch>,
        toml_patch: Option<&'static str>,
    ) -> Self {
        Self {
            base_example,
            file_patches,
            toml_patch,
        }
    }
    /// Create a new `PatchInfo` with the specified base example, file patches, and TOML patch
    pub fn new_with_toml_patch(
        base_example: &'static str,
        file_patches: Vec<FilePatch>,
        toml_patch: &'static str,
    ) -> Self {
        Self {
            base_example,
            file_patches,
            toml_patch: Some(toml_patch),
        }
    }
}
/// Map of patches keyed by name, with the file patches and an optional TOML patch
type PatchMap = BTreeMap<&'static str, PatchInfo>;

/// The patches, keyed by name
static PATCHES: LazyLock<PatchMap> = LazyLock::new(get_all_patches);

/// Get all patches
#[allow(clippy::too_many_lines)]
fn get_all_patches() -> PatchMap {
    [
        // The simple example with WNDFRM made discrete
        (
            "simple_tranche_size",
            PatchInfo::new(
                "simple",
                vec![
                    FilePatch::new("processes.csv")
                        .with_deletion("WNDFRM,Wind farm,all,ELCTRI,2020,2040,31.54,")
                        .with_addition("WNDFRM,Wind farm,all,ELCTRI,2020,2040,31.54,0.5"),
                ],
                None,
            ),
        ),
        (
            // The simple example with electricity priced using marginal costs
            "simple_marginal",
            PatchInfo::new(
                "simple",
                vec![FilePatch::new("commodities.csv").with_replacement(&[
                    "id,description,type,time_slice_level,pricing_strategy,units",
                    "GASPRD,Gas produced,sed,season,,PJ",
                    "GASNAT,Natural gas,sed,season,,PJ",
                    "ELCTRI,Electricity,sed,daynight,marginal,PJ",
                    "RSHEAT,Residential heating,svd,daynight,,PJ",
                    "CO2EMT,CO2 emitted,oth,annual,,ktCO2",
                ])],
                None,
            ),
        ),
        (
            // The simple example with gas commodities priced using full costs
            "simple_full",
            PatchInfo::new(
                "simple",
                vec![FilePatch::new("commodities.csv").with_replacement(&[
                    "id,description,type,time_slice_level,pricing_strategy,units",
                    "GASPRD,Gas produced,sed,season,full,PJ",
                    "GASNAT,Natural gas,sed,season,full,PJ",
                    "ELCTRI,Electricity,sed,daynight,,PJ",
                    "RSHEAT,Residential heating,svd,daynight,,PJ",
                    "CO2EMT,CO2 emitted,oth,annual,,ktCO2",
                ])],
                None,
            ),
        ),
        (
            // The simple example with electricity priced using average marginal costs
            "simple_marginal_average",
            PatchInfo::new(
                "simple",
                vec![FilePatch::new("commodities.csv").with_replacement(&[
                    "id,description,type,time_slice_level,pricing_strategy,units",
                    "GASPRD,Gas produced,sed,season,,PJ",
                    "GASNAT,Natural gas,sed,season,,PJ",
                    "ELCTRI,Electricity,sed,daynight,marginal_average,PJ",
                    "RSHEAT,Residential heating,svd,daynight,,PJ",
                    "CO2EMT,CO2 emitted,oth,annual,,ktCO2",
                ])],
                None,
            ),
        ),
        // The simple example with the ironing-out loop turned on
        (
            "simple_ironing_out",
            PatchInfo::new("simple", vec![], Some("max_ironing_out_iterations = 10")),
        ),
        // The simple example with mothball_years set to a value >0
        (
            "simple_mothball",
            PatchInfo::new("simple", vec![], Some("mothball_years = 10")),
        ),
        // The simple example with a competitive agent
        (
            "simple_competitive",
            PatchInfo::new(
                "simple",
                vec![
                    FilePatch::new("agents.csv")
                        .with_deletion("A0_ELC,Electricity generators,all,single,,portfolio")
                        .with_addition("A0_ELC,Electricity generators,all,single,,competitive"),
                ],
                None,
            ),
        ),
        // The simple example with two electricity agents
        (
            "simple_two_agents",
            PatchInfo::new(
                "simple",
                vec![
                    FilePatch::new("agents.csv")
                        .with_addition("A1_ELC,Electricity generators,all,single,,portfolio"),
                    FilePatch::new("agent_objectives.csv").with_addition("A1_ELC,all,lcox,,"),
                    FilePatch::new("agent_commodity_portions.csv")
                        .with_deletion("A0_ELC,ELCTRI,all,1")
                        .with_addition("A0_ELC,ELCTRI,all,0.7")
                        .with_addition("A1_ELC,ELCTRI,all,0.3"),
                    FilePatch::new("assets.csv")
                        .with_deletion("WNDFRM,GBR,A0_ELC,3.964844,2020")
                        .with_deletion("GASCGT,GBR,A0_ELC,2.43,2020")
                        .with_addition("WNDFRM,GBR,A0_ELC,2.7753908,2020")
                        .with_addition("WNDFRM,GBR,A1_ELC,1.1894532,2020")
                        .with_addition("GASCGT,GBR,A0_ELC,1.701,2020")
                        .with_addition("GASCGT,GBR,A1_ELC,0.729,2020"),
                ],
                None,
            ),
        ),
        // The circularity example with the electricity-hydrogen loop split over two agents
        (
            "circularity_between_agents",
            PatchInfo::new(
                "circularity",
                vec![
                    FilePatch::new("agents.csv")
                        .with_addition("A0_H2Y,Hydrogen producers,all,single,,portfolio"),
                    FilePatch::new("agent_objectives.csv").with_addition("A0_H2Y,all,lcox,,"),
                    FilePatch::new("agent_commodity_portions.csv")
                        .with_deletion("A0_ELC,H2YPRD,all,1")
                        .with_addition("A0_H2Y,H2YPRD,all,1"),
                    FilePatch::new("assets.csv")
                        .with_deletion("H2YPRO,GBR,A0_ELC,33.52,2020")
                        .with_addition("H2YPRO,GBR,A0_H2Y,33.52,2020"),
                ],
                None,
            ),
        ),
    ]
    .into_iter()
    .collect()
}

/// Get the names for all the patches
pub fn get_patch_names() -> impl Iterator<Item = &'static str> {
    PATCHES.keys().copied()
}

/// Get patches for the named patched example
pub fn get_patches(name: &str) -> Result<&'static PatchInfo> {
    PATCHES
        .get(name)
        .with_context(|| format!("Patched example '{name}' not found"))
}
