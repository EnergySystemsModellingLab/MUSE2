//! Common routines for handling input data.
use crate::graph::agents::{AgentGraph, build_agent_graphs_for_model, solve_agent_order_for_model};
use crate::graph::markets::solve_market_order_for_model;
use crate::graph::validate::validate_commodity_graphs_for_model;
use crate::graph::{CommoditiesGraph, build_commodity_graphs_for_model};
use crate::id::{HasID, ID};
use crate::model::{Model, ModelParameters};
use crate::timeit::LoadModelTimer;
use crate::units::UnitType;
use anyhow::{Context, Result, bail, ensure};
use float_cmp::approx_eq;
use indexmap::IndexMap;
use itertools::Itertools;
use serde::de::{Deserialize, DeserializeOwned, Deserializer};
use std::collections::HashMap;
use std::fmt::{self, Write};
use std::fs;
use std::hash::Hash;
use std::path::Path;

mod agent;
use agent::read_agents;
mod asset;
use asset::read_user_assets;
mod commodity;
use commodity::read_commodities;
mod process;
use process::read_processes;
mod region;
use region::read_regions;
mod time_slice;
use time_slice::read_time_slice_info;
mod range;
use range::{parse_range, parse_range_parts};
mod year;
use year::parse_year_str;

/// A trait which provides a method to insert a key and value into a map
pub trait Insert<K, V> {
    /// Insert a key and value into the map
    fn insert(&mut self, key: K, value: V) -> Option<V>;
}

impl<K: Eq + Hash, V> Insert<K, V> for HashMap<K, V> {
    fn insert(&mut self, key: K, value: V) -> Option<V> {
        HashMap::insert(self, key, value)
    }
}

impl<K: Eq + Hash, V> Insert<K, V> for IndexMap<K, V> {
    fn insert(&mut self, key: K, value: V) -> Option<V> {
        IndexMap::insert(self, key, value)
    }
}

/// Read a series of type `T`s from a CSV file.
///
/// Returns an error if the file is empty.
///
/// # Arguments
///
/// * `file_path` - Path to the CSV file
pub fn read_csv<'a, T: DeserializeOwned + 'a>(
    file_path: &'a Path,
) -> Result<impl Iterator<Item = T> + 'a> {
    let vec = read_csv_internal(file_path)?;
    if vec.is_empty() {
        bail!("CSV file {} cannot be empty", file_path.display());
    }
    Ok(vec.into_iter())
}

/// Read a series of type `T`s from a CSV file.
///
/// # Arguments
///
/// * `file_path` - Path to the CSV file
pub fn read_csv_optional<'a, T: DeserializeOwned + 'a>(
    file_path: &'a Path,
) -> Result<impl Iterator<Item = T> + 'a> {
    if !file_path.exists() {
        return Ok(Vec::new().into_iter());
    }

    let vec = read_csv_internal(file_path)?;
    Ok(vec.into_iter())
}

fn read_csv_internal<'a, T: DeserializeOwned + 'a>(file_path: &'a Path) -> Result<Vec<T>> {
    let vec = csv::ReaderBuilder::new()
        .trim(csv::Trim::All)
        .from_path(file_path)
        .with_context(|| input_err_msg(file_path))?
        .into_deserialize()
        .process_results(|iter| iter.collect_vec())
        .with_context(|| input_err_msg(file_path))?;

    Ok(vec)
}

/// Parse a TOML file at the specified path.
///
/// # Arguments
///
/// * `file_path` - Path to the TOML file
///
/// # Returns
///
/// * The deserialised TOML data or an error if the file could not be read or parsed.
pub fn read_toml<T: DeserializeOwned>(file_path: &Path) -> Result<T> {
    let toml_str = fs::read_to_string(file_path).with_context(|| input_err_msg(file_path))?;
    let toml_data = toml::from_str(&toml_str).with_context(|| input_err_msg(file_path))?;
    Ok(toml_data)
}

/// Read a Dimensionless float, checking that it is between 0 and 1 (inclusive)
pub fn deserialise_proportion<'de, D, T>(deserialiser: D) -> Result<T, D::Error>
where
    T: UnitType,
    D: Deserializer<'de>,
{
    let value = f64::deserialize(deserialiser)?;
    if !(0.0..=1.0).contains(&value) {
        Err(serde::de::Error::custom("Value must be >= 0 and <= 1"))?;
    }

    Ok(T::new(value))
}

/// Read a Dimensionless float, checking that it is greater than 0 and less than or equal to 1
pub fn deserialise_proportion_nonzero<'de, D, T>(deserialiser: D) -> Result<T, D::Error>
where
    T: UnitType,
    D: Deserializer<'de>,
{
    let value = f64::deserialize(deserialiser)?;
    if !(value > 0.0 && value <= 1.0) {
        Err(serde::de::Error::custom("Value must be > 0 and <= 1"))?;
    }

    Ok(T::new(value))
}

/// Read a value, checking that it is finite and greater than or equal to zero
pub fn deserialise_finite_non_negative<'de, D, T>(deserialiser: D) -> Result<T, D::Error>
where
    T: UnitType,
    D: Deserializer<'de>,
{
    let value = f64::deserialize(deserialiser)?;
    if !(value.is_finite() && value >= 0.0) {
        Err(serde::de::Error::custom(
            "Value must be a finite number greater than or equal to zero",
        ))?;
    }

    Ok(T::new(value))
}

/// Format an error message to include the file path. To be used with `anyhow::Context`.
pub fn input_err_msg<P: AsRef<Path>>(file_path: P) -> String {
    format!("Error reading {}", file_path.as_ref().display())
}

/// Read a CSV file of items with IDs.
///
/// As this function is only ever used for top-level CSV files (i.e. the ones which actually define
/// the IDs for a given type), we use an ordered map to maintain the order in the input files.
fn read_csv_id_file<T, I: ID>(file_path: &Path) -> Result<IndexMap<I, T>>
where
    T: HasID<I> + DeserializeOwned,
{
    fn fill_and_validate_map<T, I: ID>(file_path: &Path) -> Result<IndexMap<I, T>>
    where
        T: HasID<I> + DeserializeOwned,
    {
        let mut map = IndexMap::new();
        for record in read_csv::<T>(file_path)? {
            let id = record.get_id().clone();
            let existing = map.insert(id.clone(), record).is_some();
            ensure!(!existing, "Duplicate ID found: {id}");
        }
        ensure!(!map.is_empty(), "CSV file is empty");

        Ok(map)
    }

    fill_and_validate_map(file_path).with_context(|| input_err_msg(file_path))
}

/// Check that fractions sum to (approximately) one
fn check_values_sum_to_one_approx<I, T>(fractions: I) -> Result<()>
where
    T: UnitType,
    I: Iterator<Item = T>,
{
    let sum = fractions.sum();
    ensure!(
        approx_eq!(T, sum, T::new(1.0), epsilon = 1e-5),
        "Sum of fractions does not equal one (actual: {sum})"
    );

    Ok(())
}

/// Check whether an iterator contains values that are sorted and unique
pub fn is_sorted_and_unique<T, I>(iter: I) -> bool
where
    T: PartialOrd + Clone,
    I: IntoIterator<Item = T>,
{
    is_sorted_and_unique_with(iter, |a, b| a < b)
}

/// Check whether an iterator contains values that are sorted and unique, comparing with a custom
/// function
pub fn is_sorted_and_unique_with<T, I, F>(iter: I, mut less_than: F) -> bool
where
    T: Clone,
    I: IntoIterator<Item = T>,
    F: FnMut(&T, &T) -> bool,
{
    iter.into_iter()
        .tuple_windows()
        .all(|(a, b)| less_than(&a, &b))
}

/// Insert a key-value pair into a map implementing the `Insert` trait if the key does not
/// already exist.
///
/// If the key already exists, this returns an error with a message indicating the key's
/// existence.
pub fn try_insert<M, K, V>(map: &mut M, key: &K, value: V) -> Result<()>
where
    M: Insert<K, V>,
    K: Eq + Hash + Clone + std::fmt::Debug,
{
    let existing = map.insert(key.clone(), value).is_some();
    ensure!(!existing, "Key {key:?} already exists in the map");
    Ok(())
}

/// Format a list of items with a cap on display count for error messages
pub fn format_items_with_cap<I, J, T>(items: I) -> String
where
    I: IntoIterator<Item = T, IntoIter = J>,
    J: ExactSizeIterator<Item = T>,
    T: fmt::Debug,
{
    const MAX_DISPLAY: usize = 10;

    let items = items.into_iter();
    let total_count = items.len();

    // Format items with fmt::Debug::fmt() and separate with commas
    let formatted_items = items
        .take(MAX_DISPLAY)
        .format_with(", ", |items, f| f(&format_args!("{items:?}")));
    let mut out = format!("[{formatted_items}]");

    // If there are remaining items, include the count
    if total_count > MAX_DISPLAY {
        write!(&mut out, " and {} more", total_count - MAX_DISPLAY).unwrap();
    }

    out
}

/// Read a model from the specified directory.
///
/// # Arguments
///
/// * `model_dir` - Folder containing model configuration files
///
/// # Returns
///
/// The static model data ([`Model`]) or an error.
#[context_manager::wrap(LoadModelTimer)]
pub fn load_model<P: AsRef<Path>>(model_dir: P) -> Result<Model> {
    let model_params = ModelParameters::from_path(&model_dir)?;

    let time_slice_info = read_time_slice_info(model_dir.as_ref())?;
    let regions = read_regions(model_dir.as_ref())?;
    let region_ids = regions.keys().cloned().collect();
    let years = &model_params.milestone_years;

    let commodities = read_commodities(model_dir.as_ref(), &region_ids, &time_slice_info, years)?;
    let processes = read_processes(
        model_dir.as_ref(),
        &commodities,
        &region_ids,
        &time_slice_info,
        years,
    )?;
    let agents = read_agents(
        model_dir.as_ref(),
        &commodities,
        &processes,
        &region_ids,
        years,
    )?;
    for (process_id, process) in &processes {
        for (agent_id, _, _) in process.investment_constraints.keys() {
            ensure!(
                agents.contains_key(agent_id),
                "Unknown agent ID '{agent_id}' in investment constraints for process \
                 '{process_id}'"
            );
        }
    }
    let user_assets = read_user_assets(model_dir.as_ref(), &agents, &processes, &region_ids)?;

    // Build and validate commodity graphs for all regions and years
    let commodity_graphs = build_commodity_graphs_for_model(&processes, &region_ids, years);
    validate_commodity_graphs_for_model(
        &commodity_graphs,
        &processes,
        &commodities,
        &time_slice_info,
    )?;

    // Solve the market order for each region/year
    let market_order = solve_market_order_for_model(&commodity_graphs, &commodities, years)?;

    // Solve the order in which agents are solved for each year
    let agent_graphs = build_agent_graphs_for_model(&processes, &agents, &user_assets, years)?;
    let agent_order = solve_agent_order_for_model(&agent_graphs)?;

    let model_path = model_dir
        .as_ref()
        .canonicalize()
        .context("Could not parse path to model")?;
    let model = Model {
        model_path,
        parameters: model_params,
        agents,
        commodities,
        processes,
        time_slice_info,
        regions,
        user_assets,
        market_order,
        agent_order,
    };
    Ok(model)
}

/// Load commodity flow graphs for a model.
///
/// Loads necessary input data and creates both standard commodity graphs and agent graphs for
/// each year.
///
/// Graphs validation is NOT performed. This ensures that graphs can be generated even when
/// validation would fail, which may be helpful for debugging.
pub fn load_graphs<P: AsRef<Path>>(
    model_dir: P,
) -> Result<(IndexMap<u32, CommoditiesGraph>, IndexMap<u32, AgentGraph>)> {
    let model_params = ModelParameters::from_path(&model_dir)?;

    let time_slice_info = read_time_slice_info(model_dir.as_ref())?;
    let regions = read_regions(model_dir.as_ref())?;
    let region_ids = regions.keys().cloned().collect();
    let years = &model_params.milestone_years;

    let commodities = read_commodities(model_dir.as_ref(), &region_ids, &time_slice_info, years)?;
    let processes = read_processes(
        model_dir.as_ref(),
        &commodities,
        &region_ids,
        &time_slice_info,
        years,
    )?;
    let agents = read_agents(
        model_dir.as_ref(),
        &commodities,
        &processes,
        &region_ids,
        years,
    )?;
    let user_assets = read_user_assets(model_dir.as_ref(), &agents, &processes, &region_ids)?;

    let commodity_graphs = build_commodity_graphs_for_model(&processes, &region_ids, years);
    let agent_graphs = build_agent_graphs_for_model(&processes, &agents, &user_assets, years)?;
    Ok((commodity_graphs, agent_graphs))
}

#[cfg(test)]
mod tests {
    use super::*;
    use crate::id::GenericID;
    use crate::units::Dimensionless;
    use rstest::rstest;
    use serde::Deserialize;
    use serde::de::IntoDeserializer;
    use serde::de::value::{Error as ValueError, F64Deserializer};
    use std::fs::File;
    use std::io::Write;
    use std::path::PathBuf;
    use tempfile::tempdir;

    #[derive(Debug, PartialEq, Deserialize)]
    struct Record {
        id: GenericID,
        value: u32,
    }

    impl HasID<GenericID> for Record {
        fn get_id(&self) -> &GenericID {
            &self.id
        }
    }

    /// Create an example CSV file in `dir_path`
    fn create_csv_file(dir_path: &Path, contents: &str) -> PathBuf {
        let file_path = dir_path.join("test.csv");
        let mut file = File::create(&file_path).unwrap();
        writeln!(file, "{contents}").unwrap();
        file_path
    }

    /// Test a normal read
    #[test]
    fn read_csv_works() {
        let dir = tempdir().unwrap();
        let file_path = create_csv_file(dir.path(), "id,value\nhello,1\nworld,2\n");
        let records: Vec<Record> = read_csv(&file_path).unwrap().collect();
        assert_eq!(
            records,
            &[
                Record {
                    id: "hello".into(),
                    value: 1,
                },
                Record {
                    id: "world".into(),
                    value: 2,
                }
            ]
        );

        // File with leading/trailing whitespace
        let dir = tempdir().unwrap();
        let file_path = create_csv_file(dir.path(), "id  , value\t\n  hello\t ,1\n world ,2\n");
        let records: Vec<Record> = read_csv(&file_path).unwrap().collect();
        assert_eq!(
            records,
            &[
                Record {
                    id: "hello".into(),
                    value: 1,
                },
                Record {
                    id: "world".into(),
                    value: 2,
                }
            ]
        );

        // File with no data (only column headers)
        let file_path = create_csv_file(dir.path(), "id,value\n");
        assert!(read_csv::<Record>(&file_path).is_err());
        assert!(
            read_csv_optional::<Record>(&file_path)
                .unwrap()
                .next()
                .is_none()
        );

        // Missing file
        let dir = tempdir().unwrap();
        let file_path = dir.path().join("a_missing_file.csv");
        assert!(!file_path.exists());
        assert!(read_csv::<Record>(&file_path).is_err());
        // optional csv's should return empty iterator
        assert!(
            read_csv_optional::<Record>(&file_path)
                .unwrap()
                .next()
                .is_none()
        );
    }

    #[test]
    fn read_toml_works() {
        let dir = tempdir().unwrap();
        let file_path = dir.path().join("test.toml");
        {
            let mut file = File::create(&file_path).unwrap();
            writeln!(file, "id = \"hello\"\nvalue = 1").unwrap();
        }

        assert_eq!(
            read_toml::<Record>(&file_path).unwrap(),
            Record {
                id: "hello".into(),
                value: 1,
            }
        );

        {
            let mut file = File::create(&file_path).unwrap();
            writeln!(file, "bad toml syntax").unwrap();
        }

        read_toml::<Record>(&file_path).unwrap_err();
    }

    #[rstest]
    #[case(0.0, true, false)]
    #[case(0.01, true, true)]
    #[case(0.5, true, true)]
    #[case(1.0, true, true)]
    #[case(-1.0, false, false)]
    #[case(2.0, false, false)]
    #[case(f64::NAN, false, false)]
    #[case(f64::INFINITY, false, false)]
    fn deserialise_proportion_works(
        #[case] value: f64,
        #[case] valid: bool,
        #[case] valid_nonzero: bool,
    ) {
        let check = |result: Result<Dimensionless, ValueError>, expected_valid: bool| {
            if expected_valid {
                assert_eq!(result, Ok(Dimensionless(value)));
            } else {
                result.unwrap_err();
            }
        };

        let deserialiser: F64Deserializer<ValueError> = value.into_deserializer();
        check(deserialise_proportion(deserialiser), valid);
        let deserialiser: F64Deserializer<ValueError> = value.into_deserializer();
        check(deserialise_proportion_nonzero(deserialiser), valid_nonzero);
    }

    #[rstest]
    #[case(0.0, true)] // Valid: zero
    #[case(1e-10, true)] // Valid: small positive value
    #[case(f64::MAX, true)] // Valid: maximum finite value
    #[case(-1e-10, false)] // Invalid: negative value
    #[case(-1.0, false)] // Invalid: negative value
    #[case(f64::NAN, false)] // Invalid: NaN
    #[case(f64::INFINITY, false)] // Invalid: positive infinity
    #[case(f64::NEG_INFINITY, false)] // Invalid: negative infinity
    fn deserialise_finite_non_negative_works(#[case] value: f64, #[case] expected_valid: bool) {
        let deserialiser: F64Deserializer<ValueError> = value.into_deserializer();
        let result = deserialise_finite_non_negative(deserialiser);
        if expected_valid {
            assert_eq!(result, Ok(Dimensionless(value)));
        } else {
            result.unwrap_err();
        }
    }

    #[test]
    fn check_values_sum_to_one_approx_works() {
        // Single input, valid
        check_values_sum_to_one_approx([Dimensionless(1.0)].into_iter()).unwrap();

        // Multiple inputs, valid
        check_values_sum_to_one_approx([Dimensionless(0.4), Dimensionless(0.6)].into_iter())
            .unwrap();

        // Single input, invalid
        assert!(check_values_sum_to_one_approx([Dimensionless(0.5)].into_iter()).is_err());

        // Multiple inputs, invalid
        assert!(
            check_values_sum_to_one_approx([Dimensionless(0.4), Dimensionless(0.3)].into_iter())
                .is_err()
        );

        // Edge cases
        assert!(
            check_values_sum_to_one_approx([Dimensionless(f64::INFINITY)].into_iter()).is_err()
        );
        assert!(check_values_sum_to_one_approx([Dimensionless(f64::NAN)].into_iter()).is_err());
    }

    #[rstest]
    #[case(&[], true)]
    #[case(&[1], true)]
    #[case(&[1,2], true)]
    #[case(&[1,2,3,4], true)]
    #[case(&[2,1],false)]
    #[case(&[1,1],false)]
    #[case(&[1,3,2,4], false)]
    fn is_sorted_and_unique_works(#[case] values: &[u32], #[case] expected: bool) {
        assert_eq!(is_sorted_and_unique(values), expected);
    }

    #[test]
    fn format_items_with_cap_works() {
        let items = vec!["a", "b", "c"];
        assert_eq!(format_items_with_cap(&items), r#"["a", "b", "c"]"#);

        // Test with more than 10 items to trigger the cap
        let many_items = vec!["a", "b", "c", "d", "e", "f", "g", "h", "i", "j", "k", "l"];
        assert_eq!(
            format_items_with_cap(&many_items),
            r#"["a", "b", "c", "d", "e", "f", "g", "h", "i", "j"] and 2 more"#
        );
    }
}
