//! Integration tests for CLI commands.
use rstest::rstest;

use itertools::Itertools;
use std::fs;
use std::path::{self};
use tempfile::tempdir;

mod common;
use common::{assert_muse2_runs, get_muse2_stderr, get_muse2_stdout};

const EXAMPLE_NAME: &str = "simple";
const MODEL_DIR: &str = "examples/simple";
const PATCH_EXAMPLE_NAME: &str = "simple_tranche_size";

/// Test the `help` command
#[test]
fn check_help_command() {
    assert!(
        get_muse2_stdout(&["help"]).contains(
            format!(
                "https://energysystemsmodellinglab.github.io/MUSE2/v{}/",
                env!("CARGO_PKG_VERSION")
            )
            .as_str()
        )
    );
}

/// Test the `run` command
#[test]
fn check_run_command() {
    // Save results to non-existent directory to check that directory creation works
    let tempdir = tempdir().unwrap();
    let output_dir = tempdir.path().join("results");
    assert_muse2_runs(&[
        "run",
        MODEL_DIR,
        "--output-dir",
        &output_dir.to_string_lossy(),
    ]);
}

/// Test the `run` command fails if model inside output folder
#[test]
fn check_run_command_model_inside_output() {
    // Save results to non-existent directory to check that directory creation works
    let tempdir = tempdir().unwrap();
    let output_dir = tempdir.path().join("results");
    let model_dir = path::absolute(output_dir.join("model")).unwrap();
    assert!(
        get_muse2_stderr(&[
            "run",
            &model_dir.to_string_lossy(),
            "--output-dir",
            &output_dir.to_string_lossy(),
        ])
        .contains("Error: Model input data cannot be inside output folder")
    );
}

/// Test the `save-graphs` command
#[test]
fn check_save_graphs_command() {
    // Save results to non-existent directory to check that directory creation works
    let tempdir = tempdir().unwrap();
    let output_dir = tempdir.path().join("graphs");
    assert_muse2_runs(&[
        "save-graphs",
        MODEL_DIR,
        "--output-dir",
        &output_dir.to_string_lossy(),
    ]);

    // Check that at least one DOT file was created
    assert!(output_dir.join("2020.dot").exists());
}

/// Test the `validate` command
#[test]
fn check_validate_command() {
    assert_muse2_runs(&["validate", MODEL_DIR]);
}

/// Test the `example list` command
#[rstest]
#[case(true)]
#[case(false)]
fn check_example_list_command(#[case] patch: bool) {
    let mut args = vec!["example", "list"];
    if patch {
        args.push("--patch");
    }

    let stdout = get_muse2_stdout(&args);
    let lines = stdout.split('\n').collect_vec();
    assert!(lines.first().is_some_and(|s| !s.is_empty()));
    assert!(lines.last().is_some_and(|s| s.is_empty()));
}

/// Test the `example info` command
#[test]
fn check_example_info_command() {
    assert_ne!(get_muse2_stdout(&["example", "info", EXAMPLE_NAME]), "");
}

#[test]
fn check_no_copy_input_files_flag() {
    let tempdir = tempdir().unwrap();
    let output_dir = tempdir.path().join("results");
    assert_muse2_runs(&[
        "run",
        MODEL_DIR,
        "--output-dir",
        &output_dir.to_string_lossy(),
        "--no-copy-input-files",
    ]);

    // Check that input files were not copied to the output directory
    assert!(!output_dir.join("input").exists());
}

/// Test the `example extract`
#[rstest]
#[case(true)]
#[case(false)]
fn check_example_extract_command(#[case] patch: bool) {
    let tmp = tempdir().unwrap();
    let output_dir = tmp.path().join("out");
    let output_dir_str = output_dir.to_string_lossy();
    let mut args = vec!["example", "extract"];
    if patch {
        args.extend(["--patch", PATCH_EXAMPLE_NAME]);
    } else {
        args.push(EXAMPLE_NAME);
    }
    args.push(&output_dir_str);

    assert_muse2_runs(&args);
    assert!(
        output_dir.read_dir().unwrap().next().is_some(),
        "Output dir is empty"
    );
}

/// Test `example extract` when the destination folder already exists
#[rstest]
#[case(true)]
#[case(false)]
fn check_example_extract_command_overwrite(#[case] patch: bool) {
    let tmp = tempdir().unwrap();
    let output_dir = tmp.path().join("out");
    let output_dir_str = output_dir.to_string_lossy();
    let old_file = output_dir.join("old_file.csv");
    fs::create_dir(&output_dir).unwrap();
    fs::write(&old_file, "old").unwrap();

    let mut args = vec!["example", "extract"];
    if patch {
        args.extend(["--patch", PATCH_EXAMPLE_NAME]);
    } else {
        args.push(EXAMPLE_NAME);
    }
    args.push(&output_dir_str);

    // Without --overwrite, the command should fail and leave the folder alone
    assert!(get_muse2_stderr(&args).contains("--overwrite"));
    assert!(old_file.exists());

    // With --overwrite, the folder should be replaced
    args.push("--overwrite");
    assert_muse2_runs(&args);
    assert!(!old_file.exists());
    assert!(output_dir.join("model.toml").exists());
}

/// Check that a mistyped example name doesn't cause the destination folder to be deleted
#[test]
fn check_example_extract_command_overwrite_invalid_name() {
    let tmp = tempdir().unwrap();
    let old_file = tmp.path().join("old_file.csv");
    fs::write(&old_file, "old").unwrap();

    let stderr = get_muse2_stderr(&[
        "example",
        "extract",
        "not_an_example",
        &tmp.path().to_string_lossy(),
        "--overwrite",
    ]);
    assert!(stderr.contains("not found"));
    assert!(old_file.exists());
}

/// Test the `example run` command with no additional flags
#[test]
fn check_example_run_command() {
    let tmp = tempdir().unwrap();
    let output_dir = tmp.path().join("out");
    let output_dir_str = output_dir.to_string_lossy();

    assert_muse2_runs(&["example", "run", "simple", "--output-dir", &output_dir_str]);
}

// NB: `example run` extra flags are covered by regression tests
