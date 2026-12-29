//! Code related to the example models and the CLI commands for interacting with them.
use super::{RunOpts, handle_run_command};
use crate::example::patches::{get_patch_names, get_patches};
use crate::example::{Example, get_example_names};
use crate::log::SetLogger;
use crate::patch::ModelPatch;
use anyhow::{Context, Result, ensure};
use clap::Subcommand;
use std::fs;
use std::path::{Path, PathBuf};
use tempfile::TempDir;

/// The available subcommands for managing example models.
#[derive(Subcommand)]
pub enum ExampleSubcommands {
    /// List available examples.
    List {
        /// Whether to list patched models.
        #[arg(long, hide = true)]
        patch: bool,
    },
    /// Provide information about the specified example.
    Info {
        /// The name of the example.
        name: String,
    },
    /// Extract an example model configuration to a new directory.
    Extract {
        /// The name of the example to extract.
        name: String,
        /// The destination folder for the example.
        new_path: Option<PathBuf>,
        /// Whether to overwrite the destination folder if it already exists.
        #[arg(long)]
        overwrite: bool,
        /// Whether the model to extract is a patched model.
        #[arg(long, hide = true)]
        patch: bool,
    },
    /// Run an example.
    Run {
        /// The name of the example to run.
        name: String,
        /// Whether the model to run is a patched model.
        #[arg(long, hide = true)]
        patch: bool,
        /// Other run options
        #[command(flatten)]
        opts: RunOpts,
    },
}

impl ExampleSubcommands {
    /// Execute the supplied example subcommand
    pub fn execute(self) -> Result<()> {
        match self {
            Self::List { patch } => handle_example_list_command(patch),
            Self::Info { name } => handle_example_info_command(&name)?,
            Self::Extract {
                name,
                new_path,
                overwrite,
                patch,
            } => handle_example_extract_command(&name, new_path.as_deref(), overwrite, patch)?,
            Self::Run { name, patch, opts } => {
                handle_example_run_command(&name, patch, &opts, SetLogger::Enabled)?;
            }
        }

        Ok(())
    }
}

/// Handle the `example list` command.
fn handle_example_list_command(patch: bool) {
    if patch {
        for name in get_patch_names() {
            println!("{name}");
        }
    } else {
        for name in get_example_names() {
            println!("{name}");
        }
    }
}

/// Handle the `example info` command.
fn handle_example_info_command(name: &str) -> Result<()> {
    // If we can't load it, it's a bug, hence why we panic
    let info = Example::from_name(name)?
        .get_readme()
        .unwrap_or_else(|_| panic!("Could not load README.txt for '{name}' example"));
    print!("{info}");

    Ok(())
}

/// Handle the `example extract` command
fn handle_example_extract_command(
    name: &str,
    dest: Option<&Path>,
    overwrite: bool,
    patch: bool,
) -> Result<()> {
    extract_example(name, patch, dest.unwrap_or(Path::new(name)), overwrite)
}

/// Check that an example can be extracted to `dest`, deleting any existing folder if `overwrite` is
/// `true`.
fn prepare_destination(dest: &Path, overwrite: bool) -> Result<()> {
    if !dest.exists() {
        return Ok(());
    }

    ensure!(
        overwrite,
        "Destination folder '{}' already exists. \
        Please delete the folder or pass the --overwrite command-line option.",
        dest.display()
    );

    fs::remove_dir_all(dest)
        .with_context(|| format!("Could not delete existing folder '{}'", dest.display()))
}

/// Extract the specified example to a new directory.
///
/// If `patch` is `true`, then the corresponding patched example will be extracted. If `overwrite` is
/// `true`, then `dest` will be deleted first if it already exists.
fn extract_example(name: &str, patch: bool, dest: &Path, overwrite: bool) -> Result<()> {
    if patch {
        let patch_info = get_patches(name)?;
        let (base_example, file_patches, toml_patch) = (
            &patch_info.base_example,
            &patch_info.file_patches,
            &patch_info.toml_patch,
        );
        let example = Example::from_name(base_example)?;

        // First extract the example to a temp dir
        let example_tmp = TempDir::new().context("Failed to create temporary directory")?;
        let example_path = example_tmp.path().join(name);
        example
            .extract(&example_path)
            .context("Could not extract example")?;

        // Patch example and put contents in dest
        prepare_destination(dest, overwrite)?;
        fs::create_dir(dest).context("Could not create output directory")?;
        let mut model_patch =
            ModelPatch::new(example_path).with_file_patches(file_patches.to_owned());
        if let Some(toml_patch) = toml_patch.as_ref() {
            model_patch = model_patch.with_toml_patch(toml_patch);
        }
        model_patch.build(dest).context("Failed to patch example")
    } else {
        // Otherwise it's just a regular example
        let example = Example::from_name(name)?;
        prepare_destination(dest, overwrite)?;
        example.extract(dest)
    }
}

/// Handle the `example run` command.
pub fn handle_example_run_command(
    name: &str,
    patch: bool,
    opts: &RunOpts,
    logger: SetLogger,
) -> Result<()> {
    let temp_dir = TempDir::new().context("Failed to create temporary directory")?;
    let model_path = temp_dir.path().join(name);
    extract_example(name, patch, &model_path, false)?;
    handle_run_command(&model_path, opts, logger)
}
