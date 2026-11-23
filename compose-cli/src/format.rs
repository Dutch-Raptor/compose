//! Input discovery and persistence for the formatting command.

use crate::error::CliError;
use std::collections::BTreeSet;
use std::io::{Read, Write};
use std::path::{Path, PathBuf};

#[derive(Debug, clap::Parser)]
pub(crate) struct Args {
    /// Explicit files or directories; otherwise format the current package.
    #[arg(conflicts_with = "stdin")]
    paths: Vec<PathBuf>,
    /// Report files needing formatting without writing them.
    #[arg(long)]
    check: bool,
    /// Override the package's line width for this invocation.
    #[arg(long)]
    max_width: Option<usize>,
    /// Read source from stdin and write formatted source to stdout.
    #[arg(long)]
    stdin: bool,
    /// Select stdin's package configuration without reading or writing this path.
    #[arg(long, requires = "stdin")]
    stdin_filepath: Option<PathBuf>,
}

fn options(
    path: &Path,
    width: Option<usize>,
) -> Result<compose_format::Options, compose_format::Error> {
    let mut options = compose_format::options_for_path(&compose_project::DiskFiles, path)?;
    if let Some(width) = width {
        options.max_width = width;
    }
    Ok(options)
}

pub(crate) fn run(args: Args) -> Result<(), CliError> {
    if args.max_width == Some(0) {
        eprintln!("formatter: --max-width must be positive");
        return Err(CliError::Execution);
    }
    let cwd = std::env::current_dir()?;
    if args.stdin {
        return run_stdin(&args, &cwd);
    }
    let inputs = input_roots(&args, &cwd)?;
    let mut files = BTreeSet::new();
    let mut failed = false;
    for path in inputs {
        if let Err(error) = collect(&path, true, &mut files) {
            eprintln!("{}: {error}", path.display());
            failed = true;
        }
    }
    for path in files {
        match format_file(&path, args.max_width, args.check) {
            Ok(changed) => failed |= args.check && changed,
            Err(error) => {
                eprintln!("{}: {error}", path.display());
                failed = true;
            }
        }
    }
    if failed {
        Err(CliError::Execution)
    } else {
        Ok(())
    }
}

/// Formats stdin using configuration selected by its optional virtual path.
fn run_stdin(args: &Args, cwd: &Path) -> Result<(), CliError> {
    let path = args
        .stdin_filepath
        .as_ref()
        .map_or_else(|| cwd.to_path_buf(), |path| cwd.join(path));
    let mut source = String::new();
    std::io::stdin().read_to_string(&mut source)?;
    let result =
        options(&path, args.max_width).and_then(|options| compose_format::format(&source, options));
    match result {
        Ok(formatted) if args.check && source != formatted => {
            println!(
                "{}",
                args.stdin_filepath
                    .as_ref()
                    .map_or_else(|| "<stdin>".into(), |path| path.display().to_string())
            );
            Err(CliError::Execution)
        }
        Ok(_) if args.check => Ok(()),
        Ok(formatted) => {
            std::io::stdout().write_all(formatted.as_bytes())?;
            Ok(())
        }
        Err(error) => {
            eprintln!("<stdin>: {error}");
            Err(CliError::Execution)
        }
    }
}

/// Resolves explicit inputs or the current package's formatting root.
fn input_roots(args: &Args, cwd: &Path) -> Result<Vec<PathBuf>, CliError> {
    if !args.paths.is_empty() {
        return Ok(args.paths.iter().map(|path| cwd.join(path)).collect());
    }
    let Some(package) = compose_format::package_directory(&compose_project::DiskFiles, cwd) else {
        eprintln!("compose fmt requires a package or explicit source paths");
        return Err(CliError::Execution);
    };
    Ok(vec![package])
}

/// Formats one file and reports whether its contents differed.
fn format_file(
    path: &Path,
    max_width: Option<usize>,
    check: bool,
) -> Result<bool, Box<dyn std::error::Error>> {
    let source = std::fs::read_to_string(path)?;
    let formatted = compose_format::format(&source, options(path, max_width)?)?;
    if source == formatted {
        return Ok(false);
    }
    if check {
        println!("{}", path.display());
    } else {
        std::fs::write(path, formatted)?;
    }
    Ok(true)
}

fn collect(path: &Path, explicit: bool, files: &mut BTreeSet<PathBuf>) -> std::io::Result<()> {
    if path.is_file() {
        if path
            .extension()
            .is_some_and(|extension| extension == "cmps")
        {
            files.insert(path.canonicalize()?);
        } else if explicit {
            return Err(std::io::Error::other("expected a .cmps source file"));
        }
        return Ok(());
    }
    if !path.is_dir() {
        return Err(std::io::Error::other("source path does not exist"));
    }
    if !explicit
        && (path.join("compose.toml").is_file()
            || path.file_name().is_some_and(|name| {
                let name = name.to_string_lossy();
                name.starts_with('.')
                    || matches!(name.as_ref(), "target" | "build" | "dist" | "generated")
            }))
    {
        return Ok(());
    }
    let mut entries: Vec<_> = std::fs::read_dir(path)?.collect::<Result<_, _>>()?;
    entries.sort_by_key(std::fs::DirEntry::path);
    for entry in entries {
        // Directory symlinks and Windows junctions are deliberately not followed.
        let kind = entry.file_type()?;
        if kind.is_symlink() {
            continue;
        }
        #[cfg(windows)]
        {
            use std::os::windows::fs::MetadataExt;
            if entry.metadata()?.file_attributes() & 0x400 != 0 {
                continue;
            }
        }
        collect(&entry.path(), false, files)?;
    }
    Ok(())
}
