//! `graphix fmt`: the source formatter's command line.

use anyhow::{Context, Result, bail};
use graphix_compiler::expr::format::{FormatConfig, SourceKind, format_source};
use std::{
    fs,
    io::{self, Read, Write},
    path::{Path, PathBuf},
};

#[derive(clap::Args)]
pub struct Args {
    /// the .gx and .gxi files to format
    pub files: Vec<PathBuf>,
    /// write nothing; list the files that would change and fail if any would
    #[arg(long, conflicts_with = "stdout")]
    pub check: bool,
    /// print the formatted text instead of rewriting the files
    #[arg(long)]
    pub stdout: bool,
    /// stdin is an interface (.gxi)
    #[arg(long, conflicts_with = "files")]
    pub interface: bool,
    /// the line width to fit, over graphixfmt.json's
    #[arg(long)]
    pub width: Option<usize>,
    /// the spaces one level of nesting indents by, over graphixfmt.json's
    #[arg(long)]
    pub indent: Option<usize>,
}

impl Args {
    /// The configuration for a source file in `dir`, under the command
    /// line's overrides.
    fn config(&self, file: &Path) -> Result<FormatConfig> {
        let cfg = FormatConfig::for_file(file)?;
        FormatConfig {
            width: self.width.unwrap_or(cfg.width),
            indent: self.indent.unwrap_or(cfg.indent),
        }
        .checked()
    }
}

fn format_stdin(args: &Args) -> Result<()> {
    let kind = if args.interface { SourceKind::Interface } else { SourceKind::Program };
    let mut text = String::new();
    io::stdin().read_to_string(&mut text).context("reading stdin")?;
    let cfg = args.config(&std::env::current_dir()?.join("stdin.gx"))?;
    let formatted = format_source(kind, &text, &cfg)?;
    if args.check {
        if *formatted != text {
            bail!("stdin is not formatted")
        }
        return Ok(());
    }
    Ok(io::stdout().write_all(formatted.as_bytes())?)
}

fn has_hard_links(meta: &fs::Metadata) -> bool {
    #[cfg(unix)]
    {
        use std::os::unix::fs::MetadataExt;
        meta.nlink() > 1
    }
    #[cfg(not(unix))]
    {
        let _ = meta;
        false
    }
}

/// Write `bytes` to `path`: fail if the target cannot be opened for
/// writing, write in place when it has hard links so every link stays
/// intact, else replace atomically through a sibling temporary file
/// (keeping symlinks intact via canonicalization).
fn write_formatted(path: &Path, bytes: &[u8]) -> Result<()> {
    let file = dunce::canonicalize(path)?;
    let mut existing = fs::OpenOptions::new().write(true).open(&file)?;
    let meta = existing.metadata()?;
    if has_hard_links(&meta) {
        existing.set_len(0)?;
        existing.write_all(bytes)?;
        return Ok(());
    }
    drop(existing);
    let dir = file.parent().context("a file has a directory")?;
    let mut tmp = tempfile::NamedTempFile::new_in(dir)?;
    tmp.write_all(bytes)?;
    tmp.as_file().set_permissions(meta.permissions())?;
    tmp.persist(&file)?;
    Ok(())
}

/// Format stdin to stdout when no file is named, else each file in
/// place. `check` writes nothing and fails if anything would change.
pub fn run(args: Args) -> Result<()> {
    if args.files.is_empty() {
        return format_stdin(&args);
    }
    let mut failed = 0;
    let mut unformatted = 0;
    for path in &args.files {
        let res = (|| -> Result<bool> {
            let text = fs::read_to_string(path)?;
            let cfg = args.config(path)?;
            let formatted = format_source(SourceKind::of_path(path), &text, &cfg)?;
            if args.stdout {
                io::stdout().write_all(formatted.as_bytes())?;
                return Ok(false);
            }
            let changed = *formatted != text;
            if changed && !args.check {
                write_formatted(path, formatted.as_bytes())?;
            }
            Ok(changed)
        })();
        match res {
            Ok(false) => (),
            Ok(true) => {
                unformatted += 1;
                if args.check {
                    println!("{}", path.display())
                }
            }
            Err(e) => {
                failed += 1;
                eprintln!("{}: {e:#}", path.display())
            }
        }
    }
    if failed > 0 {
        bail!("{failed} file(s) could not be formatted")
    }
    if args.check && unformatted > 0 {
        bail!("{unformatted} file(s) are not formatted")
    }
    Ok(())
}

#[cfg(test)]
#[path = "fmt_test.rs"]
mod tests;
