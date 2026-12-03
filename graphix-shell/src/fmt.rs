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
            // CR claude for claude: [bug/low] Persisting a temp file over the path
            // replaces a file its user made read-only: a rename needs only the
            // directory, so a 0444 file is rewritten where a plain write would be
            // refused. It also cuts every hard link: the other names keep the old text,
            // so 'a link stays a link' holds only for symlinks. Fix: refuse a read-only
            // file as fs::write would, and write in place (or refuse) when the file has
            // more than one link; or rule that the atomic replace wins and say so in
            // the help. probe:
            // design/review-2026-11-16/repro/x-formatter-readonly-hardlink.sh
            // (x-formatter-03)
            // 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q22.4a): refuse read-only
            // files in `graphix fmt` (like `fs::write`), and write in place when the
            // file has hard links (`nlink > 1`).
            if changed && !args.check {
                // the whole file or the old one, and a link stays a link; the
                // temporary is a fresh file of the formatting user's alone
                let file = fs::canonicalize(path)?;
                let dir = file.parent().context("a file has a directory")?;
                let mut tmp = tempfile::NamedTempFile::new_in(dir)?;
                tmp.write_all(formatted.as_bytes())?;
                tmp.as_file().set_permissions(fs::metadata(&file)?.permissions())?;
                tmp.persist(&file)?;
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
mod tests {
    use super::*;
    use clap::Parser;

    #[derive(Parser)]
    struct Wrapper {
        #[command(flatten)]
        fmt: Args,
    }

    #[test]
    fn interface_flag_conflicts_with_files() {
        assert!(Wrapper::try_parse_from(["fmt", "--interface"]).is_ok());
        assert!(Wrapper::try_parse_from(["fmt", "a.gx"]).is_ok());
        assert!(Wrapper::try_parse_from(["fmt", "--interface", "a.gx"]).is_err());
        assert!(
            Wrapper::try_parse_from(["fmt", "--interface", "--stdout", "a.gx"]).is_err()
        );
    }
}
