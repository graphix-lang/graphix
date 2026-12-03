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
    let file = fs::canonicalize(path)?;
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

    fn run_args(files: Vec<PathBuf>) -> Args {
        Args {
            files,
            check: false,
            stdout: false,
            interface: false,
            width: None,
            indent: None,
        }
    }

    #[test]
    fn refuses_readonly_file() {
        let dir = tempfile::tempdir().unwrap();
        let path = dir.path().join("ro.gx");
        let original = "let  x=1;\nx\n";
        fs::write(&path, original).unwrap();
        let mut perms = fs::metadata(&path).unwrap().permissions();
        perms.set_readonly(true);
        fs::set_permissions(&path, perms).unwrap();
        let err = run(run_args(vec![path.clone()])).unwrap_err();
        assert!(err.to_string().contains("could not be formatted"), "{err:#}");
        assert_eq!(fs::read_to_string(&path).unwrap(), original);
        let mut perms = fs::metadata(&path).unwrap().permissions();
        #[cfg(unix)]
        {
            use std::os::unix::fs::PermissionsExt;
            perms.set_mode(0o644);
        }
        #[cfg(not(unix))]
        perms.set_readonly(false);
        let _ = fs::set_permissions(&path, perms);
    }

    #[cfg(unix)]
    #[test]
    fn hard_link_writes_in_place_keeping_inode() {
        use std::os::unix::fs::MetadataExt;
        let dir = tempfile::tempdir().unwrap();
        let a = dir.path().join("a.gx");
        let b = dir.path().join("hard.gx");
        fs::write(&a, "let  x=1;\nx\n").unwrap();
        fs::hard_link(&a, &b).unwrap();
        let ino = fs::metadata(&a).unwrap().ino();
        run(run_args(vec![a.clone()])).unwrap();
        assert_eq!(fs::metadata(&a).unwrap().ino(), ino);
        assert_eq!(fs::metadata(&b).unwrap().ino(), ino);
        assert_eq!(fs::read_to_string(&a).unwrap(), "let x = 1;\nx\n");
        assert_eq!(fs::read_to_string(&b).unwrap(), "let x = 1;\nx\n");
    }

    #[cfg(unix)]
    #[test]
    fn symlink_stays_a_symlink() {
        let dir = tempfile::tempdir().unwrap();
        let target = dir.path().join("target.gx");
        let link = dir.path().join("link.gx");
        fs::write(&target, "let  x=1;\nx\n").unwrap();
        std::os::unix::fs::symlink(&target, &link).unwrap();
        run(run_args(vec![link.clone()])).unwrap();
        assert!(fs::symlink_metadata(&link).unwrap().file_type().is_symlink());
        assert_eq!(fs::read_to_string(&target).unwrap(), "let x = 1;\nx\n");
    }
}
