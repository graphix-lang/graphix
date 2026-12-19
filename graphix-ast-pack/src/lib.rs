//! Build-time helper for graphix packages. A package's `build.rs` calls
//! [`emit`], which parses every module under `src/graphix/*` and writes
//! `OUT_DIR/graphix_ast.pack`, a blob of `(vfs_path, source, packed_ast)`
//! entries that `defpackage!` embeds and decodes at `register` time.
//! The blob carries the writing graphix-types' version, and a reader of
//! another version refuses it (`serialize`'s header).

use anyhow::{Context, Result};
use arcstr::ArcStr;
use bytes::Bytes;
use graphix_types::expr::{
    Expr, Origin, Sig, Source, declared::declare_vals, parser, serialize,
};
use std::{
    collections::BTreeMap,
    env, fs,
    path::{Component, Path, PathBuf},
};
use triomphe::Arc;
use walkdir::WalkDir;

pub mod sig;

/// The package name as `defpackage!` computes it: the crate name with
/// hyphens as underscores and the `graphix_package_` prefix stripped (a
/// package crate may not rename its lib target, so its crate name is its
/// package name's source).
fn package_name() -> Result<String> {
    let crate_name =
        env::var("CARGO_PKG_NAME").context("CARGO_PKG_NAME not set")?.replace('-', "_");
    Ok(match crate_name.strip_prefix("graphix_package_") {
        Some(name) => name.to_string(),
        None => crate_name,
    })
}

/// The VFS key for a source file: `/{package}/{rel-path-with-extension}`,
/// the path the package's `mod` statements resolve.
fn vfs_path(package: &str, rel: &Path) -> String {
    let mut s = format!("/{package}");
    for c in rel.components() {
        if let Component::Normal(p) = c {
            s.push('/');
            s.push_str(&p.to_string_lossy());
        }
    }
    s
}

/// Parse and pack every `.gx`/`.gxi` under `src/graphix` (except `main.gx`,
/// the standalone user program) into `OUT_DIR/graphix_ast.pack`, and write
/// `OUT_DIR/graphix_sig.rs`, the [`sig`] module `defpackage!` includes.
/// Call from a package `build.rs`.
pub fn emit() -> Result<()> {
    let manifest =
        env::var("CARGO_MANIFEST_DIR").context("CARGO_MANIFEST_DIR not set")?;
    let src_dir = PathBuf::from(&manifest).join("src").join("graphix");
    let out_dir = env::var("OUT_DIR").context("OUT_DIR not set")?;
    let blob_path = PathBuf::from(&out_dir).join("graphix_ast.pack");
    let sig_path = PathBuf::from(&out_dir).join("graphix_sig.rs");
    let package = package_name()?;
    println!("cargo:rerun-if-changed={}", src_dir.display());

    // `register` always `include_bytes!`s a blob, so an empty one is written.
    if !src_dir.exists() {
        fs::write(&blob_path, &serialize::pack_index(&[])?)
            .with_context(|| format!("writing {blob_path:?}"))?;
        fs::write(&sig_path, sig::Sigs::default().write())
            .with_context(|| format!("writing {sig_path:?}"))?;
        return Ok(());
    }

    let mut entries: Vec<(ArcStr, ArcStr, Bytes)> = Vec::new();
    // each module's statements and each interface, by path without extension
    let mut bodies: Vec<(PathBuf, Arc<[Expr]>)> = Vec::new();
    let mut interfaces: BTreeMap<PathBuf, Sig> = BTreeMap::new();
    for entry in WalkDir::new(&src_dir).sort_by_file_name() {
        let entry = entry?;
        let path = entry.path();
        if !entry.file_type().is_file() {
            continue;
        }
        let is_gx = path.extension().is_some_and(|e| e == "gx");
        let is_gxi = path.extension().is_some_and(|e| e == "gxi");
        if !is_gx && !is_gxi {
            continue;
        }
        let rel = path.strip_prefix(&src_dir)?;
        if rel == Path::new("main.gx") {
            continue;
        }
        println!("cargo:rerun-if-changed={}", path.display());
        let source = ArcStr::from(
            fs::read_to_string(path).with_context(|| format!("reading {path:?}"))?,
        );
        let key = vfs_path(&package, rel);
        let ori = Origin::new(
            None,
            Source::Vfs(ArcStr::from(rel.to_string_lossy().as_ref())),
            source.clone(),
        );
        let packed = if is_gx {
            let exprs =
                parser::parse(ori).with_context(|| format!("parsing {path:?}"))?;
            let packed = serialize::pack_module(&exprs)?;
            bodies.push((rel.to_path_buf(), exprs));
            packed
        } else {
            let sig =
                parser::parse_sig(ori).with_context(|| format!("parsing {path:?}"))?;
            let packed = serialize::pack_sig(&sig)?;
            interfaces.insert(rel.with_extension(""), sig);
            packed
        };
        entries.push((ArcStr::from(key), source, packed));
    }

    let blob = serialize::pack_index(&entries)?;
    fs::write(&blob_path, &blob).with_context(|| format!("writing {blob_path:?}"))?;
    let mut traits = sig::Traits::default();
    interfaces.values().for_each(|sig| traits.add_interface(sig));
    bodies.iter().for_each(|(_, exprs)| traits.add(exprs));
    let mut sigs = sig::Sigs::default();
    for (rel, exprs) in &bodies {
        let file = rel.to_string_lossy();
        // a builtin its interface declares is read as the compiler reads it
        let declared = match interfaces.get(&rel.with_extension("")) {
            Some(sig) => declare_vals(
                sig,
                exprs,
                None,
                true,
                |_, _| false,
                |_| false,
                |_, t| Ok(t.clone()),
                |_, _, _, _| (),
            )
            .with_context(|| format!("the builtins {file} binds"))?,
            None => None,
        };
        sigs.add(&file, declared.as_deref().map_or(&exprs[..], |d| &d[..]), &traits)?
    }
    for (rel, sig) in &interfaces {
        sigs.add_interface(&format!("{}.gxi", rel.display()), sig, &traits)?
    }
    fs::write(&sig_path, sigs.write())
        .with_context(|| format!("writing {sig_path:?}"))?;
    Ok(())
}
