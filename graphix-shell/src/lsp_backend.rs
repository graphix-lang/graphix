//! LSP backend that owns a graphix runtime with the stdlib loaded
//! and exposes a synchronous interface for the LSP server.

use ahash::AHashMap;
use anyhow::{Context, Result};
use arcstr::ArcStr;
use enumflags2::BitFlags;
use graphix_compiler::rt::{
    CheckFailure, CheckResult, GXConfig, GXEvent, GXHandle, GXRt,
};
use graphix_compiler::{
    CFlag,
    env::Env,
    expr::{BufferOverrides, FilesResolver, Load, ResolverRef},
};
use graphix_lsp::{CheckError, Checked, Connection, LspBackend};
use graphix_package::{SourcePackage, register_packages_with_source};
use parking_lot::Mutex;
use poolshark::global::GPooled;
use std::{path::Path, sync::Arc as StdArc};
use tokio::{
    runtime::{Handle, Runtime},
    sync::mpsc,
    task,
};
use triomphe::Arc;

/// Build a tokio runtime, stand up a graphix runtime with the full
/// stdlib (and any `--package` mounts) loaded, and run the LSP server
/// until it shuts down. The caller has started the log
/// (`main::start_logger`: stderr, warn by default).
pub fn run(source_packages: Vec<SourcePackage>) -> Result<()> {
    let (connection, io_threads) = graphix_lsp::stdio::stdio()?;
    serve_with_packages(connection, source_packages)?;
    io_threads.join()?;
    Ok(())
}

/// [`run`] over any connection; tests drive `Connection::memory()`.
pub fn serve(connection: Connection) -> Result<()> {
    serve_with_packages(connection, Vec::new())
}

/// [`serve`] with additional on-disk `--package` mounts.
pub fn serve_with_packages(
    connection: Connection,
    source_packages: Vec<SourcePackage>,
) -> Result<()> {
    let rt = Runtime::new().context("building tokio runtime")?;
    graphix_lsp::serve(connection, |_| {
        rt.block_on(build_backend(source_packages.clone()))
    })
}

async fn build_backend(
    source_packages: Vec<SourcePackage>,
) -> Result<StdArc<dyn LspBackend>> {
    let mut ctx = GXRt::new_state().context("creating graphix context")?;
    let packages = crate::stdlib_packages();
    let buffer_overrides: BufferOverrides = Arc::new(Mutex::new(AHashMap::default()));
    let reg = register_packages_with_source(
        &mut ctx,
        packages.iter().map(|p| &**p),
        &source_packages,
        Some(buffer_overrides.clone()),
    )
    .context("registering stdlib modules")?;
    // The stdlib and `--package` layers, shared by every per-project check.
    let mut base_resolvers: Vec<ResolverRef> = Vec::new();
    if let Some(src) = reg.source_resolver {
        base_resolvers.push(src);
    }
    base_resolvers.push(reg.vfs);
    let search = graphix_compiler::rt::search_path(
        &Default::default(),
        &mut ctx.libstate,
        Some(&buffer_overrides),
    )?;
    // A check runs CFlag::CheckOnly, which never fuses.
    let flags = BitFlags::from(CFlag::WarnUnhandled);
    // Drain runtime events so the channel never stalls the runtime.
    let (tx, rx) = mpsc::channel(100);
    task::spawn(drain(rx));
    let mut cfg = GXConfig::builder(ctx, tx)
        .flags(BitFlags::from(flags))
        .root(reg.root)
        .resolvers(base_resolvers.clone())
        .lsp_mode(true);
    if let Some(extra_root) = reg.extra_root {
        cfg = cfg.extra_packages((reg.extra_names, extra_root));
    }
    let gx = cfg
        .build()
        .context("building runtime config")?
        .start()
        .await
        .context("loading stdlib")?;
    Ok(StdArc::new(ShellLspBackend {
        gx,
        rt_handle: Handle::current(),
        base_resolvers,
        search,
        buffer_overrides,
        source_packages,
    }))
}

async fn drain(mut rx: mpsc::Receiver<GPooled<Vec<GXEvent>>>) {
    while rx.recv().await.is_some() {}
}

struct ShellLspBackend {
    gx: GXHandle,
    rt_handle: Handle,
    /// The stdlib, in scope for every project, ahead of a file's
    /// directory.
    base_resolvers: Vec<ResolverRef>,
    /// GRAPHIX_MODPATH and the data directory, behind a file's
    /// directory, as the CLI searches.
    search: Vec<ResolverRef>,
    /// Open-buffer overrides, layered into every resolver chain so
    /// unsaved edits are visible to all checks.
    buffer_overrides: BufferOverrides,
    /// On-disk `--package` mounts, so checking a mounted package's own
    /// `mod.gx` sets its package scope even without a `Cargo.toml`.
    source_packages: Vec<SourcePackage>,
}

impl ShellLspBackend {
    /// Resolver chain for checking `file`: the base resolvers plus a
    /// `FilesResolver` rooted at the real file's parent dir (following any
    /// symlink on `file`, as `RootFile::load` does).
    fn resolvers_for(&self, file: &Path) -> Vec<ResolverRef> {
        let mut resolvers = self.base_resolvers.clone();
        let real = std::fs::canonicalize(file).unwrap_or_else(|_| file.to_path_buf());
        if let Some(parent) = real.parent() {
            resolvers.push(FilesResolver::new(
                parent.to_path_buf(),
                Some(self.buffer_overrides.clone()),
            ));
        }
        resolvers.extend(self.search.iter().cloned());
        resolvers
    }
}

impl LspBackend for ShellLspBackend {
    fn env(&self) -> Env {
        self.rt_handle.block_on(self.gx.get_env()).unwrap_or_default()
    }

    fn buffer_overrides(&self) -> BufferOverrides {
        self.buffer_overrides.clone()
    }

    fn typecheck_project(
        &self,
        root: &Path,
        initial_scope: Option<ArcStr>,
    ) -> std::result::Result<Checked, CheckError> {
        let initial_scope =
            SourcePackage::scope_for_root(&self.source_packages, root).or(initial_scope);
        match self.rt_handle.block_on(self.gx.check_with_resolvers_partial(
            Load::File(root.to_path_buf()),
            self.resolvers_for(root),
            initial_scope,
        )) {
            Ok(CheckResult { env, ide }) => Ok(Checked { env, ide }),
            Err(CheckFailure { error, partial }) => Err(CheckError {
                error,
                partial: partial.map(|CheckResult { env, ide }| Checked { env, ide }),
            }),
        }
    }
}
