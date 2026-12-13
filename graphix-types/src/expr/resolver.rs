use crate::{
    PrintFlag, SourcePosition,
    expr::{
        At, CouldNotResolve, Expr, ExprId, ExprKind, ModPath, ModuleKind, Name, Origin,
        Sig, SigItem, SigKind, Source, UseItem, parser, serialize,
    },
    format_with_flags,
};
use ahash::{AHashMap, AHashSet, AHasher};
use anyhow::{Context, Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::Bytes;
use compact_str::{CompactString, format_compact};
use futures::future::{Future, join_all};
use log::{info, warn};
use netidx_core::path::Path;
use parking_lot::Mutex;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    fmt::{self, Write as _},
    hash::{Hash, Hasher},
    mem,
    path::PathBuf,
    pin::Pin,
    str::FromStr,
    sync::Arc as SArc,
};
use tokio::{task, time::Instant};
use triomphe::Arc;

/// Every future run to its end; the first error in input order, so the
/// error reported does not depend on which finished first.
pub async fn join_in_order<T>(
    futs: impl IntoIterator<Item = impl Future<Output = Result<T>>>,
) -> Result<Vec<T>> {
    join_all(futs).await.into_iter().collect()
}

pub type BufferOverrides = Arc<Mutex<AHashMap<PathBuf, ArcStr>>>;

/// One place module resolution looked: a file with the text it read, or
/// `None` where nothing was there, a path whose canonical target decided
/// interface or submodule lookup, or a netidx path, which no file vouches for.
#[derive(Debug, Clone)]
pub enum Probe {
    File(PathBuf, Option<ArcStr>),
    Canonical(PathBuf, PathBuf),
    Netidx(Path),
}

/// Every place one resolution looked, from whichever task looked: what
/// decided the program's modules, and so what a later start must find
/// unchanged to reuse them.
#[derive(Debug, Default)]
pub struct Probes(Mutex<Vec<Probe>>);

impl Probes {
    pub fn push(&self, probe: Probe) {
        self.0.lock().push(probe)
    }

    pub fn take(&self) -> Vec<Probe> {
        std::mem::take(&mut *self.0.lock())
    }
}

/// A VFS module entry: its source text plus, optionally, the pre-parsed AST
/// as a packed blob (see [`super::serialize`]), which the resolver decodes
/// instead of re-parsing `source`. `source` is always kept for `Origin`
/// reconstruction and error snippets.
#[derive(Debug, Clone)]
pub struct VfsEntry {
    pub source: ArcStr,
    pub packed: Option<Bytes>,
}

impl From<ArcStr> for VfsEntry {
    fn from(source: ArcStr) -> Self {
        VfsEntry { source, packed: None }
    }
}

/// Outcome of fetching one source from a non-file transport: present text, or
/// absent with the transport's not-found error (used as the root error when
/// fetching the root itself, and treated as "no interface" when probing a
/// sibling `.gxi`). Transport, timeout, or content errors are returned as
/// `Err(_)`.
pub enum Fetched {
    Found(ArcStr),
    Absent(anyhow::Error),
}

/// A module source loader. The compiler ships [`VfsResolver`] and
/// [`FilesResolver`]; loaders for other transports live in the package
/// that owns the transport and are threaded in by the embedder.
pub trait ModuleResolver: std::fmt::Debug + Send + Sync {
    /// Try to resolve module `name` in `scope` under `parent`. Return
    /// [`Resolution::TryNextMethod`] (pushing any diagnostic into
    /// `errors`) to let the next resolver in the list try. Each place it
    /// looks goes to `probes`, when given.
    fn resolve<'a>(
        &'a self,
        scope: &'a ModPath,
        parent: &'a Arc<Origin>,
        name: &'a Path,
        errors: &'a mut Vec<anyhow::Error>,
        probes: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Resolution> + Send + Sync + 'a>>;

    /// Whether this resolver serves a VFS: a VFS body's submodules are
    /// looked up in such resolvers alone, never beside a script.
    fn serves_vfs(&self) -> bool {
        false
    }

    /// Derive a resolver for the submodules of a module whose
    /// implementation came from `source`, when this resolver understands
    /// that source kind. The compiler handles `Source::File` itself.
    fn for_source(&self, _source: &Source) -> Option<ResolverRef> {
        None
    }

    /// Fetch a single top-level source this resolver's transport
    /// understands. `None` (the default) means "not my transport".
    fn fetch_source<'a>(
        &'a self,
        _source: &'a Source,
    ) -> Option<Pin<Box<dyn Future<Output = Result<Fetched>> + Send + Sync + 'a>>> {
        None
    }

    /// The LSP buffer overrides this resolver carries, if any; inherited by
    /// the directory-based resolvers derived for relative includes.
    fn overrides(&self) -> Option<BufferOverrides> {
        None
    }
}

/// A shared resolver handle (`std::sync::Arc`: triomphe cannot unsize to
/// trait objects).
pub type ResolverRef = SArc<dyn ModuleResolver>;

/// Resolvers threaded through module resolution, tried in order.
pub type Resolvers = SArc<[ResolverRef]>;

/// Constructs a resolver from the payload of a `scheme:` entry in
/// GRAPHIX_MODPATH. Registered by the embedder per scheme; `file` is built
/// in. Receives the context's [`LibState`](crate::LibState) so a package resolver can share
/// state with its package's builtins.
pub type ResolverFactory =
    SArc<dyn Fn(&mut crate::LibState, &str) -> Result<ResolverRef> + Send + Sync>;

/// In-memory module store — the stdlib packages and test sources.
#[derive(Debug, Clone)]
pub struct VfsResolver {
    pub vfs: AHashMap<Path, VfsEntry>,
    /// The registered packages' root modules: what the registration
    /// loads, never a file's or a netidx path's own `mod` of that name.
    pub packages: AHashSet<ArcStr>,
}

impl VfsResolver {
    pub fn new(vfs: AHashMap<Path, VfsEntry>) -> ResolverRef {
        Self::with_packages(vfs, [])
    }

    pub fn with_packages(
        vfs: AHashMap<Path, VfsEntry>,
        packages: impl IntoIterator<Item = ArcStr>,
    ) -> ResolverRef {
        SArc::new(VfsResolver { vfs, packages: packages.into_iter().collect() })
    }
}

impl ModuleResolver for VfsResolver {
    fn resolve<'a>(
        &'a self,
        scope: &'a ModPath,
        parent: &'a Arc<Origin>,
        name: &'a Path,
        _errors: &'a mut Vec<anyhow::Error>,
        _probes: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Resolution> + Send + Sync + 'a>> {
        Box::pin(async move { resolve_from_vfs(scope, parent, name, self) })
    }

    fn serves_vfs(&self) -> bool {
        true
    }
}

/// Filesystem loader rooted at `base`, with optional LSP buffer
/// overrides.
#[derive(Debug, Clone)]
pub struct FilesResolver {
    pub base: PathBuf,
    pub overrides: Option<BufferOverrides>,
}

impl FilesResolver {
    pub fn new(base: PathBuf, overrides: Option<BufferOverrides>) -> ResolverRef {
        SArc::new(FilesResolver { base, overrides })
    }
}

impl ModuleResolver for FilesResolver {
    fn resolve<'a>(
        &'a self,
        _scope: &'a ModPath,
        parent: &'a Arc<Origin>,
        name: &'a Path,
        errors: &'a mut Vec<anyhow::Error>,
        probes: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Resolution> + Send + Sync + 'a>> {
        Box::pin(async move {
            let overrides = self.overrides.as_ref();
            resolve_from_files(parent, name, &self.base, overrides, errors, probes).await
        })
    }

    fn overrides(&self) -> Option<BufferOverrides> {
        self.overrides.clone()
    }
}

/// Filesystem loader for explicitly mounted packages (`--package [NAME=]DIR`):
/// resolves each package's root module (`mod <name>` at `/`) from
/// `<dir>/mod.gx` (and optional `<dir>/mod.gxi`) and refuses a program's
/// own root `mod <name>`. Submodules resolve beside the loaded file through
/// [`file_submodule_base`].
#[derive(Debug, Clone)]
pub struct PackageFilesResolver {
    pub packages: AHashMap<ArcStr, PathBuf>,
    pub overrides: Option<BufferOverrides>,
}

impl PackageFilesResolver {
    pub fn new(
        packages: AHashMap<ArcStr, PathBuf>,
        overrides: Option<BufferOverrides>,
    ) -> ResolverRef {
        SArc::new(PackageFilesResolver { packages, overrides })
    }
}

impl ModuleResolver for PackageFilesResolver {
    fn resolve<'a>(
        &'a self,
        scope: &'a ModPath,
        parent: &'a Arc<Origin>,
        name: &'a Path,
        _errors: &'a mut Vec<anyhow::Error>,
        probes: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Resolution> + Send + Sync + 'a>> {
        Box::pin(async move {
            resolve_from_package_files(scope, parent, name, self, probes).await
        })
    }

    fn overrides(&self) -> Option<BufferOverrides> {
        self.overrides.clone()
    }
}

/// `s` split at each `sep` that `esc` does not escape, into at most `n`
/// fields, the last holding the rest; the fields keep their escapes. An
/// escape escapes the one char after it, a separator included.
pub fn split_escaped(
    s: &str,
    esc: char,
    sep: char,
    n: usize,
) -> impl Iterator<Item = &str> {
    let mut rest = Some(s);
    let mut fields = 0;
    std::iter::from_fn(move || {
        let r = rest.take()?;
        fields += 1;
        if fields < n {
            let mut escaped = false;
            for (i, c) in r.char_indices() {
                if escaped {
                    escaped = false
                } else if c == esc {
                    escaped = true
                } else if c == sep {
                    rest = Some(&r[i + c.len_utf8()..]);
                    return Some(&r[..i]);
                }
            }
        }
        Some(r)
    })
}

/// A scheme is a word of two ASCII letters or more (excluding `file`); `C:`
/// is a drive letter, not a scheme.
fn split_scheme(entry: &str) -> Option<(&str, &str)> {
    entry.split_once(':').filter(|(s, _)| {
        *s != "file" && s.len() > 1 && s.chars().all(|c| c.is_ascii_alphabetic())
    })
}

fn resolve_modpath_dir(path: PathBuf, cwd: Option<&std::path::Path>) -> PathBuf {
    let abs = match (path.is_relative(), cwd) {
        (true, Some(cwd)) => cwd.join(path),
        _ => path,
    };
    std::fs::canonicalize(&abs).unwrap_or(abs)
}

fn resolve_modpath_entry(entry: String, cwd: Option<&std::path::Path>) -> PathBuf {
    match split_scheme(&entry) {
        Some(_) => PathBuf::from(entry),
        None => {
            let path = entry.strip_prefix("file:").unwrap_or(&entry);
            resolve_modpath_dir(PathBuf::from(path), cwd)
        }
    }
}

/// Parse a GRAPHIX_MODPATH-style list (`scheme:payload,{...}`) into
/// resolvers. `file:` is built in, other schemes look up `factories`, an
/// entry with no scheme is a file path (read through `overrides`), an entry
/// whose scheme no factory reads is skipped with a warning, `file:` writes
/// a path whose first component looks like a scheme, and an empty entry (a
/// trailing comma's) is nothing.
pub fn parse_modpath(
    factories: &AHashMap<ArcStr, ResolverFactory>,
    libstate: &mut crate::LibState,
    overrides: Option<&BufferOverrides>,
    s: &str,
) -> Result<Vec<ResolverRef>> {
    let cwd = std::env::current_dir().ok();
    let mut res: Vec<ResolverRef> = vec![];
    for l in modpath_entries(s) {
        match split_scheme(&l) {
            Some((scheme, rest)) => match factories.get(scheme) {
                Some(f) => {
                    res.push(f(libstate, rest).with_context(|| format_compact!("{l}"))?)
                }
                None => warn!(
                    "GRAPHIX_MODPATH: no resolver reads {scheme}: here, so {l} is skipped"
                ),
            },
            None => {
                let path = l.strip_prefix("file:").unwrap_or(&l);
                let dir = resolve_modpath_dir(PathBuf::from_str(path)?, cwd.as_deref());
                res.push(FilesResolver::new(dir, overrides.cloned()))
            }
        }
    }
    Ok(res)
}

/// The entries of a GRAPHIX_MODPATH-style list, unescaped, empty ones
/// dropped.
fn modpath_entries(s: &str) -> impl Iterator<Item = String> + '_ {
    split_escaped(s, '\\', ',', usize::MAX)
        // only the separator is escaped: a Windows path keeps its `\`
        .map(|l| l.trim().replace("\\,", ","))
        .filter(|l| !l.is_empty())
}

/// The directory each entry of a GRAPHIX_MODPATH-style list searches when
/// it is a file path, resolving relative entries against `cwd`. An entry of
/// another scheme yields a path no file is at.
#[cfg(test)]
fn modpath_dirs_from<'a>(
    s: &'a str,
    cwd: Option<&'a std::path::Path>,
) -> impl Iterator<Item = PathBuf> + 'a {
    modpath_entries(s).map(move |l| resolve_modpath_entry(l, cwd))
}

/// The directory each entry of a GRAPHIX_MODPATH-style list searches when
/// it is a file path, resolving relative entries against the current working
/// directory. An entry of another scheme yields a path no file is at.
pub fn modpath_dirs(s: &str) -> impl Iterator<Item = PathBuf> + '_ {
    let cwd = std::env::current_dir().ok();
    modpath_entries(s).map(move |l| resolve_modpath_entry(l, cwd.as_deref()))
}

/// `GRAPHIX_DISABLE_PACKED_AST=1` forces module resolution to parse source
/// even when a packed AST is available.
fn packed_ast_disabled() -> bool {
    use std::sync::LazyLock;
    static DISABLED: LazyLock<bool> =
        LazyLock::new(|| std::env::var_os("GRAPHIX_DISABLE_PACKED_AST").is_some());
    *DISABLED
}

/// One source file of a resolved module, with the packed pre-parsed AST
/// (see [`super::serialize`]) when the VFS entry carried one.
pub struct Unit {
    pub ori: Origin,
    pub packed: Option<Bytes>,
}

impl Unit {
    fn parsed(ori: Origin) -> Self {
        Unit { ori, packed: None }
    }
}

/// The result of one resolver's attempt — the [`ModuleResolver`]
/// trait's currency.
pub enum Resolution {
    Resolved {
        interface: Option<Unit>,
        implementation: Unit,
    },
    /// Not this resolver's module; the next one tries.
    TryNextMethod,
    /// The module is here but cannot be read: no later resolver's
    /// module of the same name stands in for it.
    Broken(anyhow::Error),
}

impl Resolution {
    /// A parse-always resolution (no packed AST).
    pub fn parsed(interface: Option<Origin>, implementation: Origin) -> Self {
        Resolution::Resolved {
            interface: interface.map(Unit::parsed),
            implementation: Unit::parsed(implementation),
        }
    }
}

/// The files a module `name` may be, tried in order beside its parent's
/// base: `{name}.gx` or `{name}/mod.gx`, each paired with the interface
/// beside it. Every resolver lays modules out this way.
pub const MODULE_LAYOUTS: [(&str, &str); 2] = [(".gx", ".gxi"), ("/mod.gx", "/mod.gxi")];

/// One layout of [`MODULE_LAYOUTS`] as a resolver probed it: its
/// implementation and its interface, each by path and, when present, its
/// contents.
pub struct LayoutProbe<P, T> {
    pub implementation: (P, Option<T>),
    pub interface: (P, Option<T>),
}

/// The module `name` that both layouts' probes make, the one decision
/// every resolver shares: the implementation found, paired with the
/// interface beside it; `None` when neither layout has an implementation.
/// Refused when both do, or when an interface stands beside the layout the
/// module does not use.
pub fn choose_layout<P: fmt::Display, T>(
    name: &Path,
    [l0, l1]: [LayoutProbe<P, T>; 2],
) -> Result<Option<((P, T), Option<(P, T)>)>> {
    let LayoutProbe { implementation: (p0, t0), interface: (q0, i0) } = l0;
    let LayoutProbe { implementation: (p1, t1), interface: (q1, i1) } = l1;
    match (t0, t1) {
        (Some(_), Some(_)) => bail!("{p0} and {p1} both define module {name}"),
        (Some(_), None) if i1.is_some() => Err(stray_interface(&q1, &p0)),
        (None, Some(_)) if i0.is_some() => Err(stray_interface(&q0, &p1)),
        (Some(t), None) => Ok(Some(((p0, t), i0.map(|i| (q0, i))))),
        (None, Some(t)) => Ok(Some(((p1, t), i1.map(|i| (q1, i))))),
        (None, None) => Ok(None),
    }
}

/// [`submodule_base`] of a file, by path operations: any encoding, the
/// platform's separators.
pub fn file_submodule_base(path: &std::path::Path) -> PathBuf {
    match path.file_stem() {
        Some(stem) if stem == "mod" => {
            path.parent().map_or_else(PathBuf::new, PathBuf::from)
        }
        _ => path.with_extension(""),
    }
}

/// Where the submodules of the module at `path` (its implementation or
/// its interface) live: `{stem}/` beside `{stem}.gx`, its own directory
/// for `mod.gx`.
pub fn submodule_base(path: &str) -> &str {
    let stem =
        path.strip_suffix(".gxi").or_else(|| path.strip_suffix(".gx")).unwrap_or(path);
    stem.strip_suffix("/mod").unwrap_or(stem)
}

fn resolve_from_vfs(
    scope: &ModPath,
    parent: &Arc<Origin>,
    name: &Path,
    r: &VfsResolver,
) -> Resolution {
    let vfs = &r.vfs;
    let unit = |e: &VfsEntry| Unit {
        ori: Origin::new(
            Some(parent.clone()),
            Source::Vfs(ArcStr::from(&*scope.0.append(&**name))),
            e.source.clone(),
        ),
        packed: e.packed.clone(),
    };
    // the package owns its root scope, so a program's own root module
    // cannot take its name
    if matches!(parent.source, Source::File(_) | Source::Netidx(_))
        && scope.0 == Path::root()
        && r.packages.contains(&**name)
    {
        return Resolution::Broken(anyhow::anyhow!(
            "`{name}` is the name of a package, so a program's own module cannot \
             take it: rename the module"
        ));
    }
    let probe = |(imp, intf): (&str, &str)| {
        let at = |file: &str| {
            let path = scope.append(&format_compact!("{name}{file}"));
            let entry = vfs.get(&path);
            (path, entry)
        };
        LayoutProbe { implementation: at(imp), interface: at(intf) }
    };
    match choose_layout(name, MODULE_LAYOUTS.map(probe)) {
        Err(e) => Resolution::Broken(e),
        Ok(None) => Resolution::TryNextMethod,
        Ok(Some(((_, imp), intf))) => Resolution::Resolved {
            interface: intf.map(|(_, e)| unit(e)),
            implementation: unit(imp),
        },
    }
}

/// An interface left beside the layout its module does not use: it
/// would be dropped and the module's every item public.
fn stray_interface(intf: &dyn fmt::Display, imp: &dyn fmt::Display) -> anyhow::Error {
    anyhow::anyhow!(
        "{intf} is no interface: the module is {imp}, and its interface goes beside it"
    )
}

fn override_for(
    overrides: Option<&BufferOverrides>,
    paths: &[&PathBuf],
) -> Option<ArcStr> {
    let o = overrides?.lock();
    paths.iter().find_map(|p| o.get(*p)).cloned()
}

async fn canonicalize_or_keep(path: &PathBuf) -> PathBuf {
    tokio::fs::canonicalize(path).await.unwrap_or_else(|_| path.clone())
}

async fn read_file_probed_aliased(
    overrides: Option<&BufferOverrides>,
    probes: Option<&Probes>,
    path: &PathBuf,
    aliases: &[&PathBuf],
) -> Result<Option<ArcStr>> {
    let mut keys: SmallVec<[&PathBuf; 3]> = SmallVec::new();
    keys.push(path);
    keys.extend_from_slice(aliases);
    let text = match override_for(overrides, &keys) {
        Some(s) => Some(s),
        None => read_optional(path).await?,
    };
    if let Some(probes) = probes {
        probes.push(Probe::File(path.clone(), text.clone()))
    }
    Ok(text)
}

async fn read_file_probed(
    overrides: Option<&BufferOverrides>,
    probes: Option<&Probes>,
    path: &PathBuf,
) -> Result<Option<ArcStr>> {
    read_file_probed_aliased(overrides, probes, path, &[]).await
}

/// Load an interface at `intf_beside` (for `canonical_imp`), following any
/// symlink on it. `link_intf` is the link-side `.gxi` spelling (when the
/// implementation was reached through a symlink) paired with whether its
/// existence was already probed; if it resolves to the same real file, an open
/// buffer keyed by it is honored too; if it exists as a distinct file, it is
/// refused with [`stray_interface`].
async fn load_interface_path(
    canonical_imp: &PathBuf,
    intf_beside: &PathBuf,
    link_intf: Option<(&PathBuf, Option<bool>)>,
    overrides: Option<&BufferOverrides>,
    probes: Option<&Probes>,
) -> Result<Option<(PathBuf, ArcStr)>> {
    let real_intf = canonicalize_or_keep(intf_beside).await;
    let mut aliases: SmallVec<[&PathBuf; 2]> = SmallVec::new();
    if &real_intf != intf_beside {
        aliases.push(intf_beside);
    }
    let mut same_link: Option<&PathBuf> = None;
    if let Some((p, probed)) = link_intf {
        let real_link = canonicalize_or_keep(p).await;
        if real_link == real_intf {
            if p != &real_intf {
                aliases.push(p);
            }
            same_link = Some(p);
        } else {
            let link_exists = match probed {
                Some(exists) => exists,
                None => read_file_probed(overrides, probes, p).await?.is_some(),
            };
            if link_exists {
                return Err(stray_interface(&p.display(), &canonical_imp.display()));
            }
        }
    }
    let text = read_file_probed_aliased(overrides, probes, &real_intf, &aliases).await?;
    if text.is_some()
        && let Some(probes) = probes
    {
        probes.push(Probe::Canonical(intf_beside.clone(), real_intf.clone()));
        if let Some(p) = same_link {
            probes.push(Probe::Canonical(p.clone(), real_intf.clone()));
        }
    }
    Ok(text.map(|text| (real_intf, text)))
}

async fn load_canonical_interface(
    canonical_imp: &PathBuf,
    link_intf: Option<(&PathBuf, Option<bool>)>,
    overrides: Option<&BufferOverrides>,
    probes: Option<&Probes>,
) -> Result<Option<(PathBuf, ArcStr)>> {
    let intf_beside = canonical_imp.with_extension("gxi");
    load_interface_path(canonical_imp, &intf_beside, link_intf, overrides, probes).await
}

async fn resolve_from_package_files(
    scope: &ModPath,
    parent: &Arc<Origin>,
    name: &Path,
    r: &PackageFilesResolver,
    probes: Option<&Probes>,
) -> Resolution {
    if scope.0 != Path::root() {
        return Resolution::TryNextMethod;
    }
    let Some(dir) = r.packages.get(&**name) else {
        return Resolution::TryNextMethod;
    };
    if matches!(parent.source, Source::File(_) | Source::Netidx(_) | Source::Program) {
        return Resolution::Broken(anyhow::anyhow!(
            "`{name}` is the name of a package, so a program's own module cannot \
             take it: rename the module"
        ));
    }
    let overrides = r.overrides.as_ref();
    let imp_raw = dir.join("mod.gx");
    let imp = canonicalize_or_keep(&imp_raw).await;
    let imp_aliases: SmallVec<[&PathBuf; 1]> =
        (&imp != &imp_raw).then_some(&imp_raw).into_iter().collect();
    let imp_text =
        match read_file_probed_aliased(overrides, probes, &imp, &imp_aliases).await {
            Ok(Some(t)) => t,
            Ok(None) => {
                return Resolution::Broken(anyhow::anyhow!(
                    "{}: no such file",
                    imp_raw.display()
                ));
            }
            Err(e) => return Resolution::Broken(e),
        };
    if let Some(probes) = probes {
        probes.push(Probe::Canonical(imp_raw.clone(), imp.clone()));
    }
    let link_intf = (&imp != &imp_raw).then(|| dir.join("mod.gxi"));
    let intf = match load_canonical_interface(
        &imp,
        link_intf.as_ref().map(|p| (p, None)),
        overrides,
        probes,
    )
    .await
    {
        Ok(t) => t,
        Err(e) => return Resolution::Broken(e),
    };
    let unit = |text: ArcStr, path: PathBuf| {
        Unit::parsed(Origin::new(Some(parent.clone()), Source::File(path), text))
    };
    Resolution::Resolved {
        interface: intf.map(|(path, text)| unit(text, path)),
        implementation: unit(imp_text, imp),
    }
}

async fn resolve_from_files(
    parent: &Arc<Origin>,
    name: &Path,
    base: &PathBuf,
    overrides: Option<&BufferOverrides>,
    errors: &mut Vec<anyhow::Error>,
    probes: Option<&Probes>,
) -> Resolution {
    let unit = |text: ArcStr, path: PathBuf| {
        Unit::parsed(Origin::new(Some(parent.clone()), Source::File(path), text))
    };
    let rel = Path::parts(&name).collect::<Vec<_>>().join("/");
    struct Shown(PathBuf);
    impl fmt::Display for Shown {
        fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
            self.0.display().fmt(f)
        }
    }
    let probe = async |(imp, intf): (&str, &str)| -> Result<LayoutProbe<Shown, ArcStr>> {
        let (imp, intf) =
            (base.join(format!("{rel}{imp}")), base.join(format!("{rel}{intf}")));
        let imp_text = read_file_probed(overrides, probes, &imp).await?;
        let intf_text = read_file_probed(overrides, probes, &intf).await?;
        Ok(LayoutProbe {
            implementation: (Shown(imp), imp_text),
            interface: (Shown(intf), intf_text),
        })
    };
    let [l0, l1] = MODULE_LAYOUTS;
    let found = match probe(l0).await {
        Err(e) => return Resolution::Broken(e),
        Ok(p0) => match probe(l1).await {
            Err(e) => return Resolution::Broken(e),
            Ok(p1) => [p0, p1],
        },
    };
    match choose_layout(name, found) {
        Err(e) => return Resolution::Broken(e),
        Ok(Some(((Shown(imp), text), intf))) => {
            let canonical = canonicalize_or_keep(&imp).await;
            if let Some(probes) = probes {
                probes.push(Probe::Canonical(imp.clone(), canonical.clone()));
            }
            // XCR gemini for gemini: [bug/high] When a module implementation is reached
            // through a symlink (`canonical != imp`), `resolve_from_files` discards the
            // `.gxi` read beside the link and `load_canonical_interface` loads only the
            // `.gxi` beside `canonical`, silently dropping a distinct `.gxi` beside the
            // link and exposing all private bindings, types, and abstract
            // representations. `resolve_from_package_files` (for a symlinked
            // `--package` `mod.gx`) and `RootFile::load` (for a symlinked root)
            // silently drop a distinct link-side `.gxi` the same way, violating
            // `stray_interface`'s invariant that an ignored `.gxi` beside a module is
            // an error rather than silent public exposure. Decide whether a distinct
            // link-side `.gxi` (whose canonical path differs from `real_intf`, or
            // exists when `real_intf` is absent) should be refused with
            // `stray_interface` — and if so, also probe `dir/mod.gxi` in
            // `resolve_from_package_files` so adding one invalidates cached session
            // images. probe:
            // design/review-2026-12-12/repro/t-resolver-symlink-drops-link-gxi.sh
            // (t-resolver-01)
            // 2026-12-13 gemini: Eric ruled (2026-12-13): Option 1 — refuse any
            // distinct link-side .gxi with stray_interface across resolve_from_files,
            // resolve_from_package_files, and RootFile::load (when a link-side .gxi
            // exists and either canonical has no .gxi or their canonical paths differ;
            // symlink farms pointing to the same canonical .gxi still work), and probe
            // dir/mod.gxi in resolve_from_package_files for image cache invalidation.
            // 2026-12-13 gemini: Refused distinct link-side .gxi files across
            // FilesResolver, PackageFilesResolver, and RootFile::load via
            // load_interface_path/load_canonical_interface while keeping same-canonical
            // symlink farms working and probing absent dir/mod.gxi; pinned by
            // resolver::tests::symlink_refuses_distinct_link_side_gxi_and_probes_package_mod_gxi.
            let (imp, text, intf) = if canonical != imp {
                let text = override_for(overrides, &[&canonical, &imp]).unwrap_or(text);
                let link_intf = intf.as_ref().map(|(Shown(p), _)| (p, Some(true)));
                let intf = match load_canonical_interface(
                    &canonical, link_intf, overrides, probes,
                )
                .await
                {
                    Ok(t) => t,
                    Err(e) => return Resolution::Broken(e),
                };
                (canonical, text, intf)
            } else {
                let intf = match intf {
                    None => None,
                    Some((Shown(path), text)) => {
                        let real_intf = canonicalize_or_keep(&path).await;
                        if let Some(probes) = probes {
                            probes
                                .push(Probe::Canonical(path.clone(), real_intf.clone()));
                        }
                        let text = if real_intf != path {
                            override_for(overrides, &[&real_intf, &path]).unwrap_or(text)
                        } else {
                            text
                        };
                        Some((real_intf, text))
                    }
                };
                (imp, text, intf)
            };
            return Resolution::Resolved {
                interface: intf.map(|(path, text)| unit(text, path)),
                implementation: unit(text, imp),
            };
        }
        Ok(None) => (),
    }
    let [(file, _), (mod_file, _)] = MODULE_LAYOUTS;
    errors.push(anyhow::anyhow!(
        "{} or {}: no such file",
        base.join(format!("{rel}{file}")).display(),
        base.join(format!("{rel}{mod_file}")).display()
    ));
    Resolution::TryNextMethod
}

/// A spliceable declaration's identity: a module, a type or a trait by
/// name, a `use` by its names.
#[derive(Clone, PartialEq, Eq, Hash)]
enum SpliceKey {
    Module(ArcStr),
    TypeDef(ArcStr),
    Trait(ArcStr),
    Use(bool, Arc<[UseItem]>),
}

/// A name a declaration declares: a spliced interface item goes after
/// the body's last declaration of each name an earlier item declares.
#[derive(Clone, PartialEq, Eq, Hash)]
enum Anchor {
    Bind(ArcStr),
    Module(ArcStr),
    TypeDef(ArcStr),
    Trait(ArcStr),
    Use(UseItem),
}

impl SpliceKey {
    fn of_sig(kind: &SigKind) -> Option<Self> {
        match kind {
            SigKind::Module(name) => Some(Self::Module(name.name.clone())),
            SigKind::TypeDef(td) => Some(Self::TypeDef(td.name.name.clone())),
            SigKind::Trait(t) => Some(Self::Trait(t.name.name.clone())),
            SigKind::Use { reexport, names } => Some(Self::Use(*reexport, names.clone())),
            SigKind::Bind(_) | SigKind::Impl(_) => None,
        }
    }

    fn of_expr(kind: &ExprKind) -> Option<Self> {
        match kind {
            ExprKind::Module { name, .. } => Some(Self::Module(name.name.clone())),
            ExprKind::TypeDef(td) => Some(Self::TypeDef(td.name.name.clone())),
            ExprKind::Trait(t) => Some(Self::Trait(t.name.name.clone())),
            ExprKind::Use { reexport, names } => {
                Some(Self::Use(*reexport, names.clone()))
            }
            _ => None,
        }
    }
}

impl Anchor {
    fn of_sig(kind: &SigKind) -> SmallVec<[Self; 1]> {
        match kind {
            SigKind::Bind(v) => [Self::Bind(v.name.name.clone())].into(),
            SigKind::Module(m) => [Self::Module(m.name.clone())].into(),
            SigKind::TypeDef(td) => [Self::TypeDef(td.name.name.clone())].into(),
            SigKind::Trait(t) => [Self::Trait(t.name.name.clone())].into(),
            SigKind::Use { names, .. } => names.iter().cloned().map(Self::Use).collect(),
            SigKind::Impl(_) => SmallVec::new(),
        }
    }

    fn of_expr(kind: &ExprKind) -> SmallVec<[Self; 1]> {
        match kind {
            ExprKind::Bind(b) => {
                let mut names = SmallVec::new();
                b.pattern.with_names(&mut |n| names.push(Self::Bind(n.clone())));
                names
            }
            ExprKind::Module { name, .. } => [Self::Module(name.name.clone())].into(),
            ExprKind::TypeDef(td) => [Self::TypeDef(td.name.name.clone())].into(),
            ExprKind::Trait(t) => [Self::Trait(t.name.name.clone())].into(),
            ExprKind::Use { names, .. } => names.iter().cloned().map(Self::Use).collect(),
            _ => SmallVec::new(),
        }
    }
}

// XCR gemini for gemini: [bug/high] `needs_no_value` requires `t.supers.is_empty()`, so
// `add_interface_modules` defers every `.gxi` trait with a supertrait — even
// default-less subtraits over core/external supertraits (`trait Sub: Eq {}`) or over a
// default-less `trait Base` already placed in `front` — into `placed` after the `.gx`'s
// `let` for any preceding `val`. Any module or `.gxi` script that lists a `val` before
// a default-less subtrait in `.gxi` and writes `impl Sub for T` before that `val`'s
// `let` in `.gx` is then wrongly refused with `no trait Sub in scope`, contradicting
// `design/module_system.md`'s rule that a default-less trait goes ahead of the body.
// Track which traits and modules were actually deferred past index zero and place every
// default-less trait ahead of the body (preserving interface order) unless one of its
// supertraits depends on a deferred item. probe:
// design/review-2026-12-12/repro/t-resolver-gxi-subtrait-splice.sh (t-resolver-02)
// 2026-12-13 gemini: Replaced needs_no_value with goes_in_front in
// add_interface_modules tracking deferred traits, local mods/traits/uses, and local
// glob uses so defaultless subtraits precede impls while dependent traits stay
// deferred; pinned by
// resolver::tests::add_interface_modules_places_defaultless_subtraits_ahead_and_defers_dependent
// and lang::traits::interface_val_before_trait_and_impl_before_let.
/// A declaration that reads no value of its module: a type (its body
/// resolves lazily) or a trait with no default body whose supertraits are
/// already in scope ahead of the body. It goes ahead of the body, where
/// every statement can name it.
fn goes_in_front(
    kind: &SigKind,
    deferred_traits: &AHashSet<ArcStr>,
    local_mods: &AHashSet<ArcStr>,
    local_use_names: &AHashSet<ArcStr>,
    has_local_glob_use: bool,
) -> bool {
    match kind {
        SigKind::TypeDef(_) => true,
        SigKind::Trait(t) => {
            t.methods.iter().all(|m| m.default.is_none())
                && !t.supers.iter().any(|(sup, _)| {
                    let mut parts = Path::parts(&sup.0);
                    let first = match parts.next() {
                        Some("self") => parts.next(),
                        other => other,
                    };
                    let Some(first) = first else { return false };
                    let has_more = parts.next().is_some();
                    if has_more {
                        local_mods.contains(first) || local_use_names.contains(first)
                    } else {
                        deferred_traits.contains(first)
                            || local_use_names.contains(first)
                            || has_local_glob_use
                    }
                })
        }
        _ => false,
    }
}

/// `exprs` with the modules, types, traits and uses only `sig` declares
/// spliced in, each after the body's last declaration of every interface
/// item listed before it (ahead of the body when it declares none of
/// them, after it when one of them has no declaration there), in
/// interface order among themselves; one that needs no value goes ahead
/// of everything.
pub fn add_interface_modules(exprs: Arc<[Expr]>, sig: &Sig) -> Arc<[Expr]> {
    let synth = |si: &SigItem| {
        let kind = match &si.kind {
            SigKind::Module(name) => ExprKind::Module {
                name: name.clone(),
                value: Arc::new(ModuleKind::Unresolved { from_interface: true }),
            },
            SigKind::TypeDef(td) => ExprKind::TypeDef(Arc::new(td.clone())),
            SigKind::Trait(t) => ExprKind::Trait(t.clone()),
            SigKind::Use { reexport, names } => {
                ExprKind::Use { reexport: *reexport, names: names.clone() }
            }
            SigKind::Bind(_) | SigKind::Impl(_) => return None,
        };
        Some(Expr {
            id: ExprId::new(),
            ori: si.ori.clone(),
            pos: si.pos,
            kind,
            dec: None,
            str_form: Default::default(),
            radix: Default::default(),
            end: Default::default(),
        })
    };
    let mut declared: LPooled<AHashSet<SpliceKey>> =
        exprs.iter().filter_map(|e| SpliceKey::of_expr(&e.kind)).collect();
    let mut local_mods: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut local_traits: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut deferred_traits: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut all_uses: LPooled<Vec<&UseItem>> = LPooled::take();
    let mut last_decl: LPooled<AHashMap<Anchor, usize>> = LPooled::take();
    for (i, e) in exprs.iter().enumerate() {
        for a in Anchor::of_expr(&e.kind) {
            last_decl.insert(a, i);
        }
        match &e.kind {
            ExprKind::Module { name, .. } => {
                local_mods.insert(name.name.clone());
            }
            ExprKind::Trait(t) => {
                local_traits.insert(t.name.name.clone());
                deferred_traits.insert(t.name.name.clone());
            }
            ExprKind::Use { names, .. } => all_uses.extend(names.iter()),
            _ => (),
        }
    }
    for si in sig.items.iter() {
        match &si.kind {
            SigKind::Module(name) => {
                local_mods.insert(name.name.clone());
            }
            SigKind::Trait(t) => {
                local_traits.insert(t.name.name.clone());
            }
            SigKind::Use { names, .. } => all_uses.extend(names.iter()),
            _ => (),
        }
    }
    // `use` statements targeting `self::`, a local module, or a local trait
    // cannot install before `front` compiles, so names they bring in are not
    // in scope for `front` traits.
    let mut local_use_names: LPooled<AHashSet<ArcStr>> = LPooled::take();
    let mut has_local_glob_use = false;
    loop {
        let before = (local_use_names.len(), has_local_glob_use);
        for u in all_uses.iter() {
            let mut parts = Path::parts(&u.path.0);
            let Some(first) = parts.next() else { continue };
            let depends_local = first == "self"
                || local_mods.contains(first)
                || local_traits.contains(first)
                || local_use_names.contains(first);
            if !depends_local {
                continue;
            }
            if Path::basename(&u.path.0) == Some("*") {
                has_local_glob_use = true;
            } else if let Some(rename) = &u.rename {
                local_use_names.insert(rename.name.clone());
            } else if let Some(base) = Path::basename(&u.path.0) {
                local_use_names.insert(ArcStr::from(base));
            }
        }
        if (local_use_names.len(), has_local_glob_use) == before {
            break;
        }
    }
    drop(all_uses);
    let mut front: LPooled<Vec<&SigItem>> = LPooled::take();
    // each spliced item with the index of the body statement it goes
    // ahead of
    let mut placed: LPooled<Vec<(usize, &SigItem)>> = LPooled::take();
    let mut at = 0;
    for si in sig.items.iter() {
        let spliced = SpliceKey::of_sig(&si.kind).is_some_and(|key| declared.insert(key));
        if spliced {
            if goes_in_front(
                &si.kind,
                &deferred_traits,
                &local_mods,
                &local_use_names,
                has_local_glob_use,
            ) {
                front.push(si);
            } else {
                if let SigKind::Trait(t) = &si.kind {
                    deferred_traits.insert(t.name.name.clone());
                }
                placed.push((at, si));
            }
        }
        for a in Anchor::of_sig(&si.kind) {
            match last_decl.get(&a) {
                Some(i) => at = at.max(i + 1),
                // an item the body lacks: a later item goes after the body,
                // which the interface's check refuses
                None if !spliced => at = exprs.len(),
                None => (),
            }
        }
    }
    if front.is_empty() && placed.is_empty() {
        return exprs;
    }
    let mut res: LPooled<Vec<Expr>> = LPooled::take();
    res.extend(front.drain(..).filter_map(synth));
    let mut placed = placed.drain(..).peekable();
    for (i, e) in exprs.iter().enumerate() {
        while let Some((_, si)) = placed.next_if(|(at, _)| *at <= i) {
            res.extend(synth(si));
        }
        res.push(e.clone());
    }
    res.extend(placed.filter_map(|(_, si)| synth(si)));
    Arc::from_iter(res.drain(..))
}

/// Parse (or unpack) a module's implementation and interface, with the
/// interface's modules, types, traits and uses spliced into the body.
async fn parse_module(
    interface: Option<&Unit>,
    implementation: &Unit,
) -> Result<(Arc<[Expr]>, Option<Sig>)> {
    let naming = |ori: &Origin| {
        format_with_flags(PrintFlag::NoSource | PrintFlag::NoParents, || {
            format!("parsing {ori}")
        })
    };
    // Decode and parse both run on a blocking thread; `unpack_module`
    // sets its per-module thread-locals on the thread that decodes.
    let exprs = {
        let ori = implementation.ori.clone();
        match implementation.packed.clone().filter(|_| !packed_ast_disabled()) {
            Some(bytes) => task::spawn_blocking(move || {
                serialize::unpack_module(&bytes, Arc::new(ori))
            }),
            None => task::spawn_blocking(move || parser::parse(ori)),
        }
    };
    let sig = match interface {
        None => None,
        Some(unit) => {
            let sig_ori = Arc::new(unit.ori.clone());
            let sig = match unit.packed.clone().filter(|_| !packed_ast_disabled()) {
                Some(bytes) => {
                    task::spawn_blocking(move || serialize::unpack_sig(&bytes, sig_ori))
                }
                None => {
                    task::spawn_blocking(move || parser::parse_sig((*sig_ori).clone()))
                }
            }
            .await?
            .with_context(|| naming(&unit.ori))?;
            Some(sig)
        }
    };
    let exprs = exprs.await?.with_context(|| naming(&implementation.ori))?;
    let exprs = match &sig {
        Some(sig) => add_interface_modules(exprs, sig),
        None => exprs,
    };
    Ok((exprs, sig))
}

/// Sibling `.gxi` source beside a `.gx` root source, or `None` when the root
/// does not have a `.gx` extension.
fn sibling_interface(source: &Source) -> Option<Source> {
    match source {
        Source::File(p) => (p.extension().and_then(|s| s.to_str()) == Some("gx"))
            .then(|| Source::File(p.with_extension("gxi"))),
        Source::Netidx(p) => Path::basename(p)
            .and_then(|b| b.strip_suffix(".gx"))
            .filter(|stem| !stem.is_empty())
            .map(|_| {
                Source::Netidx(Path::from(ArcStr::from(
                    format_compact!("{}i", p.as_ref()).as_str(),
                )))
            }),
        _ => None,
    }
}

/// A root source file: a program, or a package's `mod.gx`.
pub struct RootFile {
    pub ori: Origin,
    pub exprs: Arc<[Expr]>,
    pub sig: Option<Sig>,
}

impl RootFile {
    /// Load a root source and, when it ends in `.gx`, its sibling `.gxi`,
    /// over one transport fetch closure. Disk and netidx roots both run
    /// through here so interface lookup, origin tagging, and parsing stay
    /// identical.
    async fn load_with<F, Fut>(source: Source, load: u32, mut fetch: F) -> Result<Self>
    where
        F: FnMut(Source, bool) -> Fut,
        Fut: Future<Output = Result<Option<(Source, ArcStr)>>>,
    {
        let Some((imp_src, text)) = fetch(source, false).await? else {
            bail!("root source fetch returned absent for required root");
        };
        let interface = match sibling_interface(&imp_src) {
            Some(intf_src) => fetch(intf_src, true).await?,
            None => None,
        };
        let interface = interface
            .map(|(src, text)| Unit::parsed(Origin::new(None, src, text).loaded(load)));
        let implementation = Unit::parsed(Origin::new(None, imp_src, text).loaded(load));
        let (exprs, sig) = parse_module(interface.as_ref(), &implementation).await?;
        Ok(Self { ori: implementation.ori, exprs, sig })
    }

    /// Load `file` and the `.gxi` beside it, open buffers first. Existing
    /// files are canonicalized so `.gxi` and submodules resolve beside the
    /// real file; a buffer-only path not yet on disk keeps its given path.
    pub async fn load(
        file: &PathBuf,
        overrides: Option<&BufferOverrides>,
        probes: Option<&Probes>,
        load: u32,
    ) -> Result<Self> {
        Self::load_with(Source::File(file.clone()), load, |src, optional| async move {
            let Source::File(path) = src else {
                bail!("expected file source, got {src:?}");
            };
            if !optional {
                let canonical = match tokio::fs::canonicalize(&path).await {
                    Ok(p) => p,
                    Err(_) if overrides.is_some() => path.clone(),
                    Err(e) => {
                        return Err(e).with_context(|| format!("{}", path.display()));
                    }
                };
                let text = match override_for(overrides, &[&canonical, &path]) {
                    Some(text) => text,
                    None => read_to_arcstr(&canonical).await?,
                };
                if let Some(probes) = probes {
                    probes.push(Probe::File(canonical.clone(), Some(text.clone())));
                    probes.push(Probe::Canonical(path.clone(), canonical.clone()));
                }
                if canonical != path
                    && file.extension().and_then(|s| s.to_str()) == Some("gx")
                    && canonical.extension().and_then(|s| s.to_str()) != Some("gx")
                {
                    let link_intf = file.with_extension("gxi");
                    if read_file_probed(overrides, probes, &link_intf).await?.is_some() {
                        return Err(stray_interface(
                            &link_intf.display(),
                            &canonical.display(),
                        ));
                    }
                }
                Ok(Some((Source::File(canonical), text)))
            } else {
                let link_intf_path = (file.extension().and_then(|s| s.to_str())
                    == Some("gx"))
                .then(|| file.with_extension("gxi"));
                let link_intf =
                    link_intf_path.as_ref().filter(|p| *p != &path).map(|p| (p, None));
                let canonical_imp = path.with_extension("gx");
                let intf = load_interface_path(
                    &canonical_imp,
                    &path,
                    link_intf,
                    overrides,
                    probes,
                )
                .await?;
                Ok(intf.map(|(intf, text)| (Source::File(intf), text)))
            }
        })
        .await
    }

    /// Load a netidx root at `path` and, when it ends in `.gx`, its sibling
    /// `.gxi` through the first resolver in `resolvers` claiming the source.
    pub async fn load_netidx(
        path: &Path,
        resolvers: &Resolvers,
        probes: Option<&Probes>,
        load: u32,
    ) -> Result<Self> {
        Self::load_with(Source::Netidx(path.clone()), load, |src, optional| async move {
            let fetch = resolvers
                .iter()
                .find_map(|r| r.fetch_source(&src))
                .ok_or_else(|| anyhow!("no module resolver can load {src:?}"))?;
            let fetched = fetch.await?;
            if let (Some(probes), Source::Netidx(p)) = (probes, &src) {
                probes.push(Probe::Netidx(p.clone()));
            }
            match fetched {
                Fetched::Found(text) => Ok(Some((src, text))),
                Fetched::Absent(_) if optional => Ok(None),
                Fetched::Absent(e) => Err(e),
            }
        })
        .await
    }

    /// The file as the body of module `name`: what a package's root is.
    pub fn into_module(self, name: ArcStr) -> Expr {
        let name = Name::from(name);
        let Self { ori, exprs, sig } = self;
        let value = ModuleKind::Resolved { exprs, sig, from_interface: false };
        let mut e = ExprKind::Module { name, value: Arc::new(value) }
            .to_expr(SourcePosition::default());
        e.ori = Arc::new(ori);
        e
    }
}

/// Resolve the unresolved `mod` statement `stmt` in `scope`: the
/// statement with its body, from the first resolver that has it.
async fn resolve(
    scope: ModPath,
    prepend: Option<ResolverRef>,
    resolvers: Resolvers,
    stmt: &Expr,
    module: &Name,
    from_interface: bool,
    probes: Option<&Probes>,
) -> Result<Expr> {
    let ts = Instant::now();
    let name = Path::from(module.name.clone());
    let mut errors: LPooled<Vec<anyhow::Error>> = LPooled::take();
    // a body with a source of its own (a file, a netidx path) keeps its
    // submodules beside it; only a root's and a VFS body's go to the chain,
    // a VFS body's to its VFS resolvers alone
    let chain: &[ResolverRef] = match &prepend {
        Some(_) => &[],
        None => &resolvers,
    };
    let vfs_body = matches!(stmt.ori.source, Source::Vfs(_));
    let chain = chain.iter().filter(|r| !vfs_body || r.serves_vfs());
    for r in prepend.iter().chain(chain) {
        let (interface, implementation) =
            match r.resolve(&scope, &stmt.ori, &name, &mut errors, probes).await {
                Resolution::TryNextMethod => continue,
                Resolution::Broken(e) => return Err(e),
                Resolution::Resolved { interface, implementation } => {
                    (interface, implementation)
                }
            };
        let (exprs, sig) = parse_module(interface.as_ref(), &implementation).await?;
        info!(
            "load and parse {:?} and {:?} {:?}",
            implementation.ori.source,
            interface.as_ref().map(|i| &i.ori.source),
            ts.elapsed()
        );
        let value = ModuleKind::Resolved { exprs, sig, from_interface };
        let kind = ExprKind::Module { name: module.clone(), value: Arc::new(value) };
        return Ok(stmt.rekind(kind));
    }
    let mut why = CompactString::new("");
    for (i, e) in errors.iter().enumerate() {
        let _ = write!(&mut why, "{}{e}", if i == 0 { ": " } else { "; " });
    }
    Err(CouldNotResolve { path: ModPath(scope.append(&*name)), why }.into())
}

impl Expr {
    /// Resolve external modules referenced in the expression, trying each
    /// resolver in order until one succeeds; every place they look goes
    /// to `probes`, when given.
    pub async fn resolve_modules<'a>(
        &'a self,
        resolvers: &'a Resolvers,
        probes: Option<&'a Probes>,
    ) -> Result<Expr> {
        self.resolve_modules_in_scope(&ModPath::root(), resolvers, probes).await
    }

    /// Like `resolve_modules` but starts at a non-root scope.
    pub async fn resolve_modules_in_scope<'a>(
        &'a self,
        scope: &'a ModPath,
        resolvers: &'a Resolvers,
        probes: Option<&'a Probes>,
    ) -> Result<Expr> {
        if !self.holds_unresolved() {
            return Ok(self.clone());
        }
        // the file this came from is the first load, reaching it again a
        // cycle; a resolved module's body puts its own source on the chain
        let chain = match self_kind_origin(&self.kind) {
            None => LoadChain::root(&self.ori.source),
            Some(_) => None,
        };
        let e = self.resolve_modules_int(scope, &None, &chain, resolvers, probes).await?;
        Ok(e.unwrap_or_else(|| self.clone()))
    }

    /// Whether an unresolved `mod` sits at or beneath this expression.
    fn holds_unresolved(&self) -> bool {
        crate::stack::ensure_sufficient(|| match &self.kind {
            ExprKind::Module { value, .. }
                if matches!(&**value, ModuleKind::Unresolved { .. }) =>
            {
                true
            }
            _ => {
                let mut found = false;
                self.for_each_child(&mut |c| found = found || c.holds_unresolved());
                found
            }
        })
    }

    /// Each of `exprs` with its modules resolved, or `None` when none
    /// was; only a child holding an unresolved module is walked.
    async fn resolve_children<'a>(
        exprs: impl IntoIterator<Item = &'a Expr>,
        scope: &'a ModPath,
        prepend: &'a Option<ResolverRef>,
        chain: &'a Option<Arc<LoadChain>>,
        resolvers: &'a Resolvers,
        probes: Option<&'a Probes>,
    ) -> Result<Option<SmallVec<[Option<Expr>; 4]>>> {
        let resolved = join_in_order(exprs.into_iter().map(|e| async move {
            match e.holds_unresolved() {
                true => {
                    e.resolve_modules_int(scope, prepend, chain, resolvers, probes).await
                }
                false => Ok(None),
            }
        }))
        .await?;
        Ok(resolved.iter().any(|r| r.is_some()).then(|| resolved.into_iter().collect()))
    }

    /// `Some` iff a module under `self` was resolved: the tree with it
    /// resolved; an unchanged subtree is neither rebuilt nor cloned.
    fn resolve_modules_int<'a>(
        &'a self,
        scope: &'a ModPath,
        prepend: &'a Option<ResolverRef>,
        chain: &'a Option<Arc<LoadChain>>,
        resolvers: &'a Resolvers,
        probes: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Result<Option<Expr>>> + Send + Sync + 'a>> {
        // each level of a module chain polls the next: the poll is guarded
        // like any program-driven recursion
        Box::pin(Guarded(
            self.resolve_modules_level(scope, prepend, chain, resolvers, probes),
        ))
    }

    fn resolve_modules_level<'a>(
        &'a self,
        scope: &'a ModPath,
        prepend: &'a Option<ResolverRef>,
        chain: &'a Option<Arc<LoadChain>>,
        resolvers: &'a Resolvers,
        probes: Option<&'a Probes>,
    ) -> Pin<Box<dyn Future<Output = Result<Option<Expr>>> + Send + Sync + 'a>> {
        match &self.kind {
            ExprKind::Module { value, name }
                if let ModuleKind::Unresolved { from_interface } = &**value =>
            {
                Box::pin(async move {
                    let e = resolve(
                        scope.clone(),
                        prepend.clone(),
                        resolvers.clone(),
                        self,
                        name,
                        *from_interface,
                        probes,
                    )
                    .await
                    .at(self)?;
                    let scope = ModPath(scope.append(&**name));
                    let r = e
                        .resolve_modules_int(&scope, prepend, chain, resolvers, probes)
                        .await?;
                    Ok(Some(r.unwrap_or(e)))
                })
            }
            ExprKind::Module { value, name }
                if let ModuleKind::Resolved { exprs, sig, from_interface } = &**value =>
            {
                Box::pin(async move {
                    let source = self_kind_origin(&self.kind).map(|o| &o.source);
                    // a file or a netidx path is one place; a VFS lookup is
                    // scoped by the module path, so it cannot come round again
                    let chain = match source {
                        Some(s @ (Source::File(_) | Source::Netidx(_))) => {
                            Some(LoadChain::push(chain, s, name).at(self)?)
                        }
                        _ => chain.clone(),
                    };
                    let files = |base: PathBuf| {
                        let overrides = resolvers.iter().find_map(|m| m.overrides());
                        SArc::new(FilesResolver { base, overrides }) as ResolverRef
                    };
                    // Sub-modules resolve beside the body's own source: relative
                    // to the implementation file's directory (`<dir>/foo/` for
                    // `foo.gx`, `<dir>/` for `foo/mod.gx`), by the module path
                    // for a VFS body, through the transport for a netidx one.
                    let prepend = match source {
                        Some(Source::File(p)) => Some(files(file_submodule_base(p))),
                        Some(Source::Vfs(_) | Source::Program | Source::Unspecified) => {
                            None
                        }
                        Some(s) => resolvers.iter().find_map(|m| m.for_source(s)),
                        None => match &self.ori.source {
                            Source::Unspecified | Source::Vfs(_) | Source::Program => {
                                None
                            }
                            Source::File(p) => p.parent().map(|p| files(p.into())),
                            s => resolvers.iter().find_map(|m| m.for_source(s)),
                        },
                    };
                    let Some(resolved) = Self::resolve_children(
                        exprs.iter(),
                        scope,
                        &prepend,
                        &chain,
                        resolvers,
                        probes,
                    )
                    .await?
                    else {
                        return Ok(None);
                    };
                    let exprs = resolved
                        .into_iter()
                        .zip(exprs.iter())
                        .map(|(r, e)| r.unwrap_or_else(|| e.clone()));
                    let value = ModuleKind::Resolved {
                        exprs: Arc::from_iter(exprs),
                        sig: sig.clone(),
                        from_interface: *from_interface,
                    };
                    Ok(Some(self.rekind(ExprKind::Module {
                        value: Arc::new(value),
                        name: name.clone(),
                    })))
                })
            }
            _ => Box::pin(async move {
                let mut children: SmallVec<[&Expr; 4]> = SmallVec::new();
                self.for_each_child(&mut |c| children.push(c));
                let Some(resolved) = Self::resolve_children(
                    children, scope, prepend, chain, resolvers, probes,
                )
                .await?
                else {
                    return Ok(None);
                };
                let mut resolved = resolved.into_iter();
                let mut e = self.map_children(&mut |c| {
                    resolved
                        .next()
                        .expect("map_children follows for_each_child")
                        .unwrap_or_else(|| c.clone())
                });
                e.id = self.id;
                Ok(Some(e))
            }),
        }
    }
}

/// The implementation's origin of a resolved module expression.
fn self_kind_origin(kind: &ExprKind) -> Option<&Arc<Origin>> {
    match kind {
        ExprKind::Module { value, .. } => value.implementation_origin(),
        _ => None,
    }
}

/// A future polled under the stack guard.
struct Guarded<F>(F);

impl<F: Future + Unpin> Future for Guarded<F> {
    type Output = F::Output;

    fn poll(
        mut self: Pin<&mut Self>,
        cx: &mut std::task::Context<'_>,
    ) -> std::task::Poll<F::Output> {
        crate::stack::ensure_sufficient(|| Pin::new(&mut self.0).poll(cx))
    }
}

/// The sources on the path of module loads that led here, innermost
/// first. A file is known by its canonical path, so a directory that
/// links back into itself is a cycle; the names loaded stay as written.
struct LoadChain {
    hash: u64,
    source: Source,
    name: Name,
    prev: Option<Arc<LoadChain>>,
}

/// `source` as a load cycle compares it: a file by its canonical path.
fn chain_source(source: &Source) -> Source {
    match source {
        Source::File(p) => {
            Source::File(std::fs::canonicalize(p).unwrap_or_else(|_| p.clone()))
        }
        s => s.clone(),
    }
}

fn hash_source(source: &Source) -> u64 {
    let mut h = AHasher::default();
    mem::discriminant(source).hash(&mut h);
    match source {
        Source::File(p) => p.hash(&mut h),
        Source::Netidx(p) => p.hash(&mut h),
        Source::Vfs(s) => s.hash(&mut h),
        Source::Program | Source::Unspecified => (),
    }
    h.finish()
}

impl LoadChain {
    /// The chain a load from `source` starts: the source itself, named by
    /// its file name, when it is one place.
    fn root(source: &Source) -> Option<Arc<Self>> {
        let name = match source {
            Source::File(p) => ArcStr::from(&*p.file_stem()?.to_string_lossy()),
            Source::Netidx(p) => ArcStr::from(Path::basename(p)?),
            Source::Vfs(_) | Source::Program | Source::Unspecified => return None,
        };
        let source = chain_source(source);
        let hash = hash_source(&source);
        Some(Arc::new(Self { hash, source, name: Name::from(name), prev: None }))
    }

    fn push(
        chain: &Option<Arc<LoadChain>>,
        source: &Source,
        name: &Name,
    ) -> Result<Arc<Self>> {
        let source = &chain_source(source);
        let hash = hash_source(source);
        let mut cur = chain.as_ref();
        while let Some(c) = cur {
            if c.hash == hash && c.source == *source {
                let mut names: SmallVec<[&ArcStr; 4]> = SmallVec::new();
                let mut back = chain.as_ref();
                while let Some(b) = back {
                    names.push(&b.name.name);
                    if b.hash == hash && b.source == *source {
                        break;
                    }
                    back = b.prev.as_ref();
                }
                let mut msg = format_compact!("import cycle:");
                for n in names.iter().rev() {
                    let _ = write!(&mut msg, " {n} ->");
                }
                bail!("{msg} {} ({source:?})", name.name);
            }
            cur = c.prev.as_ref();
        }
        Ok(Arc::new(LoadChain {
            hash,
            source: source.clone(),
            name: name.clone(),
            prev: chain.clone(),
        }))
    }
}

/// Read a file to an ArcStr with minimal allocation.
pub async fn read_to_arcstr(path: impl AsRef<std::path::Path>) -> Result<ArcStr> {
    let path = path.as_ref();
    read_optional(path)
        .await?
        .ok_or_else(|| anyhow::anyhow!("{}: no such file", path.display()))
}

/// Whether opening a path failed with `e` because it names no file: it
/// does not exist, a link at it dangles, or it runs through a file. What
/// [`read_optional`] reads as absent.
pub fn names_nothing(e: &std::io::Error) -> bool {
    matches!(e.kind(), std::io::ErrorKind::NotFound | std::io::ErrorKind::NotADirectory)
}

/// Read a file that may not exist: `None` when it does not, an error
/// for any other failure (unreadable, not UTF-8).
pub async fn read_optional(path: impl AsRef<std::path::Path>) -> Result<Option<ArcStr>> {
    use tokio::io::AsyncReadExt;
    let path = path.as_ref();
    let mut f = match tokio::fs::File::open(path).await {
        Ok(f) => f,
        Err(e) if names_nothing(&e) => return Ok(None),
        Err(e) => return Err(anyhow::Error::from(e).context(path.display().to_string())),
    };
    let mut buf: LPooled<Vec<u8>> = LPooled::take();
    f.read_to_end(&mut *buf).await.with_context(|| path.display().to_string())?;
    let s = str::from_utf8(&*buf).with_context(|| path.display().to_string())?;
    Ok(Some(ArcStr::from(s)))
}

#[cfg(test)]
mod test {
    #[test]
    fn submodule_base_follows_the_layout() {
        assert_eq!(submodule_base("/d/m.gx"), "/d/m");
        assert_eq!(submodule_base("/d/m.gxi"), "/d/m");
        assert_eq!(submodule_base("/d/m/mod.gx"), "/d/m");
        assert_eq!(submodule_base("/d/m/mod.gxi"), "/d/m");
        for p in ["/d/m.gx", "/d/m.gxi", "/d/m/mod.gx", "/d/m/mod.gxi"] {
            let p = std::path::Path::new(p);
            assert_eq!(file_submodule_base(p), std::path::Path::new("/d/m"), "{p:?}");
        }
    }

    use super::*;

    /// Every resolver's layout decision: one implementation pairs with the
    /// interface beside it; two implementations, or an interface beside the
    /// unused layout, are refused.
    #[test]
    fn choose_layout_decides_for_every_resolver() {
        let probe = |imp: Option<&'static str>, intf: Option<&'static str>| LayoutProbe {
            implementation: ("m.gx", imp),
            interface: ("m.gxi", intf),
        };
        let probe_mod =
            |imp: Option<&'static str>, intf: Option<&'static str>| LayoutProbe {
                implementation: ("m/mod.gx", imp),
                interface: ("m/mod.gxi", intf),
            };
        let name = Path::from("m");
        let chosen = |l| choose_layout(&name, l).map_err(|e| e.to_string());
        assert_eq!(chosen([probe(None, None), probe_mod(None, None)]), Ok(None));
        assert_eq!(
            chosen([probe(Some("i"), Some("s")), probe_mod(None, None)]),
            Ok(Some((("m.gx", "i"), Some(("m.gxi", "s")))))
        );
        assert_eq!(
            chosen([probe(None, None), probe_mod(Some("i"), None)]),
            Ok(Some((("m/mod.gx", "i"), None)))
        );
        let both = chosen([probe(Some("a"), None), probe_mod(Some("b"), None)]);
        assert!(both.unwrap_err().contains("both define module m"));
        let stray = chosen([probe(None, Some("s")), probe_mod(Some("i"), None)]);
        assert!(stray.unwrap_err().contains("m.gxi is no interface"));
        let stray = chosen([probe(Some("i"), None), probe_mod(None, Some("s"))]);
        assert!(stray.unwrap_err().contains("m/mod.gxi is no interface"));
    }
    use crate::expr::WrittenAt;
    use arcstr::literal;

    fn vfs(files: &[(&str, &str)]) -> ResolverRef {
        VfsResolver::new(AHashMap::from_iter(files.iter().map(|(p, t)| {
            (Path::from(ArcStr::from(*p)), VfsEntry::from(ArcStr::from(*t)))
        })))
    }

    fn file(path: PathBuf, text: &str) -> Origin {
        Origin::new(None, Source::File(path), ArcStr::from(text))
    }

    async fn resolve_first(ori: Origin, resolvers: &[ResolverRef]) -> Result<Expr> {
        let resolvers: Resolvers = SArc::from(resolvers);
        parser::parse(ori)?[0].resolve_modules(&resolvers, None).await
    }

    fn body(e: &Expr) -> (&Arc<[Expr]>, &Option<Sig>) {
        match &e.kind {
            ExprKind::Module { value, .. }
                if let ModuleKind::Resolved { exprs, sig, .. } = &**value =>
            {
                (exprs, sig)
            }
            k => panic!("not a resolved module: {k:?}"),
        }
    }

    /// An entry whose scheme no resolver reads is skipped, never searched
    /// as a directory; a drive letter is no scheme.
    #[test]
    fn modpath_skips_an_unread_scheme() {
        let factories = AHashMap::default();
        let mut libstate = crate::LibState::default();
        let r = parse_modpath(&factories, &mut libstate, None, r"netidx:/x,C:\gx,/lib")
            .unwrap();
        assert_eq!(r.len(), 2, "{r:?}");
        assert!(format!("{:?}", r[0]).contains("gx"), "{:?}", r[0]);
    }

    /// Only the separator is escaped in a module path list.
    #[test]
    fn modpath_unescapes_the_separator() {
        let factories = AHashMap::default();
        let mut libstate = crate::LibState::default();
        let r =
            parse_modpath(&factories, &mut libstate, None, r"file:/a\,b,file:C:\gx\lib")
                .unwrap();
        assert_eq!(r.len(), 2);
        assert!(format!("{:?}", r[0]).contains(r#""/a,b""#), "{:?}", r[0]);
        assert!(format!("{:?}", r[1]).contains(r#"C:\\gx\\lib"#), "{:?}", r[1]);
    }

    /// A VFS module's submodules resolve by its module path, never
    /// beside the file that declared it; the statement keeps its end.
    #[tokio::test]
    async fn a_vfs_body_resolves_its_submodules_in_the_vfs() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("x.gx"), "let k = 2").unwrap();
        let lib = vfs(&[("/m.gx", "mod x; let v = x::k"), ("/m/x.gx", "let k = 1")]);
        let main = file(dir.path().join("main.gx"), "mod m;");
        let files = FilesResolver::new(dir.path().to_path_buf(), None);
        let e = resolve_first(main, &[lib, files]).await.unwrap();
        assert_ne!(e.end.0, WrittenAt::NOWHERE.0);
        let (m, _) = body(&e);
        let (x, _) = body(&m[0]);
        assert!(
            matches!(&x[0].ori.source, Source::Vfs(p) if p == "/m/x"),
            "{:?}",
            x[0].ori.source
        );
    }

    /// A VFS body's submodule the VFS lacks is not read from the script's
    /// directory under the module's path.
    #[tokio::test]
    async fn a_vfs_body_never_reaches_the_files() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("x.gx"), "let k = 2").unwrap();
        let lib = vfs(&[("/m.gx", "mod x; let v = x::k")]);
        let main = file(dir.path().join("main.gx"), "mod m;");
        let files = FilesResolver::new(dir.path().to_path_buf(), None);
        let e = resolve_first(main, &[lib, files]).await.unwrap_err();
        assert!(format!("{e:#}").contains("m::x"), "{e:#}");
    }

    /// An interface pairs with the implementation beside it only: one
    /// beside the other layout is refused, naming both files.
    #[tokio::test]
    async fn a_vfs_interface_pairs_beside_its_implementation() {
        let lib = vfs(&[("/m/mod.gx", "let x = 1"), ("/m.gxi", "val y: i64")]);
        let main = Origin::new(None, Source::Unspecified, literal!("mod m;"));
        let e = format!("{:#}", resolve_first(main, &[lib]).await.unwrap_err());
        assert!(e.contains("/m.gxi is no interface: the module is /m/mod.gx"), "{e}");
    }

    /// A program's own `mod` of a package's name is its module, never the
    /// package root the VFS holds for the registration.
    #[tokio::test]
    async fn a_root_module_named_like_a_package_is_refused() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::write(dir.path().join("str.gx"), "let mine = 1").unwrap();
        let mut map = AHashMap::default();
        map.insert(Path::from("/str/mod.gx"), VfsEntry::from(literal!("let len = 2")));
        let lib = VfsResolver::with_packages(map, [literal!("str")]);
        let main = file(dir.path().join("main.gx"), "mod str;");
        let files = FilesResolver::new(dir.path().to_path_buf(), None);
        let e = resolve_first(main, &[lib, files]).await.unwrap_err();
        assert!(format!("{e:#}").contains("`str` is the name of a package"), "{e:#}");
    }

    /// A module file that is there but cannot be read fails the load;
    /// a later resolver's module of the same name does not stand in.
    #[tokio::test]
    async fn an_unreadable_module_fails() {
        let dir = tempfile::tempdir().unwrap();
        std::fs::create_dir(dir.path().join("m.gx")).unwrap();
        let files = FilesResolver::new(dir.path().to_path_buf(), None);
        let lib = vfs(&[("/m.gx", "let x = 1")]);
        let main = Origin::new(None, Source::Unspecified, literal!("mod m;"));
        assert!(resolve_first(main, &[files, lib]).await.is_err());
    }

    /// A parse error names the file, not the text of every file above.
    #[tokio::test]
    async fn a_bad_interface_names_its_file() {
        let lib = vfs(&[("/m.gx", "let x = 1"), ("/m.gxi", "val x i64")]);
        let main = Origin::new(None, Source::Unspecified, literal!("mod m;"));
        let e = resolve_first(main, &[lib]).await.unwrap_err();
        let msg = format!("{e:#}");
        assert!(!msg.contains("Origin {"), "{msg}");
    }

    /// `PackageFilesResolver` mounts `dir/mod.gx` (and probes `dir/mod.gxi`
    /// even when absent), keeps submodules inside `dir`, and refuses a
    /// program's own root `mod <pkg>;`.
    #[tokio::test]
    async fn package_files_resolver_loads_probes_and_guards_name() {
        let dir = tempfile::tempdir().unwrap();
        let pkg = dir.path().join("mylib");
        let app = dir.path().join("app");
        std::fs::create_dir_all(&pkg).unwrap();
        std::fs::create_dir_all(&app).unwrap();
        std::fs::write(pkg.join("mod.gx"), "mod sub;\nlet v = sub::x").unwrap();
        std::fs::write(pkg.join("sub.gx"), "let x = 1").unwrap();
        // stray file in app dir must never shadow pkg/sub.gx
        std::fs::write(app.join("sub.gx"), "let x = 99").unwrap();
        std::fs::write(app.join("mylib.gx"), "let x = 2").unwrap();

        let mut map = AHashMap::default();
        map.insert(literal!("mylib"), pkg.clone());
        let pfr = PackageFilesResolver::new(map, None);
        let app_files = FilesResolver::new(app.clone(), None);
        let resolvers: Resolvers = SArc::from([pfr.clone(), app_files.clone()]);

        // Root load from Source::Unspecified resolves pkg/mod.gx and pkg/sub.gx,
        // recording file probes for mod.gx, absent mod.gxi, and sub.gx.
        let root = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
        let expr = parser::parse(root).unwrap()[0].clone();
        let probes = Probes::default();
        let resolved = expr.resolve_modules(&resolvers, Some(&probes)).await.unwrap();
        let (m, sig) = body(&resolved);
        assert!(sig.is_none());
        let (sub, _) = body(&m[0]);
        assert_eq!(sub[0].ori.source, Source::File(pkg.join("sub.gx")));
        let probed = probes.take();
        assert!(
            probed.iter().any(
                |p| matches!(p, Probe::File(f, Some(_)) if f == &pkg.join("mod.gx"))
            )
        );
        assert!(
            probed
                .iter()
                .any(|p| matches!(p, Probe::File(f, None) if f == &pkg.join("mod.gxi")))
        );
        assert!(
            probed.iter().any(
                |p| matches!(p, Probe::File(f, Some(_)) if f == &pkg.join("sub.gx"))
            )
        );

        // A program file's own root `mod mylib;` is refused.
        let prog = file(app.join("main.gx"), "mod mylib;");
        let err = resolve_first(prog, &[pfr, app_files]).await.unwrap_err();
        assert!(
            format!("{err:#}").contains("`mylib` is the name of a package"),
            "{err:#}"
        );
    }

    #[test]
    fn load_chain_detects_cycles_with_cached_hashes() {
        let mut chain = LoadChain::root(&Source::Netidx(Path::from("/m0")));
        let mut path = String::from("/m0");
        for i in 1..=200 {
            path.push_str(&format!("/m{i}"));
            let src = Source::Netidx(Path::from(ArcStr::from(path.as_str())));
            let name = Name::from(ArcStr::from(format!("m{i}")));
            chain = Some(LoadChain::push(&chain, &src, &name).unwrap());
        }
        let target = Source::Netidx(Path::from("/m0/m1/m2"));
        let err = LoadChain::push(&chain, &target, &Name::from(literal!("m2")))
            .err()
            .expect("cycle")
            .to_string();
        assert!(err.starts_with("import cycle: m2 -> m3 ->"), "{err}");
        assert!(err.contains("-> m200 -> m2 ("), "{err}");
    }

    #[tokio::test]
    async fn a_module_with_a_shebang_parses_and_preserves_lines() {
        let dir = tempfile::tempdir().unwrap();
        let tool = dir.path().join("tool.gx");
        std::fs::write(&tool, "#!/usr/bin/env graphix\nlet x = 1;\nx\n").unwrap();
        let main = file(dir.path().join("main.gx"), "mod tool;\ntool::x");
        let files = FilesResolver::new(dir.path().to_path_buf(), None);
        let resolved = resolve_first(main, &[files]).await.unwrap();
        let (exprs, _) = body(&resolved);
        assert_eq!(exprs.len(), 2);
        assert_eq!(exprs[0].pos.line, 2);
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn a_symlinked_module_pairs_interface_and_submodules_beside_real_file() {
        let dir = tempfile::tempdir().unwrap();
        let root = std::fs::canonicalize(dir.path()).unwrap();
        let shared = root.join("shared");
        let shared_sub = shared.join("common");
        let proj = root.join("proj");
        std::fs::create_dir_all(&shared_sub).unwrap();
        std::fs::create_dir_all(&proj).unwrap();
        std::fs::write(
            shared.join("common.gx"),
            "mod sub;\nlet x = sub::v;\nlet hidden = 2\n",
        )
        .unwrap();
        std::fs::write(shared.join("common.gxi"), "val x: i64\n").unwrap();
        std::fs::write(shared_sub.join("sub.gx"), "let v = 1\n").unwrap();
        std::os::unix::fs::symlink(shared.join("common.gx"), proj.join("common.gx"))
            .unwrap();

        let main = file(proj.join("main.gx"), "mod common;\ncommon::x");
        let files = FilesResolver::new(proj.clone(), None);
        let probes = Probes::default();
        let resolvers: Resolvers = SArc::from([files]);
        let parsed = parser::parse(main).unwrap();
        let resolved =
            parsed[0].resolve_modules(&resolvers, Some(&probes)).await.unwrap();
        let (exprs, sig) = body(&resolved);
        assert_eq!(exprs[0].ori.source, Source::File(shared.join("common.gx")));
        let sig = sig.as_ref().expect("interface beside real file must be loaded");
        assert_eq!(sig.items.len(), 1);
        let (sub_exprs, _) = body(&exprs[0]);
        assert_eq!(sub_exprs[0].ori.source, Source::File(shared_sub.join("sub.gx")));
        assert!(probes.take().iter().any(|p| matches!(
            p,
            Probe::File(f, Some(_)) if f == &shared.join("common.gxi")
        )));
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn root_file_load_follows_symlink_even_with_buffer_overrides() {
        let dir = tempfile::tempdir().unwrap();
        let root = std::fs::canonicalize(dir.path()).unwrap();
        let shared = root.join("shared");
        let proj = root.join("proj");
        std::fs::create_dir_all(&shared).unwrap();
        std::fs::create_dir_all(&proj).unwrap();
        let real_main = shared.join("main.gx");
        let real_gxi = shared.join("main.gxi");
        let link_main = proj.join("main.gx");
        std::fs::write(&real_main, "let x = 1;\nx\n").unwrap();
        std::fs::write(&real_gxi, "val x: i64\n").unwrap();
        std::os::unix::fs::symlink(&real_main, &link_main).unwrap();

        let overrides: BufferOverrides = Arc::new(Mutex::new(AHashMap::default()));
        overrides.lock().insert(link_main.clone(), literal!("let x = 2;\nx\n"));
        let loaded = RootFile::load(&link_main, Some(&overrides), None, 0).await.unwrap();
        assert_eq!(loaded.ori.source, Source::File(real_main));
        assert_eq!(loaded.ori.text, literal!("let x = 2;\nx\n"));
        assert!(loaded.sig.is_some(), "interface beside real root must be loaded");
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn package_files_resolver_honors_link_keyed_interface_override() {
        let dir = tempfile::tempdir().unwrap();
        let root = std::fs::canonicalize(dir.path()).unwrap();
        let real_pkg = root.join("real_pkg");
        let link_pkg = root.join("link_pkg");
        std::fs::create_dir_all(&real_pkg).unwrap();
        std::fs::write(real_pkg.join("mod.gx"), "let x = 1;\nlet y = 2\n").unwrap();
        std::fs::write(real_pkg.join("mod.gxi"), "val x: i64\n").unwrap();
        std::os::unix::fs::symlink(&real_pkg, &link_pkg).unwrap();

        let overrides: BufferOverrides = Arc::new(Mutex::new(AHashMap::default()));
        overrides
            .lock()
            .insert(link_pkg.join("mod.gxi"), literal!("val x: i64;\nval y: i64\n"));
        let mut map = AHashMap::default();
        map.insert(literal!("mylib"), link_pkg);
        let pfr = PackageFilesResolver::new(map, Some(overrides));
        let main = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
        let resolved = resolve_first(main, &[pfr]).await.unwrap();
        let (exprs, sig) = body(&resolved);
        assert_eq!(exprs[0].ori.source, Source::File(real_pkg.join("mod.gx")));
        let sig = sig.as_ref().expect("interface must be loaded");
        assert_eq!(sig.items.len(), 2, "override keyed by link path must be honored");
    }

    #[derive(Debug)]
    struct MockNetidxResolver {
        entries: AHashMap<Path, std::result::Result<ArcStr, &'static str>>,
    }

    impl ModuleResolver for MockNetidxResolver {
        fn resolve<'a>(
            &'a self,
            _scope: &'a ModPath,
            _parent: &'a Arc<Origin>,
            _name: &'a Path,
            _errors: &'a mut Vec<anyhow::Error>,
            _probes: Option<&'a Probes>,
        ) -> Pin<Box<dyn Future<Output = Resolution> + Send + Sync + 'a>> {
            Box::pin(async { Resolution::TryNextMethod })
        }

        fn fetch_source<'a>(
            &'a self,
            source: &'a Source,
        ) -> Option<Pin<Box<dyn Future<Output = Result<Fetched>> + Send + Sync + 'a>>>
        {
            let Source::Netidx(p) = source else { return None };
            let res = self.entries.get(p).cloned();
            let p = p.clone();
            Some(Box::pin(async move {
                match res {
                    Some(Ok(text)) => Ok(Fetched::Found(text)),
                    Some(Err(msg)) => Err(anyhow!("{p}: {msg}")),
                    None => Ok(Fetched::Absent(anyhow!("{p}: not found"))),
                }
            }))
        }
    }

    #[tokio::test]
    async fn root_file_load_netidx_fetches_interface_strips_shebang_and_errors() {
        let mut entries = AHashMap::default();
        entries.insert(
            Path::from("/app/main.gx"),
            Ok(literal!("#!/usr/bin/env graphix\nlet x = 1;\nx\n")),
        );
        entries.insert(Path::from("/app/main.gxi"), Ok(literal!("val x: i64\n")));
        entries.insert(Path::from("/app/no_sig.gx"), Ok(literal!("let y = 2;\ny\n")));
        entries.insert(Path::from("/app/broken.gx"), Ok(literal!("let z = 3;\nz\n")));
        entries.insert(Path::from("/app/broken.gxi"), Err("expected a string"));
        entries.insert(Path::from("/app/plain"), Ok(literal!("42\n")));
        entries.insert(Path::from("/app/plain.gxi"), Err("must not be fetched"));
        let resolvers: Resolvers =
            SArc::from([SArc::new(MockNetidxResolver { entries }) as ResolverRef]);

        // `.gx` + `.gxi` + `#!` shebang + probes
        let probes = Probes::default();
        let root = RootFile::load_netidx(
            &Path::from("/app/main.gx"),
            &resolvers,
            Some(&probes),
            7,
        )
        .await
        .unwrap();
        assert_eq!(root.ori.source, Source::Netidx(Path::from("/app/main.gx")));
        assert_eq!(root.ori.load, 7);
        let sig = root.sig.expect("sibling .gxi must be loaded");
        assert_eq!(sig.items.len(), 1);
        assert!(matches!(
            &probes.take()[..],
            [Probe::Netidx(a), Probe::Netidx(b)]
                if a.as_ref() == "/app/main.gx" && b.as_ref() == "/app/main.gxi"
        ));

        // absent `.gxi` is allowed -> `sig: None`
        let root =
            RootFile::load_netidx(&Path::from("/app/no_sig.gx"), &resolvers, None, 0)
                .await
                .unwrap();
        assert!(root.sig.is_none());

        // non-absent error on sibling `.gxi` propagates
        let err =
            RootFile::load_netidx(&Path::from("/app/broken.gx"), &resolvers, None, 0)
                .await
                .err()
                .expect("broken .gxi must error");
        assert!(format!("{err:#}").contains("expected a string"), "{err:#}");

        // root without `.gx` extension skips `.gxi` lookup
        let root = RootFile::load_netidx(&Path::from("/app/plain"), &resolvers, None, 0)
            .await
            .unwrap();
        assert!(root.sig.is_none());

        // missing root propagates the transport's absent error
        let err =
            RootFile::load_netidx(&Path::from("/app/missing.gx"), &resolvers, None, 0)
                .await
                .err()
                .expect("missing root must error");
        assert!(format!("{err:#}").contains("not found"), "{err:#}");

        // empty resolvers returns clear error
        let empty: Resolvers = SArc::from([]);
        let err = RootFile::load_netidx(&Path::from("/app/main.gx"), &empty, None, 0)
            .await
            .err()
            .expect("empty resolvers must error");
        assert!(format!("{err:#}").contains("no module resolver can load"), "{err:#}");
    }

    #[test]
    fn modpath_dirs_resolves_relative_entries_against_cwd() {
        let dir = tempfile::tempdir().unwrap();
        let root = std::fs::canonicalize(dir.path()).unwrap();
        let a = root.join("a");
        let b = root.join("b");
        std::fs::create_dir_all(a.join("mods")).unwrap();
        std::fs::create_dir_all(b.join("mods")).unwrap();

        let from_a: Vec<PathBuf> =
            modpath_dirs_from("./mods,netidx:/x,file:other", Some(&a)).collect();
        let from_b: Vec<PathBuf> =
            modpath_dirs_from("./mods,netidx:/x,file:other", Some(&b)).collect();
        assert_eq!(from_a[0], a.join("mods"));
        assert_eq!(from_b[0], b.join("mods"));
        assert_ne!(from_a[0], from_b[0]);
        assert_eq!(from_a[1], PathBuf::from("netidx:/x"));
        assert_eq!(from_b[1], PathBuf::from("netidx:/x"));
        assert_eq!(from_a[2], a.join("other"));
        assert_eq!(from_b[2], b.join("other"));
    }

    #[cfg(unix)]
    #[tokio::test]
    async fn symlink_refuses_distinct_link_side_gxi_and_probes_package_mod_gxi() {
        // t-resolver-01
        let dir = tempfile::tempdir().unwrap();
        let root = std::fs::canonicalize(dir.path()).unwrap();

        // 1) FilesResolver: symlinked m.gx + distinct link-side m.gxi refused
        let shared = root.join("shared");
        let proj = root.join("proj");
        std::fs::create_dir_all(&shared).unwrap();
        std::fs::create_dir_all(&proj).unwrap();
        std::fs::write(shared.join("m.gx"), "let x = 1;\nlet secret = 2\n").unwrap();
        std::os::unix::fs::symlink(shared.join("m.gx"), proj.join("m.gx")).unwrap();
        std::fs::write(proj.join("m.gxi"), "val x: i64\n").unwrap();
        let main = Origin::new(
            None,
            Source::File(proj.join("main.gx")),
            literal!("mod m;\nm::x"),
        );
        let err = resolve_first(main, &[FilesResolver::new(proj.clone(), None)])
            .await
            .unwrap_err();
        assert!(format!("{err:#}").contains("is no interface"), "{err:#}");

        // Symlink farm pointing to the same canonical .gxi still succeeds.
        std::fs::write(shared.join("m.gxi"), "val x: i64\n").unwrap();
        std::fs::remove_file(proj.join("m.gxi")).unwrap();
        std::os::unix::fs::symlink(shared.join("m.gxi"), proj.join("m.gxi")).unwrap();
        let main = Origin::new(
            None,
            Source::File(proj.join("main.gx")),
            literal!("mod m;\nm::x"),
        );
        let ok =
            resolve_first(main, &[FilesResolver::new(proj.clone(), None)]).await.unwrap();
        assert!(body(&ok).1.is_some());

        // 2) PackageFilesResolver: symlinked mod.gx + distinct link-side mod.gxi refused;
        //    absent link-side mod.gxi is probed so adding it invalidates cached images.
        let pkg_real = root.join("pkg_real");
        let pkg_link = root.join("pkg_link");
        std::fs::create_dir_all(&pkg_real).unwrap();
        std::fs::create_dir_all(&pkg_link).unwrap();
        std::fs::write(pkg_real.join("mod.gx"), "let x = 1;\nlet secret = 99\n").unwrap();
        std::os::unix::fs::symlink(pkg_real.join("mod.gx"), pkg_link.join("mod.gx"))
            .unwrap();
        let mut map = AHashMap::default();
        map.insert(literal!("mylib"), pkg_link.clone());
        let pfr = PackageFilesResolver::new(map.clone(), None);
        let probes = Probes::default();
        let main = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
        let expr = parser::parse(main).unwrap()[0].clone();
        let resolvers: Resolvers = SArc::from([pfr.clone()]);
        expr.resolve_modules(&resolvers, Some(&probes)).await.unwrap();
        assert!(
            probes
                .take()
                .iter()
                .any(|p| matches!(p, Probe::File(path, None) if path == &pkg_link.join("mod.gxi"))),
            "absent pkg_link/mod.gxi must be probed for cache invalidation"
        );
        std::fs::write(pkg_link.join("mod.gxi"), "val x: i64\n").unwrap();
        let main = Origin::new(None, Source::Unspecified, literal!("mod mylib;"));
        let err = resolve_first(main, &[pfr]).await.unwrap_err();
        assert!(format!("{err:#}").contains("is no interface"), "{err:#}");

        // 3) RootFile::load: symlinked root .gx + distinct link-side .gxi refused
        let root_real = root.join("root_real.gx");
        let root_link = root.join("root_link.gx");
        std::fs::write(&root_real, "let x = 1;\nx\n").unwrap();
        std::os::unix::fs::symlink(&root_real, &root_link).unwrap();
        std::fs::write(root.join("root_link.gxi"), "val x: i64\n").unwrap();
        let err = RootFile::load(&root_link, None, None, 0).await.err().unwrap();
        assert!(format!("{err:#}").contains("is no interface"), "{err:#}");
    }

    #[test]
    fn add_interface_modules_places_defaultless_subtraits_ahead_and_defers_dependent() {
        // t-resolver-02
        let sig_src = "\
val a: i64;
trait Base { val f: fn(self) -> i64 };
trait Sub1: Base {};
trait SubEq: Eq {};
trait DefBase { val g: fn(self) -> i64 = |s| a };
trait SubDef: DefBase {};
";
        let body_src = "impl Base for i64 { let f = |s| s };\nlet a = 1\n";
        let sig = parser::parse_sig(Origin::new(
            None,
            Source::Unspecified,
            ArcStr::from(sig_src),
        ))
        .unwrap();
        let body =
            parser::parse(Origin::new(None, Source::Unspecified, ArcStr::from(body_src)))
                .unwrap();
        let merged = add_interface_modules(body, &sig);
        let pos_of = |pred: &dyn Fn(&ExprKind) -> bool| {
            merged.iter().position(|e| pred(&e.kind)).unwrap()
        };
        let impl_pos = pos_of(&|k| matches!(k, ExprKind::Impl(_)));
        let let_a_pos = pos_of(&|k| matches!(k, ExprKind::Bind(_)));
        let base_pos =
            pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "Base"));
        let sub1_pos =
            pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "Sub1"));
        let subeq_pos =
            pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "SubEq"));
        let def_pos =
            pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "DefBase"));
        let subdef_pos =
            pos_of(&|k| matches!(k, ExprKind::Trait(t) if t.name.as_str() == "SubDef"));
        assert!(base_pos < sub1_pos && sub1_pos < subeq_pos && subeq_pos < impl_pos);
        assert!(let_a_pos < def_pos && def_pos < subdef_pos);
    }
}

#[cfg(test)]
mod split_escaped_tests {
    use super::split_escaped;

    fn split(s: &str, n: usize) -> Vec<&str> {
        split_escaped(s, '\\', ',', n).collect()
    }

    #[test]
    fn an_escape_escapes_one_char() {
        assert_eq!(split(r"a\,,b", usize::MAX), [r"a\,", "b"]);
        assert_eq!(split(r"a\,\,b", usize::MAX), [r"a\,\,b"]);
        assert_eq!(split(r"a\\,b", usize::MAX), [r"a\\", "b"]);
        assert_eq!(split("a,b,c", 2), ["a", "b,c"]);
        assert_eq!(split("", usize::MAX), [""]);
    }
}
