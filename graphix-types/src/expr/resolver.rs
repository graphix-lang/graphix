use crate::{
    PrintFlag, SourcePosition,
    expr::{
        At, CouldNotResolve, Expr, ExprId, ExprKind, ModPath, ModuleKind, Name, Origin,
        Sig, SigItem, SigKind, Source, UseItem, parser, serialize,
    },
    format_with_flags,
};
use ahash::{AHashMap, AHashSet, AHasher};
use anyhow::{Context, Result, bail};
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
/// `None` where nothing was there, or a netidx path, which no file
/// vouches for.
#[derive(Debug, Clone)]
pub enum Probe {
    File(PathBuf, Option<ArcStr>),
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
    ) -> Option<Pin<Box<dyn Future<Output = Result<ArcStr>> + Send + Sync + 'a>>> {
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
    let mut res: Vec<ResolverRef> = vec![];
    for l in modpath_entries(s) {
        // a scheme is a word of two letters or more; `C:` is a drive
        let scheme = l.split_once(':').filter(|(s, _)| {
            *s != "file" && s.len() > 1 && s.chars().all(|c| c.is_ascii_alphabetic())
        });
        match scheme {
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
                res.push(FilesResolver::new(PathBuf::from_str(path)?, overrides.cloned()))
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
/// it is a file path. An entry of another scheme yields a path no file is
/// at.
pub fn modpath_dirs(s: &str) -> impl Iterator<Item = PathBuf> + '_ {
    modpath_entries(s).map(|l| PathBuf::from(l.strip_prefix("file:").unwrap_or(&l)))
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

async fn read_file_probed(
    overrides: Option<&BufferOverrides>,
    probes: Option<&Probes>,
    path: &PathBuf,
) -> Result<Option<ArcStr>> {
    let text = match overrides.and_then(|o| o.lock().get(path).cloned()) {
        Some(s) => Some(s),
        None => read_optional(path).await?,
    };
    if let Some(probes) = probes {
        probes.push(Probe::File(path.clone(), text.clone()))
    }
    Ok(text)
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
    let imp = dir.join("mod.gx");
    let intf = dir.join("mod.gxi");
    let imp_text = match read_file_probed(overrides, probes, &imp).await {
        Ok(Some(t)) => t,
        Ok(None) => {
            return Resolution::Broken(anyhow::anyhow!(
                "{}: no such file",
                imp.display()
            ));
        }
        Err(e) => return Resolution::Broken(e),
    };
    let intf_text = match read_file_probed(overrides, probes, &intf).await {
        Ok(t) => t,
        Err(e) => return Resolution::Broken(e),
    };
    let unit = |text: ArcStr, path: PathBuf| {
        Unit::parsed(Origin::new(Some(parent.clone()), Source::File(path), text))
    };
    Resolution::Resolved {
        interface: intf_text.map(|t| unit(t, intf)),
        implementation: unit(imp_text, imp),
    }
}

// CR claude for claude: [bug/medium] A module file reached through a symlink is paired
// with the interface beside the link, never the one beside its real file, and its
// submodules resolve beside the link. With `proj/common.gx -> ../shared/common.gx`, the
// module loads with no interface even though `shared/common.gxi` exists: every item is
// public and the interface is never checked. A root file goes the other way: the shell
// canonicalizes it, `RootFile::load` names it by its canonical path, and its `.gxi` and
// modules are found beside the real file. The language server passes buffers and so
// names a linked root by the link. One file therefore means three things depending on
// how it is reached, and `a_symlinked_module_is_in_its_project` treats linked modules
// as supported. Decide whether a link is followed and apply that in all three places.
// Following it here means canonicalizing the implementation `choose_layout` picked
// (when no buffer supplied it) and taking the interface and `file_submodule_base` from
// that path. probe:
// design/review-2026-11-16/repro/t-format-resolver-linked-module-drops-interface.sh
// (t-format-resolver-01)
// 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q16.4a): follow symlinks consistently
// across module loader, root loader, and LSP so `.gxi` and submodules always resolve
// beside the real file.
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
            return Resolution::Resolved {
                interface: intf.map(|(Shown(path), text)| unit(text, path)),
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

/// A declaration that reads no value of its module: a type (its body
/// resolves lazily) or a trait with no default body. It goes ahead of the
/// body, where every statement can name it. A trait with a supertrait
/// stays in interface order, after the trait it names.
fn needs_no_value(kind: &SigKind) -> bool {
    match kind {
        SigKind::TypeDef(_) => true,
        SigKind::Trait(t) => {
            t.supers.is_empty() && t.methods.iter().all(|m| m.default.is_none())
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
            end: Default::default(),
        })
    };
    let mut declared: LPooled<AHashSet<SpliceKey>> =
        exprs.iter().filter_map(|e| SpliceKey::of_expr(&e.kind)).collect();
    let mut last_decl: LPooled<AHashMap<Anchor, usize>> = LPooled::take();
    for (i, e) in exprs.iter().enumerate() {
        for a in Anchor::of_expr(&e.kind) {
            last_decl.insert(a, i);
        }
    }
    let mut front: LPooled<Vec<&SigItem>> = LPooled::take();
    // each spliced item with the index of the body statement it goes
    // ahead of
    let mut placed: LPooled<Vec<(usize, &SigItem)>> = LPooled::take();
    let mut at = 0;
    for si in sig.items.iter() {
        let spliced = SpliceKey::of_sig(&si.kind).is_some_and(|key| declared.insert(key));
        if spliced {
            if needs_no_value(&si.kind) {
                front.push(si);
            } else {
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

/// A root source file: a program, or a package's `mod.gx`.
pub struct RootFile {
    pub ori: Origin,
    pub exprs: Arc<[Expr]>,
    pub sig: Option<Sig>,
}

impl RootFile {
    /// Load `file` and the `.gxi` beside it, open buffers first. With
    /// no buffers the file is named by its canonical path, so its
    /// modules resolve beside the real file; with them the caller's
    /// names rule, since they key the buffers.
    pub async fn load(
        file: &PathBuf,
        overrides: Option<&BufferOverrides>,
        probes: Option<&Probes>,
        load: u32,
    ) -> Result<Self> {
        let buffer = |p: &PathBuf| overrides.and_then(|o| o.lock().get(p).cloned());
        let file = match overrides {
            Some(_) => file.clone(),
            None => tokio::fs::canonicalize(file)
                .await
                .with_context(|| format!("{}", file.display()))?,
        };
        let text = match buffer(&file) {
            Some(text) => text,
            None => read_to_arcstr(&file).await?,
        };
        let probe = |path: &PathBuf, text: &Option<ArcStr>| {
            if let Some(probes) = probes {
                probes.push(Probe::File(path.clone(), text.clone()))
            }
        };
        probe(&file, &Some(text.clone()));
        // CR claude for claude: [bug/low] Only a root file read from disk has its `#!`
        // line stripped. `parse_module` and the resolvers pass a module's text to
        // `parser::parse` as it is, and `GXRt::load_exprs` does the same for a netidx
        // root. So a file that `graphix --check` and `graphix fmt` accept as a script
        // is a parse error ('Unexpected `#`') when another file loads it with `mod
        // tool;`. Decide where a `#!` line is legal. If it is legal in any file, strip
        // it where every file parse passes (in `parse_module` and `load_exprs`, or in
        // `parse_all` at offset 0 as it does the BOM) and drop this special case. If it
        // is legal only in a root script, refuse it in a module with a message that
        // says so. probe:
        // design/review-2026-11-16/repro/t-format-resolver-module-shebang.sh
        // (t-format-resolver-03)
        // 2026-12-02 claude: Eric ruled (2026-12-02, D85 Q16.5a): strip `#!` at offset
        // 0 for all files in `parse_all` (alongside BOM) and drop the disk-root special
        // case.
        let text = parser::without_shebang(&text);
        let intf = file.with_extension("gxi");
        let interface = match file.extension().and_then(|s| s.to_str()) {
            Some("gx") => {
                let interface = match buffer(&intf) {
                    Some(text) => Some(text),
                    None => read_optional(&intf).await?,
                };
                probe(&intf, &interface);
                interface
            }
            Some(_) | None => None,
        };
        let interface = interface
            .map(|text| Origin::new(None, Source::File(intf), text).loaded(load));
        let implementation =
            Unit::parsed(Origin::new(None, Source::File(file), text).loaded(load));
        let interface = interface.map(Unit::parsed);
        let (exprs, sig) = parse_module(interface.as_ref(), &implementation).await?;
        Ok(Self { ori: implementation.ori, exprs, sig })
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
        let main = Origin { text: literal!("mod m;"), ..Origin::default() };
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
        let main = Origin { text: literal!("mod m;"), ..Origin::default() };
        assert!(resolve_first(main, &[files, lib]).await.is_err());
    }

    /// A parse error names the file, not the text of every file above.
    #[tokio::test]
    async fn a_bad_interface_names_its_file() {
        let lib = vfs(&[("/m.gx", "let x = 1"), ("/m.gxi", "val x i64")]);
        let main = Origin { text: literal!("mod m;"), ..Origin::default() };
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
        let root = Origin { text: literal!("mod mylib;"), ..Origin::default() };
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
