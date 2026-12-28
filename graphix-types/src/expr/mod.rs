use crate::{
    PRINT_FLAGS, PrintFlag, SourcePosition, TypArc,
    expr::print::{PrettyBuf, PrettyDisplay},
    list, rep,
    typ::{FnType, Mutability, Type},
};
use arcstr::{ArcStr, literal};
pub use binop::BinOp;
use compact_str::CompactString;
pub use context::{At, ErrorContext, ErrorSite, ParserContext, Told};
pub use modpath::ModPath;
use netidx_core::{pack::PackError, path::Path};
use netidx_derive::Pack;
use netidx_value::{ValArray, Value};
pub use pattern::{
    AbstractOf, Apart, Decided, ManyMembers, Pattern, StructurePattern, union_members,
    union_members_open, union_members_with,
};
use poolshark::local::LPooled;
pub use resolver::{
    BufferOverrides, Fetched, FilesResolver, LayoutProbe, MODULE_LAYOUTS, ModuleResolver,
    PackageFilesResolver, Probe, Probes, Resolution, ResolverFactory, ResolverRef,
    Resolvers, RootFile, VfsEntry, VfsResolver, add_interface_modules, choose_layout,
    file_submodule_base, join_in_order, modpath_dirs, names_nothing, parse_modpath,
    read_optional, read_to_arcstr, split_escaped, submodule_base,
};
use smallvec::SmallVec;
use std::{
    cell::RefCell,
    cmp::{Ordering, PartialEq, PartialOrd},
    fmt,
    ops::Deref,
    path::PathBuf,
    result,
    str::FromStr,
    sync::LazyLock,
};
use triomphe::Arc;

mod binop;
mod context;
pub mod declared;
pub mod format;
mod modpath;
mod ornament;
pub mod parser;
mod pattern;
pub mod print;
mod resolver;
#[doc(hidden)]
pub mod seq;
pub mod serialize;
#[cfg(test)]
mod test;

image_id!(ExprId);

static DEFAULT_ORIGIN: LazyLock<Arc<Origin>> =
    LazyLock::new(|| Arc::new(Origin::default()));

/// The expression a node built by the compiler, not from source, carries.
#[doc(hidden)]
pub static NOP: LazyLock<Arc<Expr>> = LazyLock::new(|| {
    let mut nop = Expr::default();
    nop.kind = ExprKind::Constant(Value::String(literal!("nop")));
    Arc::new(nop)
});

thread_local! {
    static ORIGIN: RefCell<Option<Arc<Origin>>> = RefCell::new(None);
}

/// The source the expressions built on this thread come from, while the
/// scope lives: a parse, a decode, a lowering. Scopes nest; outside every
/// scope an expression takes the default origin, never one another
/// context left behind on a shared thread.
pub(crate) struct OriginScope(Option<Arc<Origin>>);

impl OriginScope {
    pub(crate) fn enter(ori: Arc<Origin>) -> Self {
        OriginScope(ORIGIN.with_borrow_mut(|cur| cur.replace(ori)))
    }
}

impl Drop for OriginScope {
    fn drop(&mut self) {
        let outer = self.0.take();
        ORIGIN.with_borrow_mut(|cur| *cur = outer)
    }
}

pub(crate) fn get_origin() -> Arc<Origin> {
    ORIGIN.with_borrow(|ori| {
        ori.as_ref().cloned().unwrap_or_else(|| DEFAULT_ORIGIN.clone())
    })
}

/// No resolver has the module at `path`; `why` holds what each one
/// that looked reported.
#[derive(Debug)]
pub struct CouldNotResolve {
    pub path: ModPath,
    why: CompactString,
}

impl fmt::Display for CouldNotResolve {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        write!(f, "module {} could not be found{}", self.path, self.why)
    }
}

impl std::error::Error for CouldNotResolve {}

/// How a lambda parameter is passed.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum ArgKind {
    Positional,
    /// `#name`: by name, required.
    Labeled,
    /// `#name = e`: by name, `e` where a call omits it.
    Defaulted(Expr),
}

impl ArgKind {
    pub fn is_labeled(&self) -> bool {
        !matches!(self, Self::Positional)
    }

    pub fn default(&self) -> Option<&Expr> {
        match self {
            Self::Defaulted(e) => Some(e),
            Self::Positional | Self::Labeled => None,
        }
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct Arg {
    pub comments: ItemComments,
    pub kind: ArgKind,
    pub pattern: StructurePattern,
    pub constraint: Option<Type>,
    pub pos: WrittenAt,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct Doc(pub Option<ArcStr>);

/// A `#[name(args, ...)]` / `#[name]` attribute attached above an expression.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct Attr {
    pub name: ArcStr,
    pub args: Arc<[Expr]>,
}

/// What a parse keeps beside an interface's or a trait's syntax for the
/// formatter. Like an expression's comments it decides nothing: equal to
/// every other.
#[derive(Debug, Clone, Default)]
pub struct Aside<T>(T);

impl<T> PartialEq for Aside<T> {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl<T> Eq for Aside<T> {}

impl<T> std::hash::Hash for Aside<T> {
    fn hash<H: std::hash::Hasher>(&self, _: &mut H) {}
}

impl<T> PartialOrd for Aside<T> {
    fn partial_cmp(&self, _: &Self) -> Option<Ordering> {
        Some(Ordering::Equal)
    }
}

impl<T: netidx_core::pack::Pack> netidx_core::pack::Pack for Aside<T> {
    fn encoded_len(&self) -> usize {
        self.0.encoded_len()
    }

    fn encode(&self, buf: &mut impl bytes::BufMut) -> result::Result<(), PackError> {
        self.0.encode(buf)
    }

    fn decode(buf: &mut impl bytes::Buf) -> result::Result<Self, PackError> {
        Ok(Self(T::decode(buf)?))
    }
}

/// One own-line `//` comment of a list, its text verbatim.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct Comment {
    /// A blank line stands between this line and the one before it in its
    /// list; never set on a list's first line.
    pub spaced: bool,
    pub text: ArcStr,
}

impl Comment {
    pub fn line(text: ArcStr) -> Self {
        Self { spaced: false, text }
    }
}

/// The `//` lines above an interface item or a trait method, or below the
/// last of a list of them.
pub type Comments = Aside<Option<Arc<[Comment]>>>;

impl Comments {
    pub fn of(lines: impl ExactSizeIterator<Item = Comment>) -> Self {
        Self((lines.len() > 0).then(|| Arc::from_iter(lines)))
    }

    pub fn lines(&self) -> &[Comment] {
        self.0.as_deref().unwrap_or(&[])
    }
}

/// The `//` comment ending an interface item's or a trait method's line,
/// after its separator.
pub type Eol = Aside<Option<ArcStr>>;

impl Eol {
    pub fn new(comment: Option<ArcStr>) -> Self {
        Self(comment)
    }

    pub fn text(&self) -> Option<&ArcStr> {
        self.0.as_ref()
    }
}

#[derive(Debug, Clone, Default, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct ItemComments {
    pub above: Comments,
    pub eol: Eol,
}

/// The `//` comments and `#[..]` attributes an `Expr` carries: the lines
/// directly above it, and, as an item of a list, the comment ending its
/// last line and the lines below it when it is the list's last. Invisible
/// to `Expr` equality.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct Decorations {
    pub comments: Arc<[Comment]>,
    pub attrs: Arc<[Attr]>,
    /// The comment after the item and its separator, on the same line.
    pub eol: Option<ArcStr>,
    /// The own-line comments below the last item of a list, above what
    /// closes it.
    pub below: Arc<[Comment]>,
}

impl Default for Decorations {
    fn default() -> Self {
        Self {
            comments: Arc::from_iter([]),
            attrs: Arc::from_iter([]),
            eol: None,
            below: Arc::from_iter([]),
        }
    }
}

/// One accessor of a place, from the root outward.
pub enum PlaceAccess<'a> {
    Index(&'a Expr),
    Tuple(usize),
    Field(&'a Name),
    Key(&'a Expr),
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct TypeDefExpr {
    pub name: Name,
    pub params: Arc<[(ArcStr, Option<Type>)]>,
    pub body: TypeDefBody,
    pub notes: TypeNotes,
}

/// What a `type` definition says about its name.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum TypeDefBody {
    /// `type T = typ` — a transparent alias of its body
    Alias(Type),
    /// `type T = Abstract<rep>` — a nominal type whose values are minted
    /// only by its constructor `T(..)`; `type T;` — the same with no
    /// representation in Graphix (an interface hiding one, or Rust-backed)
    Abstract(Option<Type>),
}

/// `trait Name: Super { val m: fn(self, ..) -> T; val n: fn(self) -> U = |s|
/// ..; .. }`. A method's signature names the receiver as the type `self`;
/// a method with a `default` body is overridable, one without is
/// required.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct TraitExpr {
    pub name: Name,
    /// `#[sealed]` above the declaration: only the trait's own package
    /// implements it.
    pub sealed: bool,
    /// The traits after the name's `:`, with where each path was written:
    /// a type that implements this trait implements each of them.
    pub supers: Arc<[(ModPath, WrittenPath)]>,
    pub methods: Arc<[TraitMethod]>,
    pub below: Comments,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct TraitMethod {
    pub comments: Comments,
    pub eol: Eol,
    pub doc: Doc,
    /// What every implementation of the method must be (`#[pure]`,
    /// `#[sync]`): definition assertions its bodies inherit.
    pub attrs: Arc<[Attr]>,
    pub name: Name,
    pub typ: TypArc<FnType>,
    /// Index of the positional `self` parameter in `typ.args` — the
    /// argument whose type selects the implementation at a call; `None`
    /// for a method whose `self` is only its result, which no call
    /// dispatches.
    pub self_index: Option<usize>,
    pub default: Option<Expr>,
}

/// `impl<'a: C, ..> Trait for Target`, which alone is an interface's
/// declaration of an implementation. `params` are the declared type
/// variables (every one must occur in `target`), `constraints` their
/// bounds (a tvar may repeat under `'a: A + B`).
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct ImplHead {
    pub trait_name: ModPath,
    /// Where each segment of `trait_name` was written.
    pub trait_at: WrittenPath,
    pub params: Arc<[ArcStr]>,
    pub constraints: Arc<[(ArcStr, Type)]>,
    pub target: Type,
}

/// `impl<'a: C, ..> Trait for Target { let m = ..; .. }`: `methods` are
/// the `let` bindings supplying the trait's methods, none where the
/// body is left off (every method has a default).
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct ImplExpr {
    pub head: ImplHead,
    pub methods: Arc<[Expr]>,
    /// The `//` lines of a body that holds no method; below a method they
    /// are its own.
    pub below: Comments,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct BindSig {
    pub name: Name,
    pub typ: Type,
}

#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Pack)]
#[pack(unwrapped)]
pub enum UseCommentKind {
    Above,
    Eol,
    Below,
}

#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct UseComment {
    pub depth: u32,
    pub kind: UseCommentKind,
    pub line: Comment,
}

pub type UseComments = Aside<Option<Arc<[UseComment]>>>;

impl UseComments {
    pub fn of(lines: impl ExactSizeIterator<Item = UseComment>) -> Self {
        Self((lines.len() > 0).then(|| Arc::from_iter(lines)))
    }

    pub fn lines(&self) -> &[UseComment] {
        self.0.as_deref().unwrap_or(&[])
    }
}

/// One imported name in a `use` declaration: the path as written —
/// leading `self`/`super`/`package` keywords and a final `*` glob are
/// encoded as literal path segments (all four are reserved words, so
/// no real segment collides) — plus the optional `as` rename.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Hash, Pack)]
#[pack(unwrapped)]
pub struct UseItem {
    pub comments: UseComments,
    pub path: ModPath,
    pub rename: Option<Name>,
    /// Where each segment of `path` stands in the use tree.
    pub at: WrittenPath,
}

impl UseItem {
    /// The names of one use statement in the order every statement
    /// holds them, so that a printed statement reads back equal.
    pub fn sorted(names: impl IntoIterator<Item = UseItem>) -> Arc<[UseItem]> {
        let mut names: LPooled<Vec<UseItem>> = names.into_iter().collect();
        names.sort_by(print::cmp_use_items);
        if names.iter().any(|n| !n.comments.lines().is_empty()) {
            let mut comments: LPooled<Vec<LPooled<Vec<UseComment>>>> = LPooled::take();
            comments.extend(names.iter().map(|_| LPooled::take()));
            for name in names.iter() {
                for comment in name.comments.lines() {
                    let depth = comment.depth as usize
                        + (comment.kind != UseCommentKind::Below) as usize;
                    let at = names
                        .iter()
                        .position(|n| {
                            Path::parts(&n.path.0)
                                .take(depth)
                                .eq(Path::parts(&name.path.0).take(depth))
                        })
                        .unwrap();
                    comments[at].push(comment.clone());
                }
            }
            for (name, mut comments) in names.iter_mut().zip(comments.drain(..)) {
                for i in 0..comments.len() {
                    let depth = comments[i].depth;
                    if comments
                        .iter()
                        .filter(|c| c.depth == depth && c.kind == UseCommentKind::Eol)
                        .count()
                        > 1
                    {
                        for c in comments
                            .iter_mut()
                            .filter(|c| c.depth == depth && c.kind == UseCommentKind::Eol)
                        {
                            c.kind = UseCommentKind::Above;
                        }
                    }
                }
                comments.sort_by_key(|c| (c.depth, c.kind));
                name.comments = UseComments::of(comments.drain(..));
            }
        }
        Arc::from_iter(names.drain(..))
    }

    #[cfg(test)]
    pub fn plain(path: ModPath) -> Self {
        Self {
            path,
            rename: None,
            at: WrittenPath::default(),
            comments: UseComments::default(),
        }
    }

    /// The final segment is the glob marker.
    pub fn is_glob(&self) -> bool {
        Path::basename(&self.path.0) == Some("*")
    }

    /// The name this item binds: its rename, else its path's last
    /// segment; `None` for a glob, which binds any.
    pub fn bound_name(&self) -> Option<&str> {
        if self.is_glob() {
            return None;
        }
        match &self.rename {
            Some(n) => Some(n.as_str()),
            None => Path::basename(&self.path.0),
        }
    }
}

impl fmt::Display for UseItem {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match &self.rename {
            None => write!(f, "{}", self.path),
            Some(n) => write!(f, "{} as {n}", self.path),
        }
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum SigKind {
    TypeDef(TypeDefExpr),
    Trait(Arc<TraitExpr>),
    Impl(Arc<ImplHead>),
    Bind(BindSig),
    Module(Name),
    Use { reexport: bool, names: Arc<[UseItem]> },
}

#[derive(Debug, Clone)]
pub struct SigItem {
    pub comments: Comments,
    pub eol: Eol,
    pub doc: Doc,
    pub kind: SigKind,
    // where errors about the item point: excluded from equality, packed
    // as an expression's are (`serialize.rs`)
    pub pos: SourcePosition,
    pub ori: Arc<Origin>,
}

impl PartialEq for SigItem {
    fn eq(&self, other: &Self) -> bool {
        self.doc == other.doc && self.kind == other.kind
    }
}

impl PartialOrd for SigItem {
    fn partial_cmp(&self, other: &Self) -> Option<std::cmp::Ordering> {
        match self.doc.partial_cmp(&other.doc)? {
            std::cmp::Ordering::Equal => self.kind.partial_cmp(&other.kind),
            ord => Some(ord),
        }
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct Sig {
    pub items: Arc<[SigItem]>,
    pub toplevel: bool,
    pub below: Comments,
}

impl Deref for Sig {
    type Target = [SigItem];

    fn deref(&self) -> &Self::Target {
        &*self.items
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum ModuleKind {
    Dynamic { sig: Sig, source: Arc<Expr> },
    Resolved { exprs: Arc<[Expr]>, sig: Option<Sig>, from_interface: bool },
    Unresolved { from_interface: bool },
}

impl ModuleKind {
    /// Where a resolved module's body comes from: the origin of its first
    /// statement that is not one its interface added.
    pub fn implementation_origin(&self) -> Option<&Arc<Origin>> {
        let ModuleKind::Resolved { exprs, .. } = self else { return None };
        // CR claude for claude: [bug/low] This guesses the module's own file as the
        // first statement whose source does not end in `.gxi`. A statement spliced from
        // the interface carries the interface's real path, so when foo.gxi is a symlink
        // to a file with another extension (sigs/foo.v2) and a spliced item comes
        // first, the interface is taken for the implementation: every `mod sub;` of the
        // module, one written in foo.gx included, is looked for in sigs/foo/ instead of
        // foo/ and refused as not found. The load chain gets the wrong file too, and so
        // does the language server's go-to-definition on `mod foo` (`def_ori`, from
        // `body_ori` in the compiler). The resolver knows the implementation's origin
        // where it builds `ModuleKind::Resolved` (`resolve`, `RootFile::into_module`);
        // keep it there and return it, which removes the scan and the extension test.
        // Leave it out of equality and pack it as `SigItem::ori` is. probe:
        // design/review-2026-12-26/repro/t-resolver-interface-link-other-name.sh
        // (t-resolver-03)
        let is_interface = |o: &Origin| match &o.source {
            Source::File(p) => p.extension().is_some_and(|e| e == "gxi"),
            Source::Netidx(p) => p.ends_with(".gxi"),
            Source::Vfs(_) | Source::Program | Source::Unspecified => false,
        };
        exprs
            .iter()
            .map(|e| &e.ori)
            .find(|o| !matches!(o.source, Source::Unspecified) && !is_interface(o))
    }
}

/// A `seq` or `seqq` block.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct SeqExpr {
    pub kind: SeqKind,
    pub trigger: Option<SeqTrigger>,
    /// `abort(e)`: a fire of `e` during a run ends it
    pub abort: Option<Arc<Expr>>,
    pub body: Arc<[Expr]>,
}

/// How a `let` binding was declared: plain, recursive (`let rec`), or
/// mutable (`let mut`).
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Pack)]
#[pack(unwrapped)]
pub enum BindKind {
    Plain,
    Rec,
    Mut,
}

impl BindKind {
    pub fn is_rec(self) -> bool {
        matches!(self, Self::Rec)
    }

    pub fn is_mut(self) -> bool {
        matches!(self, Self::Mut)
    }
}

impl fmt::Display for BindKind {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Self::Plain => Ok(()),
            Self::Rec => f.write_str(" rec"),
            Self::Mut => f.write_str(" mut"),
        }
    }
}

/// How a `<-` connect targets its binding.
#[derive(Debug, Clone, Copy, PartialEq, Eq, PartialOrd, Ord, Pack)]
#[pack(unwrapped)]
pub enum ConnectKind {
    /// `name <- value`: direct write to a `let mut` binding.
    Direct,
    /// `*name <- value`: write through a `&mut` reference.
    Deref,
    /// Lowering-generated internal write to a seq machine cell.
    Internal,
}

impl ConnectKind {
    pub fn is_deref(self) -> bool {
        matches!(self, Self::Deref)
    }

    pub fn is_internal(self) -> bool {
        matches!(self, Self::Internal)
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct BindExpr {
    pub kind: BindKind,
    pub pattern: StructurePattern,
    pub typ: Option<Type>,
    pub value: Expr,
}

/// What starts a seq run: the expression whose fire enters the machine,
/// or `let pattern = expr`, which also names that fire's value inside
/// the body.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum SeqTrigger {
    Expr(Arc<Expr>),
    /// `let pattern[: typ] = value`; `rec` is refused at lowering
    Bind(Arc<BindExpr>),
}

impl SeqTrigger {
    pub fn expr(&self) -> &Expr {
        match self {
            SeqTrigger::Expr(e) => e,
            SeqTrigger::Bind(b) => &b.value,
        }
    }

    pub fn map(&self, f: impl FnOnce(&Expr) -> Expr) -> SeqTrigger {
        match self {
            SeqTrigger::Expr(e) => SeqTrigger::Expr(Arc::new(f(e))),
            SeqTrigger::Bind(b) => SeqTrigger::Bind(Arc::new(BindExpr {
                kind: b.kind,
                pattern: b.pattern.clone(),
                typ: b.typ.clone(),
                value: f(&b.value),
            })),
        }
    }
}

/// `seq` runs one trigger at a time and drops triggers that arrive
/// mid-run; `seqq` queues them with their captured values.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum SeqKind {
    Plain,
    /// `flush(e)`: an abort that also empties the queue
    Queued {
        flush: Option<Arc<Expr>>,
    },
    /// `on e { .. }`: a block clocked to its trigger's fires, with no
    /// machine (`expr/on.rs`, `design/on_blocks.md`)
    On,
    /// `fresh e { .. }`: a block that starts over at each fire of its
    /// trigger and runs live between (`expr/seq/fresh.rs`,
    /// `design/fresh_blocks.md`)
    Fresh,
}

impl SeqKind {
    pub fn queued(&self) -> bool {
        matches!(self, SeqKind::Queued { .. })
    }

    pub fn flush(&self) -> Option<&Arc<Expr>> {
        match self {
            SeqKind::Plain | SeqKind::On | SeqKind::Fresh => None,
            SeqKind::Queued { flush } => flush.as_ref(),
        }
    }

    /// The word that begins the block.
    pub fn keyword(&self) -> &'static str {
        match self {
            SeqKind::Plain => "seq",
            SeqKind::Queued { .. } => "seqq",
            SeqKind::On => "on",
            SeqKind::Fresh => "fresh",
        }
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct LambdaExpr {
    pub vargs_comments: ItemComments,
    pub below: Comments,
    pub args: Arc<[Arg]>,
    pub vargs: Option<Option<Type>>,
    pub rtype: Option<Type>,
    pub constraints: Arc<[(ArcStr, Type)]>,
    pub throws: Option<Type>,
    pub body: LambdaBody,
}

/// A lambda's body: an expression, or `'name`, a builtin.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum LambdaBody {
    Expr(Expr),
    Builtin(ArcStr),
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct CatchExpr {
    pub bind: Name,
    pub constraint: Option<Type>,
    pub handler: Arc<Expr>,
    pub role: CatchRole,
}

/// Who installed a catch: the program, or seq lowering, whose catches
/// run `action` once every error of a failure has arrived.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum CatchRole {
    User,
    /// A seq machine's handler, which rethrows before the action.
    Machine {
        action: Arc<Expr>,
        /// The machine's `abort(..)` event: a fired production requests
        /// the action without an error.
        manual: Option<Arc<Expr>>,
        /// The machine's step variable, written idle when it sleeps.
        pc: ArcStr,
        /// A `seqq`'s queue clock: a run a sleep aborted returns its
        /// queue's credit at the wake.
        clock: Option<ArcStr>,
    },
    /// A seq `try` body arm's jump to its `with` branch.
    Try {
        action: Arc<Expr>,
        /// The `with` body's cell: the first error delivered per failure
        /// is written to it, and the handler's throws join its type.
        capture: ArcStr,
    },
}

impl CatchRole {
    pub fn action(&self) -> Option<&Arc<Expr>> {
        match self {
            CatchRole::User => None,
            CatchRole::Machine { action, .. } | CatchRole::Try { action, .. } => {
                Some(action)
            }
        }
    }

    pub fn manual(&self) -> Option<&Arc<Expr>> {
        match self {
            CatchRole::Machine { manual, .. } => manual.as_ref(),
            CatchRole::User | CatchRole::Try { .. } => None,
        }
    }
}

/// `try { stmts } with(e[: T]) { stmts }` — a seq statement: an
/// error-triggered branch.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct TryWithExpr {
    pub body: Arc<[Expr]>,
    pub bind: Name,
    pub constraint: Option<Type>,
    pub handler: Arc<[Expr]>,
}

/// Compiler-generated: the machine a seq lowers to. `pc` reads the step
/// variable; a step enters when `pc` becomes its label. `id` is the seq's.
/// `scopes[i]` is the parent of lexical scope `i` (a try or with body's);
/// scope 0 is the machine's.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct SeqMachineExpr {
    pub id: ExprId,
    pub pc: Arc<Expr>,
    pub scopes: Arc<[u32]>,
    pub steps: Arc<[SeqStep]>,
    /// The outer variables a `seqq` body lends by `&mut`, which count as
    /// written by the run.
    pub lent: Arc<[ModPath]>,
}

/// One statement of a seq machine. `items` compile as one statement
/// list: any handlers, then `let <value> = ..` (the step completes on
/// its fire, a fired `true` for an `until`), then what completion
/// writes. `next` indexes the step that follows; `None` ends the run.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct SeqStep {
    pub label: ArcStr,
    pub scope: u32,
    pub until: bool,
    pub value: ArcStr,
    pub items: Arc<[Expr]>,
    pub next: Option<u32>,
}

/// Compiler-generated: a `seqq` capture of a variable its body reads,
/// `snapshot` from the queued request, or `live` where the analysis finds
/// that a step of machine `machine` writes it.
#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct SeqCaptureExpr {
    pub machine: ExprId,
    pub snapshot: Arc<Expr>,
    pub live: Arc<Expr>,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct StructWithExpr {
    pub source: Arc<Expr>,
    pub replace: Arc<[(ArcStr, Expr)]>,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct StructExpr {
    pub args: Arc<[(ArcStr, Expr)]>,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct ApplyExpr {
    pub args: Arc<[(Option<ArcStr>, Expr)]>,
    pub function: Arc<Expr>,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub struct SelectExpr {
    pub arg: Arc<Expr>,
    pub arms: Arc<[(Pattern, Expr)]>,
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Pack)]
#[pack(unwrapped)]
pub enum ExprKind {
    NoOp,
    Constant(Value),
    Module {
        name: Name,
        value: Arc<ModuleKind>,
    },
    ExplicitParens(Arc<Expr>),
    Block {
        exprs: Arc<[Expr]>,
    },
    Use {
        reexport: bool,
        names: Arc<[UseItem]>,
    },
    Bind(Arc<BindExpr>),
    Ref {
        name: ModPath,
    },
    Connect {
        name: ModPath,
        /// Where the target's name is written, past a `*`.
        at: WrittenAt,
        value: Arc<Expr>,
        kind: ConnectKind,
    },
    StringInterpolate {
        args: Arc<[Expr]>,
    },
    StructRef {
        source: Arc<Expr>,
        field: Name,
    },
    TupleRef {
        source: Arc<Expr>,
        field: usize,
    },
    ArrayRef {
        source: Arc<Expr>,
        i: Arc<Expr>,
    },
    ArraySlice {
        source: Arc<Expr>,
        start: Option<Arc<Expr>>,
        end: Option<Arc<Expr>>,
    },
    MapRef {
        source: Arc<Expr>,
        key: Arc<Expr>,
    },
    StructWith(StructWithExpr),
    Lambda(Arc<LambdaExpr>),
    /// `'name` alone: the builtin `name`, whose signature is the one its
    /// binding is declared with (a `val` of its module's interface).
    Builtin(ArcStr),
    TypeDef(Arc<TypeDefExpr>),
    Trait(Arc<TraitExpr>),
    Impl(Arc<ImplExpr>),
    TypeCast {
        expr: Arc<Expr>,
        typ: Arc<Type>,
    },
    Apply(ApplyExpr),
    /// `never<T>(args…)`: a value that never arrives, typed `T` where
    /// given and bottom otherwise; the arguments are kept live and
    /// consumed.
    Never {
        typ: Option<Arc<Type>>,
        args: Arc<[Expr]>,
    },
    Any {
        args: Arc<[Expr]>,
    },
    Array {
        args: Arc<[Expr]>,
    },
    List {
        args: Arc<[Expr]>,
    },
    Map {
        args: Arc<[(Expr, Expr)]>,
    },
    Tuple {
        args: Arc<[Expr]>,
    },
    Variant {
        tag: ArcStr,
        args: Arc<[Expr]>,
    },
    /// `T(v)` — the constructor of the abstract type at `name`
    Construct {
        name: ModPath,
        arg: Arc<Expr>,
    },
    Struct(StructExpr),
    Select(SelectExpr),
    /// `seq [trigger] { stmts }` — a straight-line ceremony lowered to a
    /// `SeqMachine` (`expr/seq.rs`, `node/seq_machine.rs`).
    Seq(Arc<SeqExpr>),
    /// `until expr` — wait until a bool level is true. Legal only as a
    /// seq step.
    Until(Arc<Expr>),
    /// `live(expr)` — in a seq step, `expr`'s variables read live where
    /// every other read is the step's entry snapshot. Legal only in a seq
    /// body.
    Live(Arc<Expr>),
    /// `await(e)`: a seq step that waits for the next event of `e`.
    Await(Arc<Expr>),
    /// `try { stmts } with(e) { stmts }` — legal only as a seq step.
    TryWith(Arc<TryWithExpr>),
    /// `arg?`. `written` is the operand as written when a seq lowering
    /// replaced `arg`: the text a `NullError` carries. Not a child.
    Qop {
        arg: Arc<Expr>,
        written: Option<Arc<Expr>>,
    },
    /// Compiler-generated forwarding; a nonthrowing region supplies bottom.
    Rethrow(Arc<Expr>),
    /// Compiler-generated sequence completion boundary.
    SeqGuard(Arc<Expr>),
    /// Compiler-generated: a fired production fails the enclosing seq
    /// machine's run.
    SeqAbort(Arc<Expr>),
    /// Compiler-generated: a call whose instance is built again, and
    /// born, at each fire of its argument (a `fresh` block).
    Fresh(Arc<Expr>),
    /// Compiler-generated: the `core::once(e)` an `await(e)` lowers to. Its
    /// machine owes it no fire of `e` from before the run it is in.
    SeqAwait(Arc<Expr>),
    SeqMachine(Arc<SeqMachineExpr>),
    SeqCapture(Arc<SeqCaptureExpr>),
    OrNever(Arc<Expr>),
    Catch(Arc<CatchExpr>),
    ByRef(Mutability, Arc<Expr>),
    Deref(Arc<Expr>),
    Neg(Arc<Expr>),
    /// `lhs op rhs`: every binary operator ([`BinOp`]).
    BinOp {
        op: BinOp,
        lhs: Arc<Expr>,
        rhs: Arc<Expr>,
    },
    Not {
        expr: Arc<Expr>,
    },
}

impl ExprKind {
    pub fn to_expr(self, pos: SourcePosition) -> Expr {
        Expr::new(self, pos)
    }

    /// An expression written nowhere.
    pub fn to_expr_nopos(self) -> Expr {
        Expr::new(self, Default::default())
    }

    /// The direct sub-expressions, in [`Expr::for_each_child`]'s order.
    pub fn for_each_child<'a>(&'a self, f: &mut impl FnMut(&'a Expr)) {
        use ExprKind::*;
        match self {
            NoOp | Constant(_) | Use { .. } | Ref { .. } | TypeDef(_) | Builtin(_) => (),
            Module { value, .. } => match &**value {
                ModuleKind::Resolved { exprs, .. } => exprs.iter().for_each(|e| f(e)),
                ModuleKind::Dynamic { sig, source } => {
                    for si in sig.items.iter() {
                        if let SigKind::Trait(t) = &si.kind {
                            for m in t.methods.iter() {
                                if let Some(d) = &m.default {
                                    f(d)
                                }
                            }
                        }
                    }
                    f(source)
                }
                ModuleKind::Unresolved { .. } => (),
            },
            ExplicitParens(x)
            | Qop { arg: x, .. }
            | Rethrow(x)
            | SeqGuard(x)
            | SeqAbort(x)
            | Fresh(x)
            | OrNever(x)
            | ByRef(_, x)
            | Deref(x)
            | Neg(x)
            | Until(x)
            | Live(x)
            | Await(x)
            | SeqAwait(x)
            | Not { expr: x }
            | Construct { arg: x, .. }
            | TypeCast { expr: x, .. }
            | Connect { value: x, .. }
            | StructRef { source: x, .. }
            | TupleRef { source: x, .. } => f(x),
            Block { exprs: xs }
            | StringInterpolate { args: xs }
            | Any { args: xs }
            | Never { args: xs, .. }
            | Array { args: xs }
            | List { args: xs }
            | Tuple { args: xs }
            | Variant { args: xs, .. } => xs.iter().for_each(|e| f(e)),
            Bind(b) => f(&b.value),
            ArrayRef { source, i } => {
                f(source);
                f(i);
            }
            ArraySlice { source, start, end } => {
                f(source);
                start.iter().for_each(|e| f(e));
                end.iter().for_each(|e| f(e));
            }
            MapRef { source, key } => {
                f(source);
                f(key);
            }
            Map { args } => args.iter().for_each(|(k, v)| {
                f(k);
                f(v);
            }),
            Struct(StructExpr { args }) => args.iter().for_each(|(_, e)| f(e)),
            StructWith(StructWithExpr { source, replace }) => {
                f(source);
                replace.iter().for_each(|(_, e)| f(e));
            }
            Apply(ApplyExpr { function, args }) => {
                f(function);
                args.iter().for_each(|(_, e)| f(e));
            }
            Lambda(l) => {
                for a in l.args.iter() {
                    if let Some(d) = a.kind.default() {
                        f(d);
                    }
                }
                if let LambdaBody::Expr(b) = &l.body {
                    f(b);
                }
            }
            Trait(t) => {
                t.methods.iter().for_each(|m| m.default.iter().for_each(|e| f(e)))
            }
            Impl(im) => im.methods.iter().for_each(|e| f(e)),
            Select(SelectExpr { arg, arms }) => {
                f(arg);
                for (p, e) in arms.iter() {
                    let Pattern {
                        guard,
                        type_predicate: _,
                        structure_predicate: _,
                        pos: _,
                        end: _,
                    } = p;
                    guard.iter().for_each(|g| f(g));
                    f(e);
                }
            }
            Catch(c) => {
                f(&c.handler);
                c.role.action().iter().for_each(|e| f(e));
                c.role.manual().iter().for_each(|e| f(e));
            }
            Seq(s) => {
                let SeqExpr { kind, trigger, abort, body } = &**s;
                trigger.iter().for_each(|t| f(t.expr()));
                abort.iter().for_each(|e| f(e));
                kind.flush().iter().for_each(|e| f(e));
                body.iter().for_each(|e| f(e));
            }
            TryWith(t) => {
                t.body.iter().for_each(|e| f(e));
                t.handler.iter().for_each(|e| f(e));
            }
            SeqMachine(m) => {
                f(&m.pc);
                for s in m.steps.iter() {
                    let SeqStep {
                        items,
                        label: _,
                        scope: _,
                        until: _,
                        value: _,
                        next: _,
                    } = s;
                    items.iter().for_each(|e| f(e))
                }
            }
            SeqCapture(c) => {
                f(&c.snapshot);
                f(&c.live)
            }
            BinOp { op: _, lhs, rhs } => {
                f(lhs);
                f(rhs);
            }
        }
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Default)]
pub enum Source {
    File(PathBuf),
    Netidx(Path),
    /// A module the VFS resolver served, by its full module path.
    Vfs(ArcStr),
    /// A program given as text, the text its `Origin` holds.
    Program,
    #[default]
    Unspecified,
}

/// A program to load: a file, a netidx path or text.
#[derive(Debug, Clone, PartialEq)]
pub enum Load {
    File(PathBuf),
    Netidx(Path),
    Text(ArcStr),
}

impl Load {
    /// The source of the origin a load makes.
    pub fn source(&self) -> Source {
        match self {
            Load::File(p) => Source::File(p.clone()),
            Load::Netidx(p) => Source::Netidx(p.clone()),
            Load::Text(_) => Source::Program,
        }
    }
}

/// Where the source is, as `in <source>` reads it; `Unspecified` says
/// nothing.
impl fmt::Display for Source {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        match self {
            Source::File(p) => write!(f, "file {}", p.display()),
            Source::Netidx(p) => write!(f, "netidx {p}"),
            Source::Vfs(m) => write!(f, "module {m}"),
            Source::Program => write!(f, "program"),
            Source::Unspecified => write!(f, "expr"),
        }
    }
}

impl Source {
    pub fn is_file(&self) -> bool {
        match self {
            Self::File(_) => true,
            Self::Netidx(_) | Self::Vfs(_) | Self::Program | Self::Unspecified => false,
        }
    }

    pub fn to_value(&self) -> Value {
        match self {
            Self::File(pb) => {
                let s = pb.as_os_str().to_string_lossy();
                rep::make_variant(literal!("File"), [Value::from(ArcStr::from(s))])
            }
            Self::Netidx(p) => {
                rep::make_variant(literal!("Netidx"), [Value::from(p.clone())])
            }
            Self::Vfs(s) => rep::make_variant(literal!("Vfs"), [Value::from(s.clone())]),
            Self::Program => rep::make_variant(literal!("Program"), []),
            Self::Unspecified => rep::make_variant(literal!("Unspecified"), []),
        }
    }
}

#[derive(Debug, Clone, PartialEq, PartialOrd, Default)]
pub struct Origin {
    pub parent: Option<Arc<Origin>>,
    pub source: Source,
    pub text: ArcStr,
    /// Which load of its source this is: 0 for one a session makes once
    /// (its root, its program), a number of the session's own for one it
    /// may make again (a REPL input, a `load`, a check, a dynamic
    /// module's source), and a module a resolver serves its parent's.
    pub load: u32,
    tag: SourceTag,
}

impl Drop for Origin {
    fn drop(&mut self) {
        let mut cur = self.parent.take();
        while let Some(arc) = cur {
            match Arc::try_unwrap(arc) {
                Ok(mut inner) => cur = inner.parent.take(),
                Err(_) => break,
            }
        }
    }
}

/// The tag a scope a source's expression opens carries
/// ([`crate::place_component`]), computed once: it decides nothing
/// `Origin`'s comparisons see.
#[derive(Clone, Default)]
struct SourceTag(std::sync::OnceLock<u64>);

impl fmt::Debug for SourceTag {
    fn fmt(&self, _: &mut fmt::Formatter<'_>) -> fmt::Result {
        Ok(())
    }
}

impl PartialEq for SourceTag {
    fn eq(&self, _: &Self) -> bool {
        true
    }
}

impl PartialOrd for SourceTag {
    fn partial_cmp(&self, _: &Self) -> Option<std::cmp::Ordering> {
        Some(std::cmp::Ordering::Equal)
    }
}

impl fmt::Display for Origin {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        let flags = PRINT_FLAGS.with(|f| f.get());
        let write = |f: &mut fmt::Formatter<'_>, o: &Origin| {
            write!(f, "{}", o.source)?;
            match o.source {
                Source::Unspecified if !flags.contains(PrintFlag::NoSource) => {
                    write!(f, " {}", o.text)
                }
                _ => Ok(()),
            }
        };
        write!(f, "in ")?;
        write(f, self)?;
        if !flags.contains(PrintFlag::NoParents) {
            let mut p = &self.parent;
            while let Some(parent) = p {
                write!(f, "\n    included from ")?;
                write(f, parent)?;
                p = &parent.parent;
            }
        }
        Ok(())
    }
}

impl Origin {
    /// The value an `ErrChain` link carries. Only a snippet from nowhere in
    /// particular carries its text, which is what names it; a program, a
    /// file, a netidx path or an embedded module does not: every link of
    /// every chain would hold it, and an error a program hands on (an
    /// http reply) would carry it out.
    pub fn to_value(&self) -> Value {
        let p = Value::from(self.parent.as_ref().map(|p| p.to_value()));
        let text = match self.source {
            Source::Unspecified => self.text.clone(),
            Source::Program | Source::File(_) | Source::Netidx(_) | Source::Vfs(_) => {
                ArcStr::new()
            }
        };
        rep::structure([
            (literal!("parent"), p),
            (literal!("source"), self.source.to_value()),
            (literal!("text"), Value::from(text)),
        ])
    }

    /// The origin of source text that came from nowhere in particular.
    pub fn unspecified(s: &str) -> Self {
        Self::new(None, Source::Unspecified, ArcStr::from(s))
    }

    /// The origin of `text` from `source`, part of its parent's load (a
    /// unit a resolver serves is loaded with what loads it), else its
    /// source's first load.
    pub fn new(parent: Option<Arc<Origin>>, source: Source, text: ArcStr) -> Self {
        let load = parent.as_ref().map_or(0, |p| p.load);
        Self { parent, source, text, load, tag: SourceTag::default() }
    }

    /// This origin as the session's load number `load` of its source.
    pub fn loaded(mut self, load: u32) -> Self {
        self.load = load;
        self.tag = SourceTag::default();
        self
    }

    /// The source's identity in a scope name: its kind and name, its
    /// text and its load, hashed by a fixed hasher, so a cold compile and
    /// a restored image of the same source name its scopes alike.
    pub fn tag(&self) -> u64 {
        *self.tag.0.get_or_init(|| {
            use std::hash::{DefaultHasher, Hash, Hasher};
            let mut h = DefaultHasher::new();
            match &self.source {
                Source::File(p) => (0u8, p).hash(&mut h),
                Source::Netidx(p) => (1u8, &**p).hash(&mut h),
                Source::Vfs(p) => (2u8, p.as_str()).hash(&mut h),
                Source::Program => 3u8.hash(&mut h),
                Source::Unspecified => 4u8.hash(&mut h),
            }
            self.load.hash(&mut h);
            self.text.as_str().hash(&mut h);
            h.finish()
        })
    }
}

/// Where in its source something was written, for the IDE and the
/// formatter. It never decides anything: every `WrittenAt` is equal to
/// every other, hashes to nothing and packs to nothing, so a type that
/// holds one derives its own comparisons as if it did not. So
/// `at == WrittenAt::NOWHERE` is always true: ask [`WrittenAt::get`].
#[derive(Debug, Clone, Copy)]
pub struct WrittenAt(pub SourcePosition);

impl Default for WrittenAt {
    fn default() -> Self {
        Self::NOWHERE
    }
}

impl WrittenAt {
    /// Not written: built by the compiler.
    pub const NOWHERE: Self = Self(SourcePosition { line: 0, column: 0 });

    /// Where it was written; `None` for what the compiler built or
    /// unpacked.
    pub fn get(&self) -> Option<SourcePosition> {
        (self.0 != Self::NOWHERE.0).then_some(self.0)
    }

    /// The key that sorts things into the order they were written in;
    /// what was never written sorts first.
    pub fn order(&self) -> (i32, i32) {
        (self.0.line, self.0.column)
    }
}

/// Comparisons, hash and codec for metadata of how the author wrote
/// something: equal to every other, hashes to nothing, packs to nothing
/// and decodes to its default.
macro_rules! decides_nothing {
    ($t:ty) => {
        impl PartialEq for $t {
            fn eq(&self, _: &Self) -> bool {
                true
            }
        }

        impl Eq for $t {}

        impl PartialOrd for $t {
            fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
                Some(self.cmp(other))
            }
        }

        impl Ord for $t {
            fn cmp(&self, _: &Self) -> Ordering {
                Ordering::Equal
            }
        }

        impl std::hash::Hash for $t {
            fn hash<H: std::hash::Hasher>(&self, _: &mut H) {}
        }

        impl netidx_core::pack::Pack for $t {
            fn encoded_len(&self) -> usize {
                0
            }

            fn encode(
                &self,
                _: &mut impl bytes::BufMut,
            ) -> result::Result<(), PackError> {
                Ok(())
            }

            fn decode(_: &mut impl bytes::Buf) -> result::Result<Self, PackError> {
                Ok(Self::default())
            }
        }
    };
}

decides_nothing!(WrittenAt);

/// Where each segment of a path was written. Like [`WrittenAt`], it
/// decides nothing: equal to every other, hashes and packs to nothing.
#[derive(Debug, Clone, Default)]
pub struct WrittenPath(pub SmallVec<[SourcePosition; 4]>);

decides_nothing!(WrittenPath);

/// How a literal in a pattern was written in source: a string's delimiters
/// or an integer's radix. Like [`WrittenAt`], it decides nothing: equal to
/// every other, hashes and packs to nothing.
#[derive(Debug, Clone, Copy, Default)]
pub struct WrittenForm {
    pub str_form: StrForm,
    pub radix: IntRadix,
}

impl WrittenForm {
    pub(crate) fn str_form(str_form: StrForm) -> Self {
        Self { str_form, radix: IntRadix::Decimal }
    }

    pub(crate) fn radix(radix: IntRadix) -> Self {
        Self { str_form: StrForm::Quoted, radix }
    }
}

decides_nothing!(WrittenForm);

/// The comments a type definition keeps beside one field of a struct type
/// or one member of a union, written at `at`: the lines above it, the one
/// ending its line and, under a list's last, the lines below.
#[derive(Debug, Clone)]
pub struct TypeNote {
    pub at: SourcePosition,
    pub comments: ItemComments,
    pub below: Comments,
}

/// A type definition's [`TypeNote`]s, sorted by where each field or member
/// was written. Like [`WrittenAt`], what it keys on, it decides nothing:
/// equal to every other, hashes and packs to nothing.
#[derive(Debug, Clone, Default)]
pub struct TypeNotes(Option<Arc<[TypeNote]>>);

decides_nothing!(TypeNotes);

impl TypeNotes {
    pub fn of(notes: &mut Vec<TypeNote>) -> Self {
        notes.sort_by_key(|n| (n.at.line, n.at.column));
        Self((!notes.is_empty()).then(|| Arc::from_iter(notes.drain(..))))
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_none()
    }

    /// The note on the field or member written at `at`.
    pub fn at(&self, at: SourcePosition) -> Option<&TypeNote> {
        let notes = self.0.as_deref()?;
        let key = (at.line, at.column);
        notes
            .binary_search_by_key(&key, |n| (n.at.line, n.at.column))
            .ok()
            .map(|i| &notes[i])
    }

    /// Each field and member of `t` a note can describe, in canonical
    /// order, with its note.
    pub fn each_in<'a>(&'a self, t: &Type, f: &mut impl FnMut(Option<&'a TypeNote>)) {
        noted_items(t, &mut |at| f(self.at(at)))
    }

    /// Whether a note describes a field or a member of `t`.
    pub fn any_in(&self, t: &Type) -> bool {
        let mut any = false;
        if !self.is_empty() {
            self.each_in(t, &mut |n| any |= n.is_some())
        }
        any
    }
}

/// Where each field and member of `t` that a [`TypeNote`] can describe
/// was written, in canonical order: a struct type's fields and a union's
/// variants and named types, through the fields' types and the members.
pub(crate) fn noted_items(t: &Type, f: &mut impl FnMut(SourcePosition)) {
    crate::stack::ensure_sufficient(|| match t {
        Type::Struct(fields) => {
            for (_, t, at) in fields.iter() {
                if let Some(at) = at.get() {
                    f(at)
                }
                noted_items(t, f)
            }
        }
        Type::Set(members) => {
            for m in members.iter() {
                if let Some(at) = m.written_at() {
                    f(at)
                }
                noted_items(m, f)
            }
        }
        _ => (),
    })
}

/// A name where it is declared or selected: the identifier and where it
/// was written. A `Name` is its identifier to every comparison, hash
/// and syntax encoding (see [`WrittenAt`]); under an image session its
/// written position travels with it so restored definitions report the
/// same positions.
#[derive(Debug, Clone, PartialEq, Eq, PartialOrd, Ord, Hash)]
pub struct Name {
    pub name: ArcStr,
    pub at: WrittenAt,
}

impl Name {
    pub fn written(name: ArcStr, at: SourcePosition) -> Self {
        Self { name, at: WrittenAt(at) }
    }

    /// Where the name was written, else `enclosing` for a name the
    /// compiler built or unpacked.
    pub fn pos_or(&self, enclosing: SourcePosition) -> SourcePosition {
        self.at.get().unwrap_or(enclosing)
    }
}

impl<T: Into<ArcStr>> From<T> for Name {
    fn from(name: T) -> Self {
        Self { name: name.into(), at: WrittenAt::NOWHERE }
    }
}

impl Deref for Name {
    type Target = ArcStr;

    fn deref(&self) -> &ArcStr {
        &self.name
    }
}

impl AsRef<str> for Name {
    fn as_ref(&self) -> &str {
        &self.name
    }
}

impl std::borrow::Borrow<str> for Name {
    fn borrow(&self) -> &str {
        &self.name
    }
}

impl fmt::Display for Name {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        fmt::Display::fmt(&self.name, f)
    }
}

impl PartialEq<str> for Name {
    fn eq(&self, other: &str) -> bool {
        &*self.name == other
    }
}

impl netidx_core::pack::Pack for Name {
    fn encoded_len(&self) -> usize {
        self.name.encoded_len()
            + match crate::image::is_encoding() {
                false => 0,
                true => crate::image::pos_len(&self.at.0),
            }
    }

    fn encode(&self, buf: &mut impl bytes::BufMut) -> result::Result<(), PackError> {
        self.name.encode(buf)?;
        if crate::image::is_encoding() {
            crate::image::pos_encode(&self.at.0, buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl bytes::Buf) -> result::Result<Self, PackError> {
        let name = ArcStr::decode(buf)?;
        let at = match crate::image::is_decoding() {
            false => WrittenAt::NOWHERE,
            true => WrittenAt(crate::image::pos_decode(buf)?),
        };
        Ok(Self { name, at })
    }
}

/// The delimiters a string literal was written between.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum StrForm {
    /// `"text [splice]"`
    #[default]
    Quoted,
    /// `r"text"`, `r#"text"#`
    Raw,
    /// `"""text \[splice]"""`
    Template,
    /// the text between an interpolation's splices, which has no
    /// delimiters of its own: what tells it from a spliced string
    Text,
}

/// The radix an integer literal was written in.
#[derive(Debug, Clone, Copy, PartialEq, Eq, Default)]
pub enum IntRadix {
    #[default]
    Decimal,
    Hex,
    Octal,
    Binary,
}

pub(crate) fn is_int_value(v: &Value) -> bool {
    matches!(
        v,
        Value::U8(_)
            | Value::I8(_)
            | Value::U16(_)
            | Value::I16(_)
            | Value::U32(_)
            | Value::I32(_)
            | Value::U64(_)
            | Value::I64(_)
            | Value::V32(_)
            | Value::V64(_)
            | Value::Z32(_)
            | Value::Z64(_)
    )
}

#[derive(Clone)]
pub struct Expr {
    pub id: ExprId,
    pub ori: Arc<Origin>,
    pub pos: SourcePosition,
    pub kind: ExprKind,
    /// Comments/attributes on their own line directly above this
    /// expression. `None` unless the expression was decorated; not
    /// compared by equality.
    pub dec: Option<Arc<Decorations>>,
    /// How a string literal was delimited, so that it prints as written;
    /// not compared by equality, and not part of the packed form.
    pub str_form: StrForm,
    /// The radix an integer literal was written in, so that it prints as
    /// written under `PrintFlag::AsWritten`; not compared by equality, and
    /// not part of the packed form.
    pub radix: IntRadix,
    /// Where the expression's text ends (exclusive), if it was parsed.
    pub end: WrittenAt,
}

/// Field drop glue runs after `drop` returns and cannot be stack-guarded,
/// so `kind` is taken out and dropped under the guard here; the glue then
/// drops a trivial `NoOp`.
impl Drop for Expr {
    fn drop(&mut self) {
        let kind = std::mem::replace(&mut self.kind, ExprKind::NoOp);
        crate::stack::ensure_sufficient(move || drop(kind))
    }
}

impl fmt::Debug for Expr {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        crate::stack::ensure_sufficient(|| write!(f, "{:?}", self.kind))
    }
}

impl fmt::Display for Expr {
    fn fmt(&self, f: &mut fmt::Formatter) -> fmt::Result {
        print::write_leading_flat(f, &self.dec)?;
        // Printing descends the whole tree, including arbitrary user
        // subexpressions on error paths.
        crate::stack::ensure_sufficient(|| write!(f, "{}", print::Bare(self)))
    }
}

impl PrettyDisplay for Expr {
    fn decorated(&self) -> bool {
        print::decorated(self)
    }

    fn fmt_pretty_inner(&self, buf: &mut PrettyBuf) -> fmt::Result {
        print::write_leading(buf, &self.dec)?;
        print::Bare(self).fmt_pretty(buf)
    }
}

impl PartialOrd for Expr {
    fn partial_cmp(&self, rhs: &Expr) -> Option<Ordering> {
        crate::stack::ensure_sufficient(|| self.kind.partial_cmp(&rhs.kind))
    }
}

impl PartialEq for Expr {
    fn eq(&self, rhs: &Expr) -> bool {
        crate::stack::ensure_sufficient(|| self.kind.eq(&rhs.kind))
    }
}

impl Expr {
    /// Whether the expression reads a name a lowering made, at any depth.
    pub fn reads_lowered(&self) -> bool {
        match &self.kind {
            ExprKind::Ref { name } => {
                Path::basename(&name.0).is_some_and(crate::is_lowered)
            }
            _ => crate::stack::ensure_sufficient(|| {
                let mut found = false;
                self.for_each_child(&mut |c| found = found || c.reads_lowered());
                found
            }),
        }
    }

    /// Whether a lowering built this expression: it binds, declares or
    /// writes a lowered name ([`crate::is_lowered`]), it is of a kind only
    /// the compiler builds, or it is a block that opens with one of those.
    pub fn is_lowered(&self) -> bool {
        match &self.kind {
            ExprKind::Bind(b) => {
                let mut lowered = false;
                b.pattern.with_names(&mut |n| lowered |= crate::is_lowered(n));
                lowered
            }
            ExprKind::Lambda(l) => {
                l.constraints.iter().any(|(name, _)| crate::is_lowered(name))
                    || l.args.iter().any(|a| {
                        let mut lowered = false;
                        a.pattern.with_names(&mut |n| lowered |= crate::is_lowered(n));
                        lowered
                    })
            }
            ExprKind::Connect { name, .. } => {
                Path::basename(&name.0).is_some_and(crate::is_lowered)
            }
            ExprKind::SeqMachine(_)
            | ExprKind::SeqGuard(_)
            | ExprKind::SeqAbort(_)
            | ExprKind::Fresh(_)
            | ExprKind::SeqAwait(_)
            | ExprKind::SeqCapture(_)
            | ExprKind::Rethrow(_) => true,
            ExprKind::Block { exprs } => exprs.first().is_some_and(Expr::is_lowered),
            _ => false,
        }
    }

    /// Whether a lowered name is read, bound or written anywhere in this
    /// expression.
    pub fn mentions_lowered(&self) -> bool {
        crate::stack::ensure_sufficient(|| {
            let here = match &self.kind {
                ExprKind::Ref { name } => {
                    Path::basename(&name.0).is_some_and(crate::is_lowered)
                }
                _ => self.is_lowered(),
            };
            let mut found = here;
            if !found {
                self.for_each_child(&mut |c| found = found || c.mentions_lowered());
            }
            found
        })
    }

    /// The value this expression writes when it is a literal: a constant,
    /// or an array, list, map, tuple, struct or variant of literals.
    pub fn literal_value(&self) -> Option<Value> {
        fn all(args: &[Expr]) -> Option<LPooled<Vec<Value>>> {
            let mut vals: LPooled<Vec<Value>> = LPooled::take();
            for a in args {
                vals.push(a.literal_value()?)
            }
            Some(vals)
        }
        crate::stack::ensure_sufficient(|| match &self.kind {
            ExprKind::Constant(v) => Some(v.clone()),
            ExprKind::ExplicitParens(e) => e.literal_value(),
            ExprKind::Array { args } => {
                Some(Value::Array(ValArray::from_iter_exact(all(args)?.drain(..))))
            }
            ExprKind::List { args } => Some(list::from_iter(all(args)?.drain(..))),
            ExprKind::Tuple { args } => Some(rep::tuple(all(args)?.drain(..))),
            ExprKind::Variant { tag, args } => {
                Some(rep::make_variant(tag.clone(), all(args)?.drain(..)))
            }
            ExprKind::Struct(StructExpr { args }) => {
                let mut fields: LPooled<Vec<(ArcStr, Value)>> = LPooled::take();
                for (name, e) in args.iter() {
                    fields.push((name.clone(), e.literal_value()?))
                }
                fields.sort_unstable_by(|a, b| a.0.cmp(&b.0));
                Some(rep::structure(fields.drain(..)))
            }
            ExprKind::Map { args } => {
                let mut map = netidx_value::Map::new();
                for (k, v) in args.iter() {
                    map.insert_cow(k.literal_value()?, v.literal_value()?);
                }
                Some(Value::Map(map))
            }
            _ => None,
        })
    }

    /// Record where the expression's text ends. The first writer is the
    /// parser nearest the node, so it wins.
    pub fn ending(mut self, end: SourcePosition) -> Self {
        if self.end.get().is_none() {
            self.end = WrittenAt(end);
        }
        self
    }

    /// Whether `other` is a clone of this expression: the same id,
    /// origin and position over equal syntax, and every node under it the
    /// same id with the same decorations, which equality does not see.
    pub(crate) fn same_tree(&self, other: &Expr) -> bool {
        fn same_marks(a: &Expr, b: &Expr) -> bool {
            std::ptr::eq(a, b)
                || (a.id == b.id
                    && a.dec == b.dec
                    && crate::stack::ensure_sufficient(|| {
                        let mut ac: SmallVec<[&Expr; 8]> = SmallVec::new();
                        let mut bc: SmallVec<[&Expr; 8]> = SmallVec::new();
                        a.for_each_child(&mut |c| ac.push(c));
                        b.for_each_child(&mut |c| bc.push(c));
                        ac.len() == bc.len()
                            && ac.iter().zip(bc.iter()).all(|(a, b)| same_marks(a, b))
                    }))
        }
        self.id == other.id
            && self.pos == other.pos
            && Arc::ptr_eq(&self.ori, &other.ori)
            && self.kind == other.kind
            && same_marks(self, other)
    }
}

impl Eq for Expr {}

impl Default for Expr {
    fn default() -> Self {
        let mut e = ExprKind::Constant(Value::Null).to_expr(Default::default());
        e.ori = DEFAULT_ORIGIN.clone();
        e
    }
}

impl FromStr for Expr {
    type Err = anyhow::Error;

    fn from_str(s: &str) -> result::Result<Self, Self::Err> {
        parser::parse_one(s)
    }
}

impl Expr {
    /// This string literal, recorded as written between `form`'s delimiters.
    pub(crate) fn written_as(mut self, form: StrForm) -> Self {
        self.str_form = form;
        self
    }

    /// This integer literal, recorded as written in `radix`.
    pub(crate) fn with_radix(mut self, radix: IntRadix) -> Self {
        self.radix = radix;
        self
    }

    pub fn new(kind: ExprKind, pos: SourcePosition) -> Self {
        Expr {
            id: ExprId::new(),
            ori: get_origin(),
            pos,
            kind,
            dec: None,
            str_form: Default::default(),
            radix: Default::default(),
            end: Default::default(),
        }
    }

    /// This expression without its grouping parentheses.
    pub fn unparen(&self) -> &Expr {
        let mut e = self;
        while let ExprKind::ExplicitParens(inner) = &e.kind {
            e = inner;
        }
        e
    }

    /// This expression as a place: the expression it is reached from
    /// (a variable or a dereference) and the accessors from there, root
    /// first, grouping parentheses removed at every step. A bare
    /// variable is a place with no accessors; anything else is none.
    pub fn place(&self) -> Option<(&Expr, SmallVec<[PlaceAccess<'_>; 4]>)> {
        let mut steps: SmallVec<[PlaceAccess<'_>; 4]> = SmallVec::new();
        let mut cur = self.unparen();
        loop {
            cur = match &cur.kind {
                ExprKind::ArrayRef { source, i } => {
                    steps.push(PlaceAccess::Index(i));
                    source.unparen()
                }
                ExprKind::TupleRef { source, field } => {
                    steps.push(PlaceAccess::Tuple(*field));
                    source.unparen()
                }
                ExprKind::StructRef { source, field } => {
                    steps.push(PlaceAccess::Field(field));
                    source.unparen()
                }
                ExprKind::MapRef { source, key } => {
                    steps.push(PlaceAccess::Key(key));
                    source.unparen()
                }
                ExprKind::Ref { .. } | ExprKind::Deref(_) => {
                    steps.reverse();
                    return Some((cur, steps));
                }
                _ => return None,
            }
        }
    }

    /// This expression with `kind` in place of its own, under a fresh id.
    pub fn with_kind(&self, kind: ExprKind) -> Self {
        let mut e = self.rekind(kind);
        e.id = ExprId::new();
        e
    }

    /// This expression with `kind` in place of its own, keeping its id.
    pub fn rekind(&self, kind: ExprKind) -> Self {
        Expr {
            id: self.id,
            ori: self.ori.clone(),
            pos: self.pos,
            kind,
            dec: self.dec.clone(),
            str_form: self.str_form,
            radix: self.radix,
            end: self.end,
        }
    }

    /// A compiler-built expression standing at `at`'s origin and position,
    /// undecorated and with no written end.
    #[doc(hidden)]
    pub fn synth(at: &Expr, kind: ExprKind) -> Self {
        Expr {
            id: ExprId::new(),
            ori: at.ori.clone(),
            pos: at.pos,
            kind,
            dec: None,
            str_form: Default::default(),
            radix: Default::default(),
            end: Default::default(),
        }
    }

    /// fold over self and all of self's sub expressions
    pub fn fold<T, F: FnMut(T, &Self) -> T>(&self, init: T, f: &mut F) -> T {
        crate::stack::ensure_sufficient(|| self.fold_inner(init, f))
    }

    fn fold_inner<T, F: FnMut(T, &Self) -> T>(&self, init: T, f: &mut F) -> T {
        let mut acc = Some(f(init, self));
        self.for_each_child(&mut |c| {
            let v = acc.take().unwrap();
            acc = Some(c.fold(v, f));
        });
        acc.unwrap()
    }

    /// Visit each direct sub-expression in the one canonical child order,
    /// shared by `fold` and, in agreement (a test holds them to it),
    /// `map_children`.
    pub fn for_each_child<'a>(&'a self, f: &mut impl FnMut(&'a Expr)) {
        self.kind.for_each_child(f)
    }
    /// This node rebuilt with each direct sub-expression replaced by
    /// `f(child)`, in `for_each_child`'s order, with a fresh id.
    pub fn map_children(&self, f: &mut impl FnMut(&Expr) -> Expr) -> Expr {
        use ExprKind::*;
        let a = |f: &mut dyn FnMut(&Expr) -> Expr, x: &Arc<Expr>| Arc::new(f(x));
        let xs = |f: &mut dyn FnMut(&Expr) -> Expr, xs: &Arc<[Expr]>| {
            Arc::from_iter(xs.iter().map(|x| f(x)))
        };
        let kind = match &self.kind {
            NoOp | Constant(_) | Use { .. } | Ref { .. } | TypeDef(_) | Builtin(_) => {
                self.kind.clone()
            }
            Module { name, value } => match &**value {
                ModuleKind::Unresolved { .. } => self.kind.clone(),
                ModuleKind::Resolved { exprs, sig, from_interface } => Module {
                    name: name.clone(),
                    value: Arc::new(ModuleKind::Resolved {
                        exprs: xs(f, exprs),
                        sig: sig.clone(),
                        from_interface: *from_interface,
                    }),
                },
                ModuleKind::Dynamic { sig, source } => {
                    let mut changed = false;
                    let mut items: LPooled<Vec<SigItem>> = sig
                        .items
                        .iter()
                        .map(|si| match &si.kind {
                            SigKind::Trait(t)
                                if t.methods.iter().any(|m| m.default.is_some()) =>
                            {
                                changed = true;
                                let methods = Arc::from_iter(t.methods.iter().map(|m| {
                                    let default = m.default.as_ref().map(|d| f(d));
                                    TraitMethod { default, ..m.clone() }
                                }));
                                SigItem {
                                    kind: SigKind::Trait(Arc::new(TraitExpr {
                                        methods,
                                        ..(**t).clone()
                                    })),
                                    ..si.clone()
                                }
                            }
                            _ => si.clone(),
                        })
                        .collect();
                    let sig = if changed {
                        Sig {
                            items: Arc::from_iter(items.drain(..)),
                            toplevel: sig.toplevel,
                            below: sig.below.clone(),
                        }
                    } else {
                        sig.clone()
                    };
                    Module {
                        name: name.clone(),
                        value: Arc::new(ModuleKind::Dynamic {
                            sig,
                            source: a(f, source),
                        }),
                    }
                }
            },
            ExplicitParens(x) => ExplicitParens(a(f, x)),
            Qop { arg, written } => Qop { arg: a(f, arg), written: written.clone() },
            Rethrow(x) => Rethrow(a(f, x)),
            SeqGuard(x) => SeqGuard(a(f, x)),
            SeqAbort(x) => SeqAbort(a(f, x)),
            Fresh(x) => Fresh(a(f, x)),
            OrNever(x) => OrNever(a(f, x)),
            ByRef(m, x) => ByRef(*m, a(f, x)),
            Deref(x) => Deref(a(f, x)),
            Neg(x) => Neg(a(f, x)),
            Until(x) => Until(a(f, x)),
            Live(x) => Live(a(f, x)),
            Await(x) => Await(a(f, x)),
            SeqAwait(x) => SeqAwait(a(f, x)),
            Not { expr } => Not { expr: a(f, expr) },
            Construct { name, arg } => Construct { name: name.clone(), arg: a(f, arg) },
            TypeCast { expr, typ } => TypeCast { expr: a(f, expr), typ: typ.clone() },
            Connect { name, at, value, kind } => {
                Connect { name: name.clone(), at: *at, value: a(f, value), kind: *kind }
            }
            StructRef { source, field } => {
                StructRef { source: a(f, source), field: field.clone() }
            }
            TupleRef { source, field } => {
                TupleRef { source: a(f, source), field: *field }
            }
            Block { exprs } => Block { exprs: xs(f, exprs) },
            StringInterpolate { args } => StringInterpolate { args: xs(f, args) },
            Any { args } => Any { args: xs(f, args) },
            Never { typ, args } => Never { typ: typ.clone(), args: xs(f, args) },
            Array { args } => Array { args: xs(f, args) },
            List { args } => List { args: xs(f, args) },
            Tuple { args } => Tuple { args: xs(f, args) },
            Variant { tag, args } => Variant { tag: tag.clone(), args: xs(f, args) },
            Bind(b) => Bind(Arc::new(BindExpr {
                kind: b.kind,
                pattern: b.pattern.clone(),
                typ: b.typ.clone(),
                value: f(&b.value),
            })),
            ArrayRef { source, i } => ArrayRef { source: a(f, source), i: a(f, i) },
            ArraySlice { source, start, end } => ArraySlice {
                source: a(f, source),
                start: start.as_ref().map(|e| a(f, e)),
                end: end.as_ref().map(|e| a(f, e)),
            },
            MapRef { source, key } => MapRef { source: a(f, source), key: a(f, key) },
            Map { args } => {
                Map { args: Arc::from_iter(args.iter().map(|(k, v)| (f(k), f(v)))) }
            }
            Struct(StructExpr { args }) => Struct(StructExpr {
                args: Arc::from_iter(args.iter().map(|(n, e)| (n.clone(), f(e)))),
            }),
            StructWith(StructWithExpr { source, replace }) => {
                StructWith(StructWithExpr {
                    source: a(f, source),
                    replace: Arc::from_iter(
                        replace.iter().map(|(n, e)| (n.clone(), f(e))),
                    ),
                })
            }
            Apply(ApplyExpr { function, args }) => Apply(ApplyExpr {
                function: a(f, function),
                args: Arc::from_iter(args.iter().map(|(n, e)| (n.clone(), f(e)))),
            }),
            Lambda(l) => Lambda(Arc::new(LambdaExpr {
                vargs_comments: l.vargs_comments.clone(),
                below: l.below.clone(),
                args: Arc::from_iter(l.args.iter().map(|arg| Arg {
                    comments: arg.comments.clone(),
                    kind: match &arg.kind {
                        ArgKind::Defaulted(d) => ArgKind::Defaulted(f(d)),
                        ArgKind::Positional => ArgKind::Positional,
                        ArgKind::Labeled => ArgKind::Labeled,
                    },
                    pattern: arg.pattern.clone(),
                    constraint: arg.constraint.clone(),
                    pos: arg.pos,
                })),
                vargs: l.vargs.clone(),
                rtype: l.rtype.clone(),
                constraints: l.constraints.clone(),
                throws: l.throws.clone(),
                body: match &l.body {
                    LambdaBody::Expr(b) => LambdaBody::Expr(f(b)),
                    LambdaBody::Builtin(s) => LambdaBody::Builtin(s.clone()),
                },
            })),
            Trait(t) => Trait(Arc::new(TraitExpr {
                methods: Arc::from_iter(t.methods.iter().map(|m| TraitMethod {
                    default: m.default.as_ref().map(|e| f(e)),
                    ..m.clone()
                })),
                ..(**t).clone()
            })),
            Impl(im) => Impl(Arc::new(ImplExpr {
                head: im.head.clone(),
                methods: xs(f, &im.methods),
                below: im.below.clone(),
            })),
            Select(SelectExpr { arg, arms }) => Select(SelectExpr {
                arg: a(f, arg),
                arms: Arc::from_iter(arms.iter().map(|(p, e)| {
                    let Pattern { type_predicate, structure_predicate, guard, pos, end } =
                        p;
                    let p = Pattern {
                        type_predicate: type_predicate.clone(),
                        structure_predicate: structure_predicate.clone(),
                        guard: guard.as_ref().map(|g| f(g)),
                        pos: *pos,
                        end: *end,
                    };
                    (p, f(e))
                })),
            }),
            Catch(c) => Catch(Arc::new(CatchExpr {
                bind: c.bind.clone(),
                constraint: c.constraint.clone(),
                handler: a(f, &c.handler),
                role: match &c.role {
                    CatchRole::User => CatchRole::User,
                    CatchRole::Machine { action, manual, pc, clock } => {
                        CatchRole::Machine {
                            action: a(f, action),
                            manual: manual.as_ref().map(|e| a(f, e)),
                            pc: pc.clone(),
                            clock: clock.clone(),
                        }
                    }
                    CatchRole::Try { action, capture } => {
                        CatchRole::Try { action: a(f, action), capture: capture.clone() }
                    }
                },
            })),
            Seq(s) => Seq(Arc::new(SeqExpr {
                trigger: s.trigger.as_ref().map(|t| t.map(|e| f(e))),
                abort: s.abort.as_ref().map(|e| a(f, e)),
                kind: match &s.kind {
                    SeqKind::Plain => SeqKind::Plain,
                    SeqKind::On => SeqKind::On,
                    SeqKind::Fresh => SeqKind::Fresh,
                    SeqKind::Queued { flush } => {
                        SeqKind::Queued { flush: flush.as_ref().map(|e| a(f, e)) }
                    }
                },
                body: xs(f, &s.body),
            })),
            TryWith(t) => TryWith(Arc::new(TryWithExpr {
                body: xs(f, &t.body),
                bind: t.bind.clone(),
                constraint: t.constraint.clone(),
                handler: xs(f, &t.handler),
            })),
            SeqCapture(c) => SeqCapture(Arc::new(SeqCaptureExpr {
                machine: c.machine,
                snapshot: a(f, &c.snapshot),
                live: a(f, &c.live),
            })),
            SeqMachine(m) => SeqMachine(Arc::new(SeqMachineExpr {
                id: m.id,
                pc: a(f, &m.pc),
                scopes: m.scopes.clone(),
                lent: m.lent.clone(),
                steps: Arc::from_iter(m.steps.iter().map(|s| {
                    let SeqStep { label, scope, until, value, items, next } = s;
                    SeqStep {
                        label: label.clone(),
                        scope: *scope,
                        until: *until,
                        value: value.clone(),
                        items: xs(f, items),
                        next: *next,
                    }
                })),
            })),
            BinOp { op, lhs, rhs } => BinOp { op: *op, lhs: a(f, lhs), rhs: a(f, rhs) },
        };
        self.with_kind(kind)
    }

    /// This node with each type it writes itself, never a child's, replaced
    /// by `f(type)` (`None`: unchanged), its id kept; `None` when `f`
    /// changes none. Those are a let's annotation (a seq trigger's too), a
    /// lambda's parameters, rest, result, bounds and throws, a cast's
    /// target, `never<T>`'s, a select arm's type test, a catch's or a
    /// `with`'s binder, a `type` definition's bounds and body, and a
    /// module's signature's ([`Sig::map_written_types`]). A trait's and an
    /// impl's declarations are left.
    pub fn map_written_types(
        &self,
        f: &mut impl FnMut(&Type) -> Option<Type>,
    ) -> Option<Expr> {
        use ExprKind::*;
        let bind = |f: &mut dyn FnMut(&Type) -> Option<Type>, b: &BindExpr| {
            Some(Arc::new(BindExpr { typ: Some(f(b.typ.as_ref()?)?), ..b.clone() }))
        };
        let kind = match &self.kind {
            NoOp
            | Constant(_)
            | Builtin(_)
            | ExplicitParens(_)
            | Block { .. }
            | Use { .. }
            | Ref { .. }
            | Connect { .. }
            | StringInterpolate { .. }
            | StructRef { .. }
            | TupleRef { .. }
            | ArrayRef { .. }
            | ArraySlice { .. }
            | MapRef { .. }
            | StructWith(_)
            | Trait(_)
            | Impl(_)
            | Apply(_)
            | Any { .. }
            | Array { .. }
            | List { .. }
            | Map { .. }
            | Tuple { .. }
            | Variant { .. }
            | Construct { .. }
            | Struct(_)
            | Until(_)
            | Live(_)
            | Await(_)
            | SeqAwait(_)
            | Qop { .. }
            | Rethrow(_)
            | SeqGuard(_)
            | SeqAbort(_)
            | Fresh(_)
            | SeqMachine(_)
            | SeqCapture(_)
            | OrNever(_)
            | ByRef(..)
            | Deref(_)
            | Neg(_)
            | BinOp { .. }
            | Not { .. } => {
                return None;
            }
            Bind(b) => Bind(bind(f, b)?),
            Seq(s) => match &s.trigger {
                Some(SeqTrigger::Bind(b)) => Seq(Arc::new(SeqExpr {
                    trigger: Some(SeqTrigger::Bind(bind(f, b)?)),
                    ..(**s).clone()
                })),
                None | Some(SeqTrigger::Expr(_)) => return None,
            },
            Lambda(l) => {
                let args = Type::cow_slice(&l.args, |a| {
                    Some(Arg {
                        constraint: Some(f(a.constraint.as_ref()?)?),
                        ..a.clone()
                    })
                });
                let vargs = match &l.vargs {
                    Some(Some(t)) => f(t).map(|t| Some(Some(t))),
                    None | Some(None) => None,
                };
                let rtype = l.rtype.as_ref().and_then(&mut *f);
                let constraints =
                    Type::cow_slice(&l.constraints, |(tv, t)| Some((tv.clone(), f(t)?)));
                let throws = l.throws.as_ref().and_then(&mut *f);
                if args.is_none()
                    && vargs.is_none()
                    && rtype.is_none()
                    && constraints.is_none()
                    && throws.is_none()
                {
                    return None;
                }
                Lambda(Arc::new(LambdaExpr {
                    args: args.unwrap_or_else(|| l.args.clone()),
                    vargs: vargs.unwrap_or_else(|| l.vargs.clone()),
                    rtype: rtype.or_else(|| l.rtype.clone()),
                    constraints: constraints.unwrap_or_else(|| l.constraints.clone()),
                    throws: throws.or_else(|| l.throws.clone()),
                    ..(**l).clone()
                }))
            }
            TypeCast { expr, typ } => {
                TypeCast { expr: expr.clone(), typ: Arc::new(f(typ)?) }
            }
            Never { typ, args } => {
                Never { typ: Some(Arc::new(f(typ.as_deref()?)?)), args: args.clone() }
            }
            Select(SelectExpr { arg, arms }) => Select(SelectExpr {
                arg: arg.clone(),
                arms: Type::cow_slice(arms, |(p, e)| {
                    let type_predicate = Some(f(p.type_predicate.as_ref()?)?);
                    Some((Pattern { type_predicate, ..p.clone() }, e.clone()))
                })?,
            }),
            Catch(c) => Catch(Arc::new(CatchExpr {
                constraint: Some(f(c.constraint.as_ref()?)?),
                ..(**c).clone()
            })),
            TryWith(t) => TryWith(Arc::new(TryWithExpr {
                constraint: Some(f(t.constraint.as_ref()?)?),
                ..(**t).clone()
            })),
            TypeDef(td) => TypeDef(Arc::new(td.map_written_types(f)?)),
            Module { name, value } => {
                let value = match &**value {
                    ModuleKind::Dynamic { sig, source } => ModuleKind::Dynamic {
                        sig: sig.map_written_types(f)?,
                        source: source.clone(),
                    },
                    ModuleKind::Resolved { exprs, sig: Some(sig), from_interface } => {
                        ModuleKind::Resolved {
                            exprs: exprs.clone(),
                            sig: Some(sig.map_written_types(f)?),
                            from_interface: *from_interface,
                        }
                    }
                    ModuleKind::Resolved { sig: None, .. }
                    | ModuleKind::Unresolved { .. } => {
                        return None;
                    }
                };
                Module { name: name.clone(), value: Arc::new(value) }
            }
        };
        Some(self.rekind(kind))
    }
}

impl TypeDefExpr {
    /// This definition with its parameters' bounds and its body replaced
    /// by `f(type)` (`None`: unchanged); `None` when `f` changes none.
    pub fn map_written_types(
        &self,
        f: &mut impl FnMut(&Type) -> Option<Type>,
    ) -> Option<TypeDefExpr> {
        let params = Type::cow_slice(&self.params, |(tv, b)| {
            Some((tv.clone(), Some(f(b.as_ref()?)?)))
        });
        let body = match &self.body {
            TypeDefBody::Alias(t) => f(t).map(TypeDefBody::Alias),
            TypeDefBody::Abstract(Some(t)) => {
                f(t).map(|t| TypeDefBody::Abstract(Some(t)))
            }
            TypeDefBody::Abstract(None) => None,
        };
        if params.is_none() && body.is_none() {
            return None;
        }
        Some(TypeDefExpr {
            params: params.unwrap_or_else(|| self.params.clone()),
            body: body.unwrap_or_else(|| self.body.clone()),
            ..self.clone()
        })
    }
}

impl Sig {
    /// This signature with each type its `val`s and `type`s write replaced
    /// by `f(type)` (`None`: unchanged); `None` when `f` changes none. A
    /// trait's and an impl's declarations are left.
    pub fn map_written_types(
        &self,
        f: &mut impl FnMut(&Type) -> Option<Type>,
    ) -> Option<Sig> {
        let items = Type::cow_slice(&self.items, |si| {
            let kind = match &si.kind {
                SigKind::Bind(b) => {
                    SigKind::Bind(BindSig { name: b.name.clone(), typ: f(&b.typ)? })
                }
                SigKind::TypeDef(td) => SigKind::TypeDef(td.map_written_types(f)?),
                SigKind::Trait(_)
                | SigKind::Impl(_)
                | SigKind::Module(_)
                | SigKind::Use { .. } => return None,
            };
            Some(SigItem { kind, ..si.clone() })
        })?;
        Some(Sig { items, toplevel: self.toplevel, below: self.below.clone() })
    }
}
