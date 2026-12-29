//! Places: a reference into a value (design/place_references.md). A
//! reference to `root[i].field` is the root binding plus a path of
//! accessors; a read applies the path to the root's value, a write
//! rebuilds the root's value along it.

use super::{
    VarRead, audit_quiet, coretraits::with_value_hooks, delivered_view, read_var_by,
    solving,
};
use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Node, NodeView, Notify, Refs, Scope, Tag,
    TagValue, TypArc, Update, abstract_value,
    compiler::compile,
    env,
    expr::{self, At, Expr, ExprId, ExprKind, ModPath, PlaceAccess},
    fusion::{descend, fuse_parts},
    ide::FieldRefSite,
    image::{
        ImageBuf,
        nodes::{NodeTag, decode_node, put_tag},
    },
    prune::ReadStamp,
    rep,
    scope::DynScope,
    typ::{
        Bound, Mutability, Type,
        bounds::{self, Use},
    },
    wrap,
};
use anyhow::{Result, anyhow, bail};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use compact_str::format_compact;
use enumflags2::BitFlags;
use netidx_core::pack::{Pack, PackError, encode_varint, varint_len};
use netidx_value::{ValError, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// One accessor of a path: an array or tuple index (negative from the
/// end, as `a[-1]` reads; `0` is also an error's or an abstract
/// value's payload), a struct field, or a map key.
#[derive(Debug, Clone, netidx_derive::Pack)]
pub enum Step {
    Index(i64),
    Field(ArcStr),
    /// The key and whether its static type can hold a reference.
    Key(Value, bool),
}

impl PartialEq for Step {
    fn eq(&self, other: &Self) -> bool {
        match (self, other) {
            (Self::Index(a), Self::Index(b)) => a == b,
            (Self::Field(a), Self::Field(b)) => a == b,
            (Self::Key(a, _), Self::Key(b, _)) => a == b,
            _ => false,
        }
    }
}

/// What a place reference's cell stands for.
#[derive(Debug, Clone, PartialEq)]
pub enum RefPath {
    /// The element at the path in the root binding's value.
    At(BindId, Path),
    /// Nothing, while the place's address is bottom: a write through the
    /// reference does not happen, and a read finds the cell's bottom.
    Nowhere,
}

/// A place's accessors, sharing the prefix of a composed reference.
#[derive(Clone, Default)]
pub struct Path(Option<Arc<PathLink>>);

struct PathLink {
    prefix: Path,
    suffix: SmallVec<[Step; 2]>,
    len: usize,
}

impl Drop for PathLink {
    fn drop(&mut self) {
        let mut prefix = self.prefix.0.take();
        while let Some(link) = prefix {
            match Arc::try_unwrap(link) {
                Ok(mut link) => prefix = link.prefix.0.take(),
                Err(_) => break,
            }
        }
    }
}

impl std::fmt::Debug for Path {
    fn fmt(&self, f: &mut std::fmt::Formatter<'_>) -> std::fmt::Result {
        f.debug_list().entries(self.iter()).finish()
    }
}

impl PartialEq for Path {
    fn eq(&self, other: &Self) -> bool {
        self.same_link(other)
            || (self.len() == other.len() && self.iter().eq(other.iter()))
    }
}

impl Path {
    pub const fn new() -> Self {
        Self(None)
    }

    pub(super) fn empty() -> &'static Self {
        static EMPTY: Path = Path::new();
        &EMPTY
    }

    fn same_link(&self, other: &Self) -> bool {
        match (&self.0, &other.0) {
            (None, None) => true,
            (Some(a), Some(b)) => Arc::ptr_eq(a, b),
            _ => false,
        }
    }

    pub fn len(&self) -> usize {
        self.0.as_ref().map_or(0, |link| link.len)
    }

    pub fn is_empty(&self) -> bool {
        self.0.is_none()
    }

    pub fn push(&mut self, step: Step) {
        let prefix = std::mem::take(self);
        self.set(&prefix, &[step]);
    }

    pub(super) fn set(&mut self, prefix: &Self, suffix: &[Step]) {
        if suffix.is_empty() {
            *self = prefix.clone();
        } else if !self.0.as_ref().is_some_and(|link| {
            link.prefix.same_link(prefix) && link.suffix.as_slice() == suffix
        }) {
            *self = Self(Some(Arc::new(PathLink {
                prefix: prefix.clone(),
                len: prefix.len() + suffix.len(),
                suffix: SmallVec::from(suffix),
            })));
        }
    }

    pub(super) fn suffix(&self) -> &[Step] {
        self.0.as_ref().map_or(&[], |link| &link.suffix)
    }

    pub fn iter(&self) -> PathIter<'_> {
        let mut parts: LPooled<Vec<&[Step]>> = LPooled::take();
        let mut path = self;
        while let Some(link) = &path.0 {
            parts.push(&link.suffix);
            path = &link.prefix;
        }
        PathIter { parts, current: [].iter(), left: self.len() }
    }
}

pub struct PathIter<'a> {
    parts: LPooled<Vec<&'a [Step]>>,
    current: std::slice::Iter<'a, Step>,
    left: usize,
}

impl<'a> Iterator for PathIter<'a> {
    type Item = &'a Step;

    fn next(&mut self) -> Option<Self::Item> {
        loop {
            if let Some(step) = self.current.next() {
                self.left -= 1;
                return Some(step);
            }
            self.current = self.parts.pop()?.iter();
        }
    }

    fn size_hint(&self) -> (usize, Option<usize>) {
        (self.left, Some(self.left))
    }
}

impl ExactSizeIterator for PathIter<'_> {}

impl<'a> IntoIterator for &'a Path {
    type Item = &'a Step;
    type IntoIter = PathIter<'a>;

    fn into_iter(self) -> Self::IntoIter {
        self.iter()
    }
}

impl From<&[Step]> for Path {
    fn from(steps: &[Step]) -> Self {
        let mut path = Self::new();
        path.set(&Self::new(), steps);
        path
    }
}

impl Pack for Path {
    fn encoded_len(&self) -> usize {
        varint_len(self.len() as u64)
            + self.iter().map(|s| s.encoded_len()).sum::<usize>()
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        encode_varint(self.len() as u64, buf);
        for s in self.iter() {
            s.encode(buf)?;
        }
        Ok(())
    }

    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let n = crate::image::count_decode(buf)?;
        let mut steps: LPooled<Vec<Step>> = LPooled::take();
        for _ in 0..n {
            steps.push(Step::decode(buf)?);
        }
        let mut path = Path::new();
        path.set(&Path::new(), &steps);
        Ok(path)
    }
}

/// A queued write to a bound variable: the whole value, or a patch
/// through a path applied to the value as it stands when the write is
/// delivered — so two patches to one root in one cycle land in order,
/// each on the other's result, never on a stale whole.
#[derive(Debug, Clone)]
pub enum VarUpdate {
    Set(Value),
    /// The path, the value, and the writer, which a dropped patch's log
    /// names (an embedder's write has none).
    Patch(Path, Value, Option<Arc<Expr>>),
}

fn index_of(len: usize, i: i64) -> Result<usize> {
    super::array::index(len, i)
        .ok_or_else(|| anyhow!("index {i} out of range for length {len}"))
}

/// The position and value of the struct field `name`.
fn field_of<'a>(v: &'a Value, name: &str) -> Result<(usize, &'a Value)> {
    rep::struct_fields(v)
        .and_then(|fields| rep::field_named(fields, name))
        .ok_or_else(|| anyhow!("no field {name}"))
}

/// One step into `cur`, returning the hole to rebuild on write and the
/// child value (`None` only for an absent map key).
fn step_value<'v>(
    step: &'v Step,
    cur: &'v Value,
) -> Result<(Hole<'v>, Option<&'v Value>)> {
    if let (Step::Index(0), Some(g)) = (step, abstract_value::get(cur)) {
        return Ok((Hole::Payload(cur), Some(&g.payload)));
    }
    match (step, cur) {
        (Step::Index(i), c) if let Some(a) = rep::indexed(c) => {
            let j = index_of(a.len(), *i)?;
            Ok((Hole::Indexed(c, j), Some(&a[j])))
        }
        (Step::Index(0), Value::Error(e)) => Ok((Hole::Error, Some(e))),
        (Step::Field(name), c) => {
            let (j, f) = field_of(c, name)?;
            Ok((Hole::Field(c, j), Some(f)))
        }
        (Step::Key(k, check), Value::Map(m)) => {
            anyhow::ensure!(
                !check || crate::reference::orderable(k),
                "references have no order, including under Any"
            );
            Ok((Hole::Key(m, k), m.get(k)))
        }
        (step, v) => bail!("cannot apply {step:?} to {}", crate::typ::Naked(v)),
    }
}

/// The value at `path` inside `root`. A map step compares keys, so the
/// caller runs this under `coretraits::with_value_hooks`.
pub fn read_path<'a>(
    root: &Value,
    path: impl IntoIterator<Item = &'a Step>,
) -> Result<Value> {
    let mut cur = root;
    for step in path {
        let (_, next) = step_value(step, cur)?;
        cur = match (step, next) {
            (_, Some(v)) => v,
            // CR claude for claude: [bug/low] The key is printed by the raw value
            // printer, so a composite key shows its marker and an array key netidx's
            // typed form: reading `&m{k}` with `(5, "b")` missing logs `no key
            // [abstract:EnwukQtE2EoTn2Uo4FoXw40A, i64:5, "b"]`, where `m{k}` says `map
            // key (5, "b") not found`. `write_path` has the same line, and a write
            // through `&mut m{k}.x` that is dropped logs the same text. Print the key
            // through `NakedPrefix` in both, as map access does. probe:
            // design/review-2026-12-26/repro/t-rep-reference-no-key-prints-marker.gx
            // (t-rep-04)
            (Step::Key(k, _), None) => bail!("no key {k}"),
            (_, None) => unreachable!(),
        };
    }
    Ok(cur.clone())
}

/// `root` with the value at `path` replaced by `v`. A map step compares
/// keys, so the caller runs this under `coretraits::with_value_hooks`.
pub fn write_path<'a>(
    root: &Value,
    path: impl IntoIterator<Item = &'a Step>,
    v: Value,
) -> Result<Value> {
    let mut spine: LPooled<Vec<Hole>> = LPooled::take();
    let mut cur = root;
    let mut steps = path.into_iter().peekable();
    while let Some(step) = steps.next() {
        let (hole, next) = step_value(step, cur)?;
        spine.push(hole);
        cur = match (step, next) {
            (_, Some(v)) => v,
            (Step::Key(_, _), None) if steps.peek().is_none() => break,
            (Step::Key(k, _), None) => bail!("no key {k}"),
            (_, None) => unreachable!(),
        };
    }
    Ok(spine.drain(..).rev().fold(v, |inner, hole| hole.fill(inner)))
}

/// Where one step of a write took its value from, which the write
/// rebuilds around the new value.
enum Hole<'a> {
    /// An abstract value's payload.
    Payload(&'a Value),
    /// An array or tuple element.
    Indexed(&'a Value, usize),
    /// An error's payload.
    Error,
    /// A struct field.
    Field(&'a Value, usize),
    /// A map entry, present or not.
    Key(&'a netidx_value::Map, &'a Value),
}

impl Hole<'_> {
    fn fill(self, inner: Value) -> Value {
        match self {
            Hole::Payload(c) => {
                abstract_value::get(c).expect("an abstract value").with_payload(inner)
            }
            Hole::Indexed(c, j) => rep::replace_indexed(c, j, inner).expect("indexed"),
            Hole::Error => Value::Error(ValError::new(inner)),
            Hole::Field(c, j) => rep::replace_field(c, j, inner).expect("a struct"),
            Hole::Key(m, k) => Value::Map(m.insert(k.clone(), inner).0),
        }
    }
}

/// One accessor of a place reference's path, with its key expression
/// where the key is dynamic.
#[derive(Debug)]
enum PlaceStep {
    Index(Node),
    Tuple(usize),
    Field(expr::Name),
    Key(Node, bool),
}

/// The place a `&root[i].f` reference stands for: the root node (a
/// variable reference or a dereference) and the path's steps
/// (design/place_references.md), typed from `scope`. `path` is the path
/// as last resolved.
#[derive(Debug)]
struct Place {
    root: Node,
    steps: Vec<PlaceStep>,
    scope: ModPath,
    path: Path,
}

impl PlaceStep {
    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        match self {
            PlaceStep::Index(n) => {
                buf.put_u8(0);
                n.image_encode(buf)
            }
            PlaceStep::Tuple(i) => {
                buf.put_u8(1);
                i.encode(buf)
            }
            PlaceStep::Field(f) => {
                buf.put_u8(2);
                f.encode(buf)
            }
            PlaceStep::Key(n, check) => {
                buf.put_u8(3);
                n.image_encode(buf)?;
                check.encode(buf)
            }
        }
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        if !buf.has_remaining() {
            return Err(PackError::BufferShort);
        }
        match buf.get_u8() {
            0 => Ok(PlaceStep::Index(decode_node(ctx, buf)?)),
            1 => Ok(PlaceStep::Tuple(usize::decode(buf)?)),
            2 => Ok(PlaceStep::Field(expr::Name::decode(buf)?)),
            3 => Ok(PlaceStep::Key(decode_node(ctx, buf)?, bool::decode(buf)?)),
            _ => Err(PackError::UnknownTag),
        }
    }
}

enum PlaceSpec {
    Index(Expr),
    Tuple(usize),
    Field(expr::Name),
    Key(Expr),
}

/// Where a place resolved to this cycle.
struct Address<'a> {
    /// The binding at the bottom of the reference chain.
    bind: BindId,
    /// The path from `bind`'s value.
    path: &'a Path,
    /// The tail of `path` the place's own steps resolved: the path
    /// from the root node's production.
    steps: &'a [Step],
}

/// What a place resolved to this cycle.
struct Resolved<'a> {
    /// `None` while the root's address or a key is undetermined.
    address: Option<Address<'a>>,
    /// The root's production.
    root: TagValue,
    /// Joined eventness/movedness of the root and key steps (for the mirror cell).
    mirror_tag: Tag,
    /// Joined eventness/movedness of the address itself: key/index steps and
    /// a `Deref` root's pointer, excluding a `Ref` root's value fire.
    addr_tag: Tag,
}

/// Unwrap `#[serial]` / `#[parallel]` (`ForkControl`) wrappers around a place
/// or reference target so mutability checks, `Use::Write`, and runtime
/// `root_place` resolution see the underlying `Ref` or `Deref`.
fn peel_fork_control(mut n: &Node) -> &Node {
    while let NodeView::ForkControl(f) = n.view() {
        n = &f.n;
    }
    n
}

fn peel_fork_control_mut(mut n: &mut Node) -> &mut Node {
    loop {
        if matches!(n.view(), NodeView::ForkControl(_)) {
            n = &mut n
                .downcast_mut::<super::fork_control::ForkControl>()
                .expect("ForkControl view")
                .n;
        } else {
            return n;
        }
    }
}

/// The binding a place's root stands for and the path already under
/// it (a dereferenced place reference composes); `None` while a
/// dereferenced reference is bottom.
fn root_place(root: &Node) -> Option<(BindId, &Path)> {
    match peel_fork_control(root).view() {
        NodeView::Ref(r) => Some((r.id, Path::empty())),
        NodeView::Deref(d) => {
            let a = d.addr.as_ref()?;
            Some((a.id, &a.path))
        }
        _ => None,
    }
}

impl Place {
    fn with(root: Node, steps: Vec<PlaceStep>, scope: ModPath) -> Self {
        Place { root, steps, scope, path: Path::new() }
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        self.root.image_encode(buf)?;
        encode_varint(self.steps.len() as u64, buf);
        for s in &self.steps {
            s.image_encode(buf)?;
        }
        self.scope.encode(buf)
    }

    fn image_decode(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Self, PackError> {
        let root = decode_node(ctx, buf)?;
        let n = crate::image::count_decode(buf)?;
        let mut steps = Vec::with_capacity(crate::image::prealloc(n));
        for _ in 0..n {
            steps.push(PlaceStep::image_decode(ctx, buf)?);
        }
        let scope = ModPath::decode(buf)?;
        Ok(Self::with(root, steps, scope))
    }

    /// The accessor chain of `expr` down to a variable or a
    /// dereference, root first, a bare dereference (`*r`) included;
    /// `None` for anything else, a bare variable included.
    fn of(expr: &Expr) -> Option<(Expr, Vec<PlaceSpec>)> {
        let (root, steps) = expr.place()?;
        if steps.is_empty() && !matches!(root.unparen().kind, ExprKind::Deref(_)) {
            return None;
        }
        let specs = steps
            .into_iter()
            .map(|s| match s {
                PlaceAccess::Index(i) => PlaceSpec::Index(i.clone()),
                PlaceAccess::Tuple(f) => PlaceSpec::Tuple(f),
                PlaceAccess::Field(f) => PlaceSpec::Field(f.clone()),
                PlaceAccess::Key(k) => PlaceSpec::Key(k.clone()),
            })
            .collect();
        Some((root.clone(), specs))
    }

    fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        scope: &Scope,
        top_id: ExprId,
        root: Expr,
        specs: Vec<PlaceSpec>,
    ) -> Result<Self> {
        let root = compile(ctx, flags, root, scope, top_id)?;
        let steps = specs
            .into_iter()
            .map(|s| {
                Ok(match s {
                    PlaceSpec::Index(e) => {
                        PlaceStep::Index(compile(ctx, flags, e, scope, top_id)?)
                    }
                    PlaceSpec::Tuple(i) => PlaceStep::Tuple(i),
                    PlaceSpec::Field(f) => PlaceStep::Field(f),
                    PlaceSpec::Key(e) => {
                        PlaceStep::Key(compile(ctx, flags, e, scope, top_id)?, true)
                    }
                })
            })
            .collect::<Result<Vec<_>>>()?;
        Ok(Self::with(root, steps, scope.lexical.clone()))
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> Resolved<'_> {
        let root = self.root.update(ctx).clone();
        let root_tag = root.tag().firing();
        let mut step_tag = Tag::IDENTITY;
        let mut suffix: LPooled<Vec<Step>> = LPooled::take();
        let mut complete = true;
        for step in &mut self.steps {
            match step {
                PlaceStep::Index(n) => {
                    let tv = n.update(ctx);
                    step_tag = step_tag.join(tv.tag().firing());
                    let i = if tv.tag().is_bottom() {
                        None
                    } else {
                        tv.with_value(super::array::index_i64)
                    };
                    match i {
                        Some(i) => suffix.push(Step::Index(i)),
                        None => complete = false,
                    }
                }
                PlaceStep::Tuple(i) => suffix.push(Step::Index(*i as i64)),
                PlaceStep::Field(name) => suffix.push(Step::Field(name.name.clone())),
                PlaceStep::Key(n, check) => {
                    let tv = n.update(ctx);
                    step_tag = step_tag.join(tv.tag().firing());
                    if tv.tag().is_bottom() {
                        complete = false
                    } else {
                        suffix.push(Step::Key(tv.value_cloned(), *check))
                    }
                }
            }
        }
        let own_steps = suffix.len();
        let address = if complete {
            root_place(&self.root).map(|(bind, prefix)| {
                self.path.set(prefix, &suffix);
                Address {
                    bind,
                    path: &self.path,
                    steps: if own_steps == 0 { &[] } else { self.path.suffix() },
                }
            })
        } else {
            None
        };
        let mirror_tag = root_tag.join(step_tag);
        let addr_tag = match peel_fork_control(&self.root).view() {
            NodeView::Ref(_) => {
                if step_tag == Tag::IDENTITY {
                    Tag::STALE
                } else {
                    step_tag
                }
            }
            _ => mirror_tag,
        };
        Resolved { address, root, mirror_tag, addr_tag }
    }

    fn each(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.root);
        for step in &mut self.steps {
            match step {
                PlaceStep::Index(n) | PlaceStep::Key(n, _) => f(n),
                PlaceStep::Tuple(_) | PlaceStep::Field(_) => (),
            }
        }
    }

    fn each_ref<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.root);
        for step in &self.steps {
            match step {
                PlaceStep::Index(n) | PlaceStep::Key(n, _) => f(n),
                PlaceStep::Tuple(_) | PlaceStep::Field(_) => (),
            }
        }
    }

    /// The keys fuse as parts; the root only descends, so it stays the
    /// variable or dereference `root_place` reads.
    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        descend(peel_fork_control_mut(&mut self.root), ctx)?;
        let keys = self.steps.iter_mut().filter_map(|s| match s {
            PlaceStep::Index(n) | PlaceStep::Key(n, _) => Some(n),
            PlaceStep::Tuple(_) | PlaceStep::Field(_) => None,
        });
        fuse_parts(keys, ctx).map(|_| ())
    }

    /// The element type: each step's accessor rule over the root's type,
    /// without the access's failure (a place handles that at runtime). A
    /// writable field step over a union needs every member's field to be
    /// one type, so a write keeps the root in its own member.
    fn elem_type(
        &self,
        ctx: &mut CompileCtx,
        spec: &Expr,
        writable: bool,
    ) -> Result<Type> {
        let mut cur = self.root.typ().clone();
        for step in &self.steps {
            cur = match step {
                // a writable step's part is the part's own type: a write
                // through it is a write of the whole
                PlaceStep::Index(i) => {
                    super::array::check_index(&ctx.env, i)?;
                    let et = Type::empty_tvar();
                    let at = Type::Array(TypArc::new(et.clone()));
                    at.check_contains(&ctx.env, &cur)?;
                    if writable {
                        cur.check_contains(&ctx.env, &at)?
                    }
                    et
                }
                PlaceStep::Key(k, _) => {
                    let (kt, vt) = (Type::empty_tvar(), Type::empty_tvar());
                    let mt = Type::map(kt.clone(), vt.clone());
                    mt.check_contains(&ctx.env, &cur)?;
                    if writable {
                        if let Type::TVar(key) = &kt {
                            solving(|s| s.declare(key, Type::Bound(Bound::Ordered)))
                        }
                        kt.check_contains(&ctx.env, k.typ())?;
                        cur.check_contains(&ctx.env, &mt)?
                    } else {
                        wrap!(k, bounds::lookup_key_compared(&ctx.env, &cur, k.typ()))?
                    }
                    vt
                }
                PlaceStep::Tuple(i) => {
                    let out = Type::empty_tvar();
                    let (out_, from) = (out.clone(), self.scope.clone());
                    let read = Use::Index { i: *i, out: out_, write: writable, from };
                    solving(|s| s.watch(&ctx.env, &cur, read))?;
                    out
                }
                PlaceStep::Field(name) => {
                    let out = Type::empty_tvar();
                    // the language server shows the field at the read's
                    // type, which the check fills
                    if ctx.env.ide.is_lsp() {
                        ctx.env.push_field_ref(FieldRefSite {
                            pos: name.pos_or(spec.pos),
                            ori: spec.ori.clone(),
                            name: name.name.clone(),
                            typ: out.clone(),
                        });
                    }
                    let read = Use::Field {
                        field: name.name.clone(),
                        out: out.clone(),
                        write: writable,
                    };
                    solving(|s| s.watch(&ctx.env, &cur, read))?;
                    out
                }
            };
        }
        Ok(cur)
    }
}

/// What a reference stands for: a binding's value channel (`&x`, or a
/// derived channel for any other expression), or a place.
#[derive(Debug)]
enum Referent {
    Channel(Node),
    Place(Place),
}

impl Referent {
    fn each(&mut self, f: &mut dyn FnMut(&mut Node)) {
        match self {
            Referent::Channel(n) => f(n),
            Referent::Place(p) => p.each(f),
        }
    }

    fn each_ref<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        match self {
            Referent::Channel(n) => f(n),
            Referent::Place(p) => p.each_ref(f),
        }
    }
}

#[derive(Debug)]
pub struct ByRef {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    referent: Referent,
    pub id: BindId,
    resident: TagValue,
    /// What the runtime holds the cell stands for, when it holds anything.
    registered: Option<RefPath>,
    /// Shared by every reference value this site published: the last to
    /// drop releases the cell, its place and what it names.
    keep: Option<Arc<crate::reference::Keep>>,
}

impl ByRef {
    fn with(spec: Arc<Expr>, typ: Type, referent: Referent, id: BindId) -> Node {
        Node::new(Self {
            spec,
            typ,
            referent,
            id,
            resident: TagValue::phantom(),
            registered: None,
            keep: None,
        })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let id = BindId::decode(buf)?;
        let referent = match bool::decode(buf)? {
            false => Referent::Channel(decode_node(ctx, buf)?),
            true => Referent::Place(Place::image_decode(ctx, buf)?),
        };
        Ok(Self::with(spec, typ, referent, id))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        mutability: Mutability,
        expr: &Expr,
    ) -> Result<Node> {
        let id = BindId::new();
        // A place reference types as a reference to the element and
        // still mints a cell so embedders keep reading the mirror.
        let (referent, typ) = match Place::of(expr) {
            Some((root, specs)) => {
                let place = Place::compile(ctx, flags, scope, top_id, root, specs)?;
                (
                    Referent::Place(place),
                    Type::ByRef(mutability, TypArc::new(Type::empty_tvar())),
                )
            }
            None => {
                let child = compile(ctx, flags, expr.unparen().clone(), scope, top_id)?;
                let named = match peel_fork_control(&child).view() {
                    NodeView::Ref(c) => {
                        ctx.env.byref_chain.insert(id, c.id);
                        true
                    }
                    _ => false,
                };
                let referent = match mutability {
                    Mutability::Mut if !named => Type::empty_tvar(),
                    _ => child.typ().clone(),
                };
                // a reference to an unnamed expression is its own cell: its
                // binding types an embedder's write through it
                if !named {
                    let cell = env::Bind {
                        id,
                        typ: referent.clone(),
                        doc: None,
                        scope: scope.lexical.clone(),
                        name: format_compact!("{spec}"),
                        pos: spec.pos,
                        ori: spec.ori.clone(),
                        binder: Some(env::Binder::Referent),
                        mutable: matches!(mutability, Mutability::Mut),
                    };
                    ctx.env.by_id.insert(id, Arc::new(cell));
                }
                (Referent::Channel(child), Type::ByRef(mutability, TypArc::new(referent)))
            }
        };
        // a trait's method named as a value lowers to a lambda of its own,
        // which the check of the referent below does not see
        if let Mutability::Mut = mutability
            && let ExprKind::Ref { name } = &expr.unparen().kind
            && let Some((_, bind)) = ctx.env.lookup_bind(&scope.lexical, name)?
            && matches!(bind.binder, Some(env::Binder::ImplMethod))
        {
            super::check_mutable_write(bind, scope, true, false)
                .map_err(|e| e.at(&spec))?;
        }
        // a writable reference may target only a mutable binding in this module
        if let Mutability::Mut = mutability {
            let target = match &referent {
                Referent::Place(p) => peel_fork_control(&p.root),
                Referent::Channel(c) => peel_fork_control(c),
            };
            if let NodeView::Ref(r) = target.view()
                && let Some(bind) = ctx.env.by_id.get(&r.id)
            {
                super::check_mutable_write(bind, scope, true, false)
                    .map_err(|e| e.at(&spec))?;
            }
        }
        Ok(Self::with(spec, typ, referent, id))
    }

    /// Whether this reference owns a writable chainless cell (`&mut <expr>`),
    /// which is state and retains its stored value across wakes.
    fn is_mut_cell(&self, ctx: &ExecCtx<'_>) -> bool {
        matches!(self.typ, Type::ByRef(Mutability::Mut, _))
            && matches!(self.referent, Referent::Channel(_))
            && !ctx.env.byref_chain.contains_key(&self.id)
    }

    pub(crate) fn has_abstract_key(&self, env: &crate::env::Env) -> bool {
        let Referent::Place(p) = &self.referent else { return false };
        p.steps.iter().any(|s| match s {
            PlaceStep::Key(k, _) => k.typ().holds_abstract(env),
            PlaceStep::Index(_) | PlaceStep::Tuple(_) | PlaceStep::Field(_) => false,
        })
    }

    /// Write the cell, which `Deref` reads for a chainless reference and
    /// embedders read directly: a fire or moved production notifies readers;
    /// a quiet production under an init view stands in it, except a writable
    /// chainless cell keeps any non-bottom value already stored (resetting to
    /// bottom when born with a bottom initializer).
    fn publish(&self, ctx: &mut ExecCtx<'_>, tv: TagValue) {
        if tv.tag().triggers() {
            ctx.deliver(self.id, tv, Notify::Roots)
        } else if ctx.event.init() || tv.tag().moved() {
            let holds = self.is_mut_cell(ctx)
                && !ctx.event.reborn()
                && ctx.rt.store_get(&self.id).is_some_and(|(v, _)| !v.tag().is_bottom());
            if !holds {
                if ctx.event.reborn() {
                    let mut tv = tv;
                    if !tv.tag().moved() && ctx.rt.store_get(&self.id).is_some() {
                        tv.retag(tv.tag().moved_if(true));
                    }
                    ctx.deliver(self.id, tv, Notify::Roots)
                } else if tv.tag().moved() {
                    ctx.deliver(self.id, tv, Notify::Roots)
                } else {
                    ctx.stand(self.id, tv);
                }
            }
        }
    }

    /// Drop the place registration.
    fn unregister(&mut self, ctx: &mut ExecCtx<'_>) {
        if self.registered.take().is_some() {
            ctx.rt.clear_ref_path(&self.id);
        }
    }

    /// Publish bottom to the mirror cell carrying `tag`'s eventness/movedness.
    fn bottom_mirror(&self, ctx: &mut ExecCtx<'_>, tag: Tag) {
        let btag = if tag.triggers() {
            Tag::FRESH_BOTTOM
        } else {
            Tag::STALE_BOTTOM.moved_if(tag.moved())
        };
        self.publish(ctx, TagValue::tagged(Value::Null, btag));
    }
}

/// The cell a reference value names.
pub(crate) fn ref_cell(v: &Value) -> Option<BindId> {
    crate::reference::cell(v)
}

/// What the reference `cell` names: its registered place, else the
/// binding at the end of its byref chain, else the cell itself (a
/// chainless reference's own cell is its only storage).
pub(crate) fn ref_target<'a>(ctx: &'a ExecCtx<'_>, cell: BindId) -> (BindId, &'a Path) {
    match ctx.rt.ref_path(&cell) {
        Some(RefPath::At(root, path)) => (*root, path),
        Some(RefPath::Nowhere) => (cell, Path::empty()),
        None => (ctx.env.byref_chain.get(&cell).copied().unwrap_or(cell), Path::empty()),
    }
}

// XCR claude for claude: [bug/medium] An arm of an `on` block that wakes in the cycle
// its list changes reads through `&rows[i]` as if an event had fired: `on open { select
// live(array::len(rows)) { 0 => never(), _ => { let row = &rows[sel]; picked <- *row }
// } }` writes when `rows` arrives, with no `open`. By value, and on 381c57248, it
// writes only at the event. The first address a woken arm makes carries its root's
// fire. Let it fire for its index or pointer only. probe:
// design/review-2026-12-26/repro/rev1230-13-woken-arm-place-fires.gx (rev1230-13)
// 2026-12-29 gemini: Split Place::update tags in graphix-compiler/src/node/place.rs
// into mirror_tag (root + steps for mirror cell refresh) and addr_tag (index/key step
// fires only when the root is a Ref, else mirror_tag) so a waking arm borrowing
// &rows[sel] does not carry rows firing onto the reference address. Pinned by
// lang::on_blocks::rev1230_13_woken_arm_indexed_place_does_not_fire_on_root and on_twin
// WakeIndexPlace / WakeArm::IndexPlace.
impl Update for ByRef {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        self.referent.each_ref(f)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        self.referent.each(f)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        put_tag(NodeTag::ByRef, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.id.encode(buf)?;
        match &self.referent {
            Referent::Channel(n) => {
                false.encode(buf)?;
                n.image_encode(buf)
            }
            Referent::Place(p) => {
                true.encode(buf)?;
                p.image_encode(buf)
            }
        }
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        // the reference updates when its address changes; a write of its
        // root only refreshes the mirror
        let change = match &mut self.referent {
            Referent::Channel(n) => {
                let tv = n.update(ctx).clone();
                self.publish(ctx, tv);
                None
            }
            Referent::Place(place) => {
                let Resolved { address, root, mirror_tag, addr_tag } = place.update(ctx);
                let mirror_fired = mirror_tag.triggers();
                let mirror_moved_tag = mirror_tag.moved();
                let mirror_fire_tag = match (mirror_fired, ctx.event.born()) {
                    (true, _) => mirror_tag,
                    (false, true) => Tag::FIRED.caught_up_if(ctx.event.caught_up_birth()),
                    (false, false) => Tag::STALE,
                };
                let addr_fired = addr_tag.triggers();
                let addr_moved = addr_tag.moved();
                let addr_fire_tag = match (addr_fired, ctx.event.born()) {
                    (true, _) => addr_tag,
                    (false, true) => Tag::FIRED.caught_up_if(ctx.event.caught_up_birth()),
                    (false, false) => Tag::STALE,
                };
                let Some(Address { bind, path, steps }) = address else {
                    let lost = matches!(self.registered, Some(RefPath::At(..)));
                    if !matches!(self.registered, Some(RefPath::Nowhere)) {
                        ctx.rt.set_ref_path(self.id, RefPath::Nowhere);
                        self.registered = Some(RefPath::Nowhere);
                    }
                    if lost {
                        let mirror_btag = if mirror_fired || ctx.event.born() {
                            mirror_fire_tag.bottom()
                        } else {
                            Tag::STALE_BOTTOM.moved_if(true)
                        };
                        let addr_btag = if addr_fired || ctx.event.born() {
                            addr_fire_tag.bottom()
                        } else {
                            Tag::STALE_BOTTOM.moved_if(true)
                        };
                        self.bottom_mirror(ctx, mirror_btag);
                        return self.resident.set_bottom_as(addr_btag);
                    }
                    let btag = if ctx.event.born() {
                        Tag::FRESH_BOTTOM.caught_up_if(ctx.event.caught_up_birth())
                    } else {
                        Tag::STALE_BOTTOM
                    };
                    return self.resident.set_bottom_as(btag);
                };
                let was_registered = self.registered.is_some();
                let same = matches!(&self.registered,
                    Some(RefPath::At(r, p)) if *r == bind && p == path);
                let retargeted = !same && was_registered;
                let mirror_moved = mirror_moved_tag || retargeted;
                if !same {
                    let to = RefPath::At(bind, path.clone());
                    ctx.rt.set_ref_path(self.id, to.clone());
                    self.registered = Some(to);
                }
                // the cell mirrors the element, read through the address;
                // a bottom root sets it bottom
                if mirror_fired || mirror_moved || !same || ctx.event.init() {
                    let event = if mirror_fired || ctx.event.born() {
                        mirror_fire_tag
                    } else {
                        Tag::STALE.moved_if(mirror_moved)
                    };
                    let read = match root.tag().is_bottom() {
                        true => None,
                        false => Some(with_value_hooks(ctx, || {
                            root.with_value(|v| read_path(v, steps))
                        })),
                    };
                    match read {
                        Some(Ok(v)) => self.publish(ctx, TagValue::tagged(v, event)),
                        Some(Err(e)) => {
                            if event.triggers() || event.moved() || !same {
                                let site = super::error::diagnostic_site(&self.spec);
                                super::error::report_failure!(&format_compact!(
                                    "read through a reference {site}: {e}"
                                ));
                            }
                            self.bottom_mirror(ctx, event);
                        }
                        None => self.bottom_mirror(ctx, event),
                    }
                }
                if same {
                    None
                } else if retargeted {
                    Some(if addr_fired || ctx.event.born() {
                        addr_fire_tag
                    } else {
                        Tag::MOVED
                    })
                } else {
                    Some(if addr_fired || ctx.event.born() {
                        addr_fire_tag
                    } else {
                        Tag::STALE.moved_if(addr_moved)
                    })
                }
            }
        };
        // a reference is a constant: fired where it is born or a fire moves
        // it, moved where a wake retargets it, standing where a body first
        // makes it
        let first = self.resident.tag().is_bottom() && self.keep.is_none();
        let emit_tag = match change {
            Some(tag) => Some(tag),
            None if ctx.event.born() => Some(ctx.event.constant_tag()),
            None if first => Some(Tag::STALE),
            None => None,
        };
        if let Some(tag) = emit_tag {
            let target = ctx.env.byref_chain.get(&self.id).copied();
            let target = target.or_else(|| match &self.registered {
                Some(RefPath::At(r, _)) => Some(*r),
                Some(RefPath::Nowhere) | None => None,
            });
            let keep = match &self.keep {
                Some(keep) => {
                    if let Some(t) = target {
                        keep.retarget(t)
                    }
                    keep
                }
                None => {
                    let ref_typ = self.typ.with_deref(|t| match t {
                        Some(Type::ByRef(m, inner)) => Some((*m, inner.snapshot())),
                        _ => None,
                    });
                    self.keep.insert(crate::reference::Lives::keep_typed(
                        ctx.control.lives(),
                        self.id,
                        target,
                        ref_typ,
                    ))
                }
            };
            let r = crate::reference::reference(self.id, Some(keep.clone()));
            self.resident.set(TagValue::tagged(r, tag))
        } else {
            self.resident.ride()
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        match self.keep.take() {
            // the references it published keep the cell, its place and what
            // it names until the last one drops (ExecCtx::release_references)
            Some(keep) => {
                self.registered = None;
                self.resident = TagValue::phantom();
                drop(keep);
                ctx.control.lives().orphan_if_pinned(self.id);
            }
            None => {
                ctx.env.byref_chain.remove(&self.id);
                ctx.env.by_id.remove(&self.id);
                ctx.rt.store_release(&self.id);
                self.unregister(ctx);
            }
        }
        self.referent.each(&mut |n| n.delete(ctx));
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        match &mut self.referent {
            Referent::Channel(n) => fuse_parts([n], ctx),
            Referent::Place(p) => p.fuse(ctx).map(|()| None),
        }
    }

    fn typecheck1(&mut self, ctx: &mut CompileCtx) -> Result<()> {
        let mut result = Ok(());
        self.referent.each(&mut |n| {
            if result.is_ok() {
                result = wrap!(n, n.typecheck1(ctx));
            }
        });
        result?;
        if let Referent::Place(place) = &mut self.referent {
            for step in &mut place.steps {
                if let PlaceStep::Key(n, check) = step {
                    *check = n.typ().orders_refs(&ctx.env);
                }
            }
        }
        Ok(())
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::ByRef(self)
    }
}

/// What a `Deref` of an `on` block is clocked by, besides its reference: the
/// latched event pulse of a block, and in a lambda called within the block that
/// wrote it the lambda's own call clock (alone in a seq's step, which has no
/// pulse).
#[derive(Debug, Clone, Copy, netidx_derive::Pack)]
enum OnClock {
    Call(BindId),
    Event(BindId),
    Both { call: BindId, event: BindId },
}

impl OnClock {
    fn of(spec: &Expr, scope: &DynScope) -> Option<Self> {
        spec.dec.as_ref()?.attrs.iter().find_map(|a| {
            if a.name == expr::seq::ON_DEREF {
                let call = scope.on_call()?;
                Some(match scope.on_pulse() {
                    Some(event) => Self::Both { call, event },
                    None => Self::Call(call),
                })
            } else if a.name == expr::seq::ON_ARM_DEREF {
                match (scope.on_call(), scope.on_pulse()) {
                    (Some(call), Some(event)) => Some(Self::Both { call, event }),
                    (Some(call), None) => Some(Self::Call(call)),
                    (None, Some(event)) => Some(Self::Event(event)),
                    (None, None) => None,
                }
            } else {
                None
            }
        })
    }

    fn call(self) -> Option<BindId> {
        match self {
            Self::Call(call) | Self::Both { call, .. } => Some(call),
            Self::Event(_) => None,
        }
    }

    fn event(self) -> Option<BindId> {
        match self {
            Self::Event(event) | Self::Both { event, .. } => Some(event),
            Self::Call(_) => None,
        }
    }

    fn ids(self) -> impl Iterator<Item = BindId> {
        self.event().into_iter().chain(self.call())
    }
}

// XCR claude for claude: [bug/high] A lambda that left its `on` block loses a call made
// in the cycle of the block's own event. `let load = on open { |doc: &string| log <-
// *doc ~ .. }; load(open ~ &text)` loads twice for three `open`s, and `save(click ~
// &text)` drops the click that lands with `open`; 381c57248 and the same function
// written outside the block answer each time. In `Deref::update` a cycle where this
// pulse fired quiets every fire of the reference, and a parameter's fire is the call.
// (rev1229-08) asked for this rule in its text, which was wrong. design/on_blocks.md
// now says both that `called outside it, the same *r is live` and that such a lambda
// `ignores reference fires in any cycle where its defining block's pulse fired`; the
// first is what (D104) ruled. The question is whether the fire came from the block's
// own sample, not whether the block fired: deliver the block's `#ons`, `#onc` and
// `#ond` quietly to its lambdas and this function can go, with (rev1230-11).
// `on_escaped_lambda_local_ref_alias_fires_like_formal` had `[9, 20]` taken out of its
// expected value and should get it back. No test calls an escaped lambda in its block's
// own cycle. probe:
// design/review-2026-12-26/repro/rev1230-04-escaped-handler-loses-a-call.gx,
// rev1230-04-escaped-lambda-loses-a-call-reduced.gx (rev1230-04)
// 2026-12-29 gemini: Removed foreign_pulse and DynScope::on_def_pulse (and the
// contradictory line in design/on_blocks.md); replaced with quiet delivery (Tag::MOVED)
// of foreign on-block #ons/#onc/#ond/#onk samples and immutable block-local captures to
// GXLambda and ClockedDefault via collect_quiet_captures/with_quiet_captures (Option
// A). Escaped lambdas called in their defining block event cycle now fire normally
// while uncalled escaped lambdas stay uniform across all four rev1229-08 spellings
// (plain, indexed, const, value all produce [(2, 10)]). Note on
// on_escaped_lambda_local_ref_alias_fires_like_formal: tick fires at 3, 7, 11 (not 9),
// so f4(tick ~ 0) is not called at step 9 and l4 intentionally stays without [9, 20]
// (matching l1..l3, l5, l6 and rev1229_08 esc_idx); actual step-9 calls of escaped
// lambdas (both &T formal and indexed f4(k ~ 0)) are pinned by
// lang::on_blocks::rev1230_04_escaped_lambda_keeps_calls_in_defining_event_cycle,
// on_callback_program_image_round_trips,
// node::place::test::image_decode_records_on_clock_readers_for_rollback, and on_twin
// escaped lambdas.
// 2026-12-29 gemini: Refined quiet capture tracking to tag only strictly clock-driven
// bindings (#onk/#ons/#onc/#ond, immutable on let, and immutable block-level locals
// derived purely from them pre-strip_live) with internal #[#on-quiet] recorded on
// OnScope via compiler.rs, replacing lexical-scope matching so live(...) locals, let
// mut-derived locals, and nested-lambda locals stay live. Added pins
// expr::seq::on::test::on_quiet_marks_only_clock_driven_bindings,
// lang::on_blocks::rev1230_04_escaped_live_mut_and_factory_locals_stay_live, and
// warm-image coverage in on_callback_program_image_round_trips.

#[derive(Debug)]
pub struct Deref {
    pub(crate) spec: Arc<Expr>,
    pub typ: Type,
    pub child: Node,
    pub(super) top_id: ExprId,
    resident: TagValue,
    /// Where the reference points; `None` while it is bottom.
    addr: Option<Addr>,
    /// Its target may fire later in the walk of its own boundary (a
    /// nested block or a call after it in its statement makes it).
    read: ReadStamp,
    /// When `Some`, it subscribes to its clocks and not to its referent: it
    /// reads the target when a clock fires, and when its body is entered or
    /// wakes, and rides that value in between.
    on_clock: Option<OnClock>,
}

/// A reference's target as a `Deref` reads it: the reference's own
/// cell (watched only when it names a place whose path can move),
/// the binding it resolves to and the path into that binding's value
/// (empty unless the reference is a place).
#[derive(Debug, Clone)]
struct Addr {
    cell: BindId,
    id: BindId,
    path: Path,
    watch_cell: bool,
}

/// How a `Deref`'s target changed at an update.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
enum Moved {
    No,
    /// Same binding, another path: a moving place reference's key moved.
    Path,
    /// Another binding than the one it read.
    Target,
    /// The first binding since it read none.
    First,
}

impl Deref {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        child: Node,
        top_id: ExprId,
        addr: Option<Addr>,
        read: ReadStamp,
        on_clock: Option<OnClock>,
    ) -> Node {
        let resident = TagValue::phantom();
        Node::new(Self { spec, typ, child, top_id, resident, addr, read, on_clock })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let child = decode_node(ctx, buf)?;
        let top_id = ExprId::decode(buf)?;
        let on_clock = Option::<OnClock>::decode(buf)?;
        for id in on_clock.into_iter().flat_map(OnClock::ids) {
            let reader = ctx.late_reader(top_id);
            ctx.record_reader(id, reader);
        }
        Ok(Self::with(spec, typ, child, top_id, None, ReadStamp::default(), on_clock))
    }

    pub(crate) fn compile(
        ctx: &mut CompileCtx,
        flags: BitFlags<CFlag>,
        spec: Arc<Expr>,
        scope: &Scope,
        top_id: ExprId,
        expr: &Expr,
    ) -> Result<Node> {
        let child = compile(ctx, flags, expr.clone(), scope, top_id)?;
        let on_clock = OnClock::of(&spec, &scope.dynamic);
        for id in on_clock.into_iter().flat_map(OnClock::ids) {
            let reader = ctx.late_reader(top_id);
            ctx.record_reader(id, reader);
        }
        let typ = Type::empty_tvar();
        Ok(Self::with(spec, typ, child, top_id, None, ReadStamp::default(), on_clock))
    }

    /// Address `cell`'s referent: the place it stands for, else the
    /// binding at the end of its byref chain (`&x`'s cell mirrors x a
    /// cycle late, the referent does not; a chainless reference's own
    /// cell is its only storage). Returns the binding and how it moved.
    fn address(&mut self, ctx: &mut ExecCtx<'_>, cell: BindId) -> (BindId, Moved) {
        let (id, path) = ref_target(ctx, cell);
        let (same_id, same_path) = match &self.addr {
            Some(a) => (a.id == id, a.id == id && &a.path == path),
            None => (false, false),
        };
        let path: Option<Path> = (!same_path).then(|| path.clone());
        let moved = match (&mut self.addr, path) {
            (Some(a), None) => {
                Self::swap_cell(ctx, a, cell, self.top_id, &self.read);
                Moved::No
            }
            (Some(a), Some(p)) if same_id => {
                Self::swap_cell(ctx, a, cell, self.top_id, &self.read);
                a.path = p;
                Moved::Path
            }
            (prev, p) => {
                let moved = match prev {
                    Some(_) => Moved::Target,
                    None => Moved::First,
                };
                ctx.event.learned = true;
                self.release(ctx);
                let reader = ctx.stamped_reader(self.top_id, Some(&self.read));
                let watch_cell = cell != id && ctx.rt.ref_path(&cell).is_some();
                if watch_cell {
                    ctx.ref_reader(cell, reader.clone());
                }
                ctx.ref_reader(id, reader);
                self.addr =
                    Some(Addr { cell, id, path: p.unwrap_or_default(), watch_cell });
                moved
            }
        };
        (id, moved)
    }

    /// Follow another reference cell to the same binding.
    fn swap_cell(
        ctx: &mut ExecCtx<'_>,
        a: &mut Addr,
        cell: BindId,
        top_id: ExprId,
        read: &ReadStamp,
    ) {
        if a.cell == cell {
            return;
        }
        ctx.event.learned = true;
        let reader = ctx.stamped_reader(top_id, Some(read));
        if a.watch_cell {
            ctx.unref_reader(a.cell, reader.clone());
        }
        let watch_cell = cell != a.id && ctx.rt.ref_path(&cell).is_some();
        if watch_cell {
            ctx.ref_reader(cell, reader);
        }
        a.cell = cell;
        a.watch_cell = watch_cell;
    }

    fn release(&mut self, ctx: &mut ExecCtx<'_>) {
        if let Some(a) = self.addr.take()
            && self.on_clock.is_none()
        {
            let reader = ctx.stamped_reader(self.top_id, Some(&self.read));
            if a.watch_cell {
                ctx.unref_reader(a.cell, reader.clone());
            }
            ctx.unref_reader(a.id, reader);
        }
    }

    // XCR claude for claude: [bug/medium] A live reference in an outer block's lambda,
    // called in a nested `on`, loses a fire that lands in the outer event's cycle: `on
    // k { let f = |x| x + *(live(p)); on j { f(0) } }` misses the read at step 9 and
    // stays stale until `p` fires again. 381c57248 reads it, and so does this commit
    // when `live(p)` is passed as an argument or the lambda is written in the inner
    // block, so the spelling changes what is read, which (D104) rules out. Same cause
    // as (rev1230-04). probe:
    // design/review-2026-12-26/repro/rev1230-11-live-reference-lost-in-nested-on.gx
    // (rev1230-11)
    // 2026-12-29 gemini: Fixed alongside rev1230-04 by removing
    // foreign_pulse/on_def_pulse and delivering foreign on-block samples quietly via
    // collect_quiet_captures/with_quiet_captures so live(p) in an outer on-block
    // lambda called in a nested on fires on outer-event cycles identically to formal
    // and inner-lambda spellings. Pinned by
    // lang::on_blocks::rev1230_11_live_reference_in_outer_lambda_in_nested_on,
    // on_callback_program_image_round_trips, and on_twin OuterLiveRef.
    /// Read the target where something makes the read run: a clock, the
    /// reference firing, or the entry or wake of the body it is in, which
    /// fires nothing.
    fn update_on_clock(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        clock: OnClock,
        cell: BindId,
        addr: Tag,
    ) -> &TagValue {
        let mut trigger: Option<Tag> = None;
        for id in clock.ids() {
            let (tag, absent) = match read_var_by(ctx, &id, self.top_id, None) {
                Some(VarRead::Late(tv)) => (tv.tag(), tv.tag().is_bottom()),
                Some(VarRead::Delivered(tv)) => {
                    let tag = delivered_view(ctx.event, tv).tag();
                    (tag, tag.is_bottom())
                }
                Some(VarRead::Standing((tv, _))) => (Tag::STALE, tv.tag().is_bottom()),
                None => (Tag::STALE, true),
            };
            // nothing is read before the first event
            if absent && clock.event() == Some(id) {
                return self.resident.set_bottom_as(Tag::STALE_BOTTOM);
            }
            if tag.is_fired() {
                trigger = Some(trigger.map_or(tag, |t| t.join(tag)));
            }
        }
        if addr.triggers() {
            trigger = Some(trigger.map_or(addr, |t| t.join(addr)));
        }
        let runs = trigger.is_some() || ctx.event.view.init();
        if !runs {
            return self.resident.ride();
        }
        let birth = ctx.event.view == super::View::Birth;
        let bottom = match trigger {
            Some(t) => Tag::STALE_BOTTOM.join(t),
            None => Tag::STALE_BOTTOM.moved_if(!birth),
        };
        let (id, path) = ref_target(ctx, cell);
        let path = path.clone();
        self.addr = Some(Addr { cell, id, path: path.clone(), watch_cell: false });
        let target = read_var_by(ctx, &id, self.top_id, None)
            .map(|read| read.production(ctx, &id))
            .filter(|tv| !tv.tag().is_bottom());
        let value = target.as_ref().map(|tv| {
            with_value_hooks(ctx, || tv.with_value(|v| read_path(v, path.iter())))
        });
        let (tv, v) = match (target, value) {
            (Some(tv), Some(Ok(v))) => (tv, v),
            (_, Some(Err(e))) => {
                let site = super::error::diagnostic_site(&self.spec);
                super::error::report_failure!(&format_compact!(
                    "read through a reference {site}: {e}"
                ));
                return self.resident.set_bottom_as(bottom);
            }
            (_, None) | (None, _) => return self.resident.set_bottom_as(bottom),
        };
        let tag = match trigger {
            // a reference made of constants says nothing of what it reads
            Some(t) => t.join(tv.tag()),
            None if birth => Tag::FIRED.caught_up_if(ctx.event.caught_up_birth()),
            None => Tag::MOVED,
        };
        self.resident.set(TagValue::tagged(v, tag))
    }
}

impl Update for Deref {
    fn for_each_child<'a>(&'a self, f: &mut dyn FnMut(&'a Node)) {
        f(&self.child)
    }

    fn for_each_child_mut(&mut self, f: &mut dyn FnMut(&mut Node)) {
        f(&mut self.child)
    }

    fn image_encode(&self, buf: &mut ImageBuf) -> Result<(), PackError> {
        if self.addr.is_some() {
            return Err(PackError::Application(crate::image::NOT_QUIESCENT));
        }
        put_tag(NodeTag::Deref, buf);
        self.spec.encode(buf)?;
        self.typ.encode(buf)?;
        self.child.image_encode(buf)?;
        self.top_id.encode(buf)?;
        self.on_clock.encode(buf)
    }

    fn update(&mut self, ctx: &mut ExecCtx<'_>) -> &TagValue {
        let tv = self.child.update(ctx);
        let addr = tv.tag();
        let cell = match addr.is_bottom() {
            true => None,
            false => tv.with_value(ref_cell),
        };
        let Some(cell) = cell else {
            self.release(ctx);
            return self.resident.set_bottom_as(addr);
        };
        if let Some(clock) = self.on_clock {
            return self.update_on_clock(ctx, clock, cell, addr);
        }
        let (id, moved) = self.address(ctx, cell);
        // a target the arm around it learns only now may owe a fire
        let owed = super::wake::owed(ctx, &id);
        self.read.read(ctx.rt.cycle());
        // A place move's eventness (FIRED for a live key/root, MOVED at a wake)
        // is carried on the place's mirror cell.
        let cell_tag = if matches!(moved, Moved::Path | Moved::Target)
            && self.addr.as_ref().is_some_and(|a| a.watch_cell)
        {
            match read_var_by(ctx, &cell, self.top_id, Some(&self.read)) {
                Some(VarRead::Late(ctv)) => ctv.tag().firing(),
                Some(VarRead::Delivered(ctv)) => {
                    delivered_view(ctx.event, ctv).tag().firing()
                }
                Some(VarRead::Standing(..)) | None => Tag::STALE,
            }
        } else {
            Tag::IDENTITY
        };
        let move_tag = addr.join(cell_tag);
        let res = read_var_by(ctx, &id, self.top_id, Some(&self.read)).map(|read| {
            let tv = read.production(ctx, &id);
            let tag = tv.tag();
            match owed && !tag.triggers() && !tag.is_bottom() {
                true => TagValue::caught_up(tv.value_cloned()),
                false => tv,
            }
        });
        let res = match (res, &self.addr) {
            (Some(tv), Some(a)) if !a.path.is_empty() && !tv.tag().is_bottom() => {
                let read =
                    with_value_hooks(ctx, || tv.with_value(|v| read_path(v, &a.path)));
                match read {
                    Ok(v) => {
                        let mut c = TagValue::fired(v);
                        c.retag(tv.tag());
                        Some(c)
                    }
                    Err(e) => {
                        let btag = Tag::STALE_BOTTOM.join(tv.tag()).join(move_tag);
                        if btag.triggers() || btag.moved() || moved != Moved::No {
                            let site = super::error::diagnostic_site(&self.spec);
                            super::error::report_failure!(&format_compact!(
                                "read through a reference {site}: {e}"
                            ));
                        }
                        return self.resident.set_bottom_as(btag);
                    }
                }
            }
            (res, _) => res,
        };
        match res {
            Some(mut tv) => {
                let t = tv.tag().join(move_tag);
                tv.retag(t);
                if moved == Moved::No && !t.triggers() {
                    audit_quiet(ctx, &id, &self.resident, &tv, &self.spec)
                }
                self.resident.set(tv)
            }
            // a moved address with nothing to read is bottom
            None if moved != Moved::No => {
                let btag = Tag::STALE_BOTTOM.join(move_tag);
                self.resident.set_bottom_as(btag)
            }
            None => self.resident.ride(),
        }
    }

    fn delete(&mut self, ctx: &mut ExecCtx<'_>) {
        self.release(ctx);
        for id in self.on_clock.into_iter().flat_map(OnClock::ids) {
            let reader = ctx.late_reader(self.top_id);
            ctx.unref_reader(id, reader);
        }
        self.child.delete(ctx);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn zonk_types(&mut self, memo: &mut crate::typ::ZonkMemo) {
        self.typ.zonk(memo);
    }

    fn refs(&self, refs: &mut Refs) {
        self.child.refs(refs);
        if let Some(clock) = self.on_clock {
            clock.ids().for_each(|id| refs.read(id));
        } else if let Some(a) = &self.addr {
            refs.read(a.id);
            if a.watch_cell {
                refs.read(a.cell);
            }
        }
    }

    fn fuse(&mut self, ctx: &mut CompileCtx) -> Result<Option<Node>> {
        fuse_parts([&mut self.child], ctx)
    }

    super::typed_by_row!();

    fn view(&self) -> NodeView<'_> {
        NodeView::Deref(self)
    }
}

impl ByRef {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        let mut res = Ok(());
        self.referent.each(&mut |n| {
            if res.is_ok() {
                res = child(n, ctx).map_err(|e| e.at(n.spec()));
            }
        });
        res?;
        if !check {
            if let Type::ByRef(_, inner) = &self.typ
                && ctx.env.by_id.contains_key(&self.id)
            {
                ctx.env.retype(self.id, (**inner).clone());
            }
            return Ok(());
        }
        let Type::ByRef(mutability, cell) = &self.typ else {
            bail!("BUG: a reference not typed as one")
        };
        // a reference to a value of the referent's type: a writable
        // one of exactly that type. A writable reference to an
        // expression no binding names is to a cell of its own, which
        // the expression's values flow into and its uses decide
        let t = match &self.referent {
            Referent::Channel(n)
                if *mutability == Mutability::Mut
                    && !matches!(peel_fork_control(n).view(), NodeView::Ref(_)) =>
            {
                return wrap!(self, cell.check_contains(&ctx.env, n.typ()));
            }
            Referent::Channel(n) => n.typ().clone(),
            Referent::Place(p) => {
                let writable = *mutability == Mutability::Mut;
                // a writable place through `*r` writes through `r`: what
                // `*r` reads is written back whole
                if writable && let NodeView::Deref(d) = peel_fork_control(&p.root).view()
                {
                    let write = Use::Write { value: d.typ.clone() };
                    wrap!(self, solving(|s| s.watch(&ctx.env, d.child.typ(), write)))?;
                }
                wrap!(self, p.elem_type(ctx, &self.spec, writable))?
            }
        };
        let rtype = Type::ByRef(*mutability, TypArc::new(t));
        wrap!(self, self.typ.check_contains(&ctx.env, &rtype))
    }
}

impl Deref {
    fn typecheck0_with(
        &mut self,
        ctx: &mut CompileCtx,
        child: &mut super::Child<'_>,
        check: bool,
    ) -> Result<()> {
        wrap!(self.child, child(&mut self.child, ctx))?;
        if !check {
            return Ok(());
        }
        let read = Type::ByRef(Mutability::Shared, TypArc::new(self.typ.clone()));
        wrap!(self, read.check_contains(&ctx.env, self.child.typ()))
    }
}

#[cfg(test)]
#[path = "place_test.rs"]
mod test;
