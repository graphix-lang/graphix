//! Places: a reference into a value (design/place_references.md). A
//! reference to `root[i].field` is the root binding plus a path of
//! accessors; a read applies the path to the root's value, a write
//! rebuilds the root's value along it.

use super::{
    VarRead, audit_quiet,
    bind::{Naming, Ref},
    coretraits::with_value_hooks,
    delivered_view, read_var_by, solving,
};
use crate::{
    BindId, CFlag, CompileCtx, ExecCtx, Gc, Node, NodeView, Notify, Refs, Scope, Tag,
    TagValue, Update, abstract_value,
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
use std::any::Any;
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
    /// Did the root or a key fire this cycle?
    fired: bool,
    /// Did the root or a key move quietly this cycle?
    moved: bool,
}

/// The binding a place's root stands for and the path already under
/// it (a dereferenced place reference composes); `None` while a
/// dereferenced reference is bottom.
fn root_place(root: &Node) -> Option<(BindId, &Path)> {
    let any = &**root as &dyn Any;
    match any.downcast_ref::<Ref>() {
        Some(r) => Some((r.id, Path::empty())),
        None => {
            let a = any.downcast_ref::<Deref>()?.addr.as_ref()?;
            Some((a.id, &a.path))
        }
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
        let mut fired = root.tag().triggers();
        let mut moved = root.tag().moved();
        let mut suffix: LPooled<Vec<Step>> = LPooled::take();
        let mut complete = true;
        for step in &mut self.steps {
            match step {
                PlaceStep::Index(n) => {
                    let tv = n.update(ctx);
                    fired |= tv.tag().triggers();
                    moved |= tv.tag().moved();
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
                    fired |= tv.tag().triggers();
                    moved |= tv.tag().moved();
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
        Resolved { address, root, fired, moved }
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
        descend(&mut self.root, ctx)?;
        let keys = self.steps.iter_mut().filter_map(|s| match s {
            PlaceStep::Index(n) | PlaceStep::Key(n, _) => Some(n),
            PlaceStep::Tuple(_) | PlaceStep::Field(_) => None,
        });
        fuse_parts(keys, ctx).map(|_| ())
    }

    /// Whether the part the steps reach in the type of the binding `r`
    /// names holds a variable a read of the binding copies; where a step
    /// does not resolve, whether what it stands on does.
    fn part_holds_generic(&self, ctx: &CompileCtx, r: &Ref) -> bool {
        let Some(bind) = ctx.env.by_id.get(&r.id) else { return true };
        let mut t = bind.typ.clone();
        for step in &self.steps {
            let Some(mut whole) = t.with_deref(|b| b.cloned()) else {
                return crate::holds_generic(&t);
            };
            if let Type::Ref(_) = &whole {
                match whole.lookup_ref(&ctx.env) {
                    Ok(named) => whole = named,
                    Err(_) => return crate::holds_generic(&whole),
                }
            }
            let part = match (step, &whole) {
                (PlaceStep::Field(n), Type::Struct(fs)) => {
                    fs.iter().find(|(f, ..)| *f == n.name).map(|(_, t, _)| t.clone())
                }
                (PlaceStep::Tuple(i), Type::Tuple(ts)) => ts.get(*i).cloned(),
                (PlaceStep::Index(_), Type::Array(e)) => Some(Type::clone(e)),
                (PlaceStep::Key(..), Type::Map(m)) => Some(m.value.clone()),
                _ => None,
            };
            match part {
                Some(part) => t = part,
                None => return crate::holds_generic(&whole),
            }
        }
        crate::holds_generic(&t)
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
                    let at = Type::Array(Gc::new(et.clone()));
                    at.check_contains(&ctx.env, &cur)?;
                    if writable {
                        cur.check_contains(&ctx.env, &at)?
                    }
                    et
                }
                // XCR gemini for gemini: [bug/high] `Place::elem_type` for
                // `PlaceStep::Key` neither constrains the map key type with
                // `Bound::Ordered` when `writable` nor checks
                // `bounds::lookup_key_compared` when read-only. For a writable map
                // place `&mut m{k}` on an inferred map, `cur.check_contains(&ctx.env,
                // &mt)` widens `m`'s key type to accept unorderable values (functions,
                // references, abstract types without `Ord`), inserting them into the
                // `Map` ordered by nondeterministic internal IDs; for a read-only place
                // `&m{k}`, `kt.check_contains(&ctx.env, k.typ())` widens `kt` instead
                // of checking comparability, accepting incompatible keys like
                // `&ro{"oops"}` on `Map<i64, string>`. Constrain `kt` with
                // `Bound::Ordered` (matching `Map::typecheck0_with`) when `writable`,
                // and call `bounds::lookup_key_compared(&ctx.env, &cur, k.typ())`
                // (matching `MapRef::typecheck0_with`) when read-only. probe:
                // design/review-2026-12-12/repro/c-bind-map-place-key.gx (c-bind-04)
                // 2026-12-13 gemini: Constrained PlaceStep::Key key type with
                // Bound::Ordered when writable and checked bounds::lookup_key_compared
                // when read-only in Place::elem_type; pinned in
                // lang::cr_w2c::c_bind_04_*.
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
                let mut place = Place::compile(ctx, flags, scope, top_id, root, specs)?;
                // a writable place in a generalized binding is its scheme's
                if let Mutability::Mut = mutability
                    && let Some(r) = place.root.downcast_mut::<Ref>()
                {
                    r.naming = Naming::Named;
                }
                (
                    Referent::Place(place),
                    Type::ByRef(mutability, Gc::new(Type::empty_tvar())),
                )
            }
            None => {
                let child = compile(ctx, flags, expr.unparen().clone(), scope, top_id)?;
                let named = match (&*child as &dyn Any).downcast_ref::<Ref>() {
                    Some(c) => {
                        ctx.env.byref_chain.insert(id, c.id);
                        true
                    }
                    None => false,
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
                    };
                    ctx.env.by_id.insert(id, Arc::new(cell));
                }
                (Referent::Channel(child), Type::ByRef(mutability, Gc::new(referent)))
            }
        };
        // a binding a writable reference names is written as a `<-` target
        // is: a wake keeps its last write, and a call through it dispatches
        if let Mutability::Mut = mutability {
            let (named, place) = match &referent {
                Referent::Place(p) => {
                    ((&*p.root as &dyn Any).downcast_ref::<Ref>(), Some(p))
                }
                Referent::Channel(c) => ((&**c as &dyn Any).downcast_ref::<Ref>(), None),
            };
            if let Some(r) = named {
                if let Some(bind) = ctx.env.by_id.get(&r.id) {
                    super::check_same_module_write(bind, scope, true)
                        .map_err(|e| e.at(&spec))?;
                }
                if narrows_generic(ctx, r)
                    && place.is_none_or(|p| p.part_holds_generic(ctx, r))
                {
                    return Err(narrowing_refusal(ctx, r).at(&spec));
                }
                ctx.mark_connect_target(r.id).map_err(|e| e.at(&spec))?;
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

    // XCR gemini for gemini: [bug/medium] `ByRef::publish` leaks the previous
    // run's written value across `seq` / `fresh` rebirth for a chainless
    // `&mut <expr>` whose initializer is bottom (e.g. `let r = &mut never()`).
    // On Run 2 (`View::Step`) or `fresh` re-entry (`View::Birth`), `never()`
    // returns `Tag::STALE_BOTTOM` (`!triggers()`, `ctx.event.init()` true), and
    // `holds` sees `self.is_mut_cell(ctx)` with a non-bottom stored value from
    // Run 1 and skips resetting the cell. Unlike `Bind::update`, `ByRef::publish`
    // omits `!(ctx.event.born() && tv.tag().is_bottom())`. Add that guard to
    // `holds` so chainless `&mut` cells with bottom initializers reset to bottom
    // at birth. (nd-07)
    // 2026-12-10 gemini: Added !(ctx.event.born() && tv.tag().is_bottom()) to
    // holds in ByRef::publish so chainless &mut <bottom> cells reset to bottom on
    // Birth and Step rebirth while retaining written values across Wake.
    // Regression tests: graphix-compiler
    // node::place::tests::chainless_mut_never_resets_cell_to_bottom_on_birth_and_step
    // and graphix-tests
    // lang::byref::chainless_mut_never_resets_across_fresh_and_seq_rebirth.
    // 2026-12-12 gemini: Reopened in 2026-12-12 review: [high/bug] When
    // `ByRef::publish` (after `nd-07`) resets a previously non-bottom chainless
    // `&mut` cell to bottom (or another quiet value) at birth/step rebirth
    // (`ctx.event.born()`), it writes unmoved `Tag::STALE_BOTTOM` via `ctx.stand`
    // without `Tag::MOVED`, and `Bind::update` similarly calls `ctx.deliver` with
    // unmoved `Tag::STALE_BOTTOM` when resetting a written `let s = never()`. Awake
    // outer `View::Cycle` readers holding an escaped reference then violate the
    // quiet-reader invariant: `GRAPHIX_QUIET=audit` panics in `audit_standing`, while
    // direct `*h` reads bottom and downstream `let v = *h` / `any(*h, never())` /
    // `*held + 1` stay stuck at the previous run's written value forever. When a
    // birth reset replaces a differing stored value from a quiet production in
    // `ByRef::publish` and `Bind::update`, mark it `Tag::MOVED` and deliver through
    // `ctx.deliver(..., Notify::Roots)` (`delivered_view` strips `MOVED` back to
    // quiet inside `View::Step`/`View::Birth` while notifying awake `View::Cycle`
    // readers). probe:
    // design/review-2026-12-12/repro/x-xcr-data-nodes-byref-reset-missing-moved.gx
    // 2026-12-13 gemini: Delivered ByRef::publish birth/step reset through
    // ctx.deliver with Tag::MOVED and Notify::Roots whenever stored value differs
    // from reset value (Bind::update half tracked by c-bind-05 in W2-B); pinned in
    // lang::cr_w2c::nd_07_byref_birth_reset_emits_moved.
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
                && !ctx.event.born()
                && ctx.rt.store_get(&self.id).is_some_and(|(v, _)| !v.tag().is_bottom());
            if !holds {
                if ctx.event.born() {
                    let mut tv = tv;
                    if !tv.tag().moved() {
                        let changed =
                            ctx.rt.store_get(&self.id).is_some_and(|(prev, _)| {
                                prev.tag().is_bottom() != tv.tag().is_bottom()
                                    || (!tv.tag().is_bottom()
                                        && prev.with_value(|a| tv.with_value(|b| a != b)))
                            });
                        if changed {
                            tv.retag(tv.tag().moved_if(true));
                        }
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
                let Resolved { address, root, fired, moved } = place.update(ctx);
                let Some(Address { bind, path, steps }) = address else {
                    let lost = matches!(self.registered, Some(RefPath::At(..)));
                    if !matches!(self.registered, Some(RefPath::Nowhere)) {
                        ctx.rt.set_ref_path(self.id, RefPath::Nowhere);
                        self.registered = Some(RefPath::Nowhere);
                    }
                    if lost {
                        let btag = if fired || ctx.event.born() {
                            Tag::FRESH_BOTTOM
                        } else {
                            Tag::STALE_BOTTOM.moved_if(true)
                        };
                        self.bottom_mirror(ctx, btag);
                        return self.resident.set_bottom_as(btag);
                    }
                    return self.resident.set_bottom(ctx.event.born());
                };
                let was_registered = self.registered.is_some();
                let same = matches!(&self.registered,
                    Some(RefPath::At(r, p)) if *r == bind && p == path);
                let retargeted = !same && was_registered;
                let mirror_moved = moved || retargeted;
                if !same {
                    let to = RefPath::At(bind, path.clone());
                    ctx.rt.set_ref_path(self.id, to.clone());
                    self.registered = Some(to);
                }
                // the cell mirrors the element, read through the address;
                // a bottom root sets it bottom
                if fired || mirror_moved || !same || ctx.event.init() {
                    let event = if fired || ctx.event.born() {
                        Tag::FIRED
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
                    Some(if fired || ctx.event.born() { Tag::FIRED } else { Tag::MOVED })
                } else {
                    Some(if fired || ctx.event.born() {
                        Tag::FIRED
                    } else {
                        Tag::STALE.moved_if(moved)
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
            None if ctx.event.born() => Some(Tag::FIRED),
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

/// The non-bottom eventness/movedness of `tag`, stripping any taint bit.
fn event_tag(tag: Tag) -> Tag {
    if tag.triggers() {
        Tag::FIRED
    } else if tag.moved() {
        Tag::MOVED
    } else {
        Tag::STALE
    }
}

impl Deref {
    fn with(
        spec: Arc<Expr>,
        typ: Type,
        child: Node,
        top_id: ExprId,
        addr: Option<Addr>,
        read: ReadStamp,
    ) -> Node {
        let resident = TagValue::phantom();
        Node::new(Self { spec, typ, child, top_id, resident, addr, read })
    }

    pub(crate) fn image_decode(
        ctx: &mut ExecCtx<'_>,
        buf: &mut &[u8],
    ) -> Result<Node, PackError> {
        let spec = Arc::new(Expr::decode(buf)?);
        let typ = Type::decode(buf)?;
        let child = decode_node(ctx, buf)?;
        let top_id = ExprId::decode(buf)?;
        Ok(Self::with(spec, typ, child, top_id, None, ReadStamp::default()))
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
        let typ = Type::empty_tvar();
        Ok(Self::with(spec, typ, child, top_id, None, ReadStamp::default()))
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
        if let Some(a) = self.addr.take() {
            let reader = ctx.stamped_reader(self.top_id, Some(&self.read));
            if a.watch_cell {
                ctx.unref_reader(a.cell, reader.clone());
            }
            ctx.unref_reader(a.id, reader);
        }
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
        self.top_id.encode(buf)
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
                Some(VarRead::Late(ctv)) => event_tag(ctv.tag()),
                Some(VarRead::Delivered(ctv)) => {
                    event_tag(delivered_view(ctx.event, ctv).tag())
                }
                Some(VarRead::Standing(..)) | None => Tag::STALE,
            }
        } else {
            Tag::STALE
        };
        let move_tag = addr.join(cell_tag);
        let res = read_var_by(ctx, &id, self.top_id, Some(&self.read)).map(|read| {
            let tv = read.production(ctx, &id);
            let tag = tv.tag();
            match owed && !tag.triggers() && !tag.is_bottom() {
                true => TagValue::fired(tv.value_cloned()),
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
        self.child.delete(ctx);
    }

    fn spec(&self) -> &Expr {
        &self.spec
    }

    fn typ(&self) -> &Type {
        &self.typ
    }

    fn refs(&self, refs: &mut Refs) {
        self.child.refs(refs);
        if let Some(a) = &self.addr {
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

/// Whether a writable reference to `r` could narrow a binding generalized
/// before the reference compiled.
fn narrows_generic(ctx: &CompileCtx, r: &Ref) -> bool {
    ctx.env.poly_binds.contains(&r.id) && ctx.generalized_earlier(r.id)
}

fn narrowing_refusal(ctx: &CompileCtx, r: &Ref) -> anyhow::Error {
    let (name, hint) = match ctx.env.by_id.get(&r.id) {
        Some(bind) => super::generic_target(&ctx.env, bind),
        None => (format_compact!("{}", r.spec), ""),
    };
    anyhow::anyhow!(
        "{name} is generic, and a writable reference to it would let a write narrow it: \
         write it with <- a value as general{hint}"
    )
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
                if *mutability == Mutability::Mut && !(&**n as &dyn Any).is::<Ref>() =>
            {
                return wrap!(self, cell.check_contains(&ctx.env, n.typ()));
            }
            Referent::Channel(n) => n.typ().clone(),
            Referent::Place(p) => {
                let writable = *mutability == Mutability::Mut;
                // a writable place through `*r` writes through `r`: what
                // `*r` reads is written back whole
                if writable
                    && let Some(d) = (&*p.root as &dyn Any).downcast_ref::<Deref>()
                {
                    let write = Use::Write { value: d.typ.clone() };
                    wrap!(self, solving(|s| s.watch(&ctx.env, d.child.typ(), write)))?;
                }
                wrap!(self, p.elem_type(ctx, &self.spec, writable))?
            }
        };
        let rtype = Type::ByRef(*mutability, Gc::new(t));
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
        let read = Type::ByRef(Mutability::Shared, Gc::new(self.typ.clone()));
        wrap!(self, read.check_contains(&ctx.env, self.child.typ()))
    }
}

#[cfg(test)]
mod tests {
    use super::*;
    use netidx_value::ValArray;

    #[test]
    fn key_type_check_does_not_change_place_identity() {
        assert_eq!(Step::Key(Value::I64(1), false), Step::Key(Value::I64(1), true));
    }

    #[test]
    fn map_paths_refuse_reference_keys() {
        let key = crate::reference::reference(BindId::new(), None);
        let root = Value::Map(netidx_value::Map::new());
        let path = [Step::Key(key, true)];
        assert!(
            read_path(&root, &path)
                .unwrap_err()
                .to_string()
                .contains("references have no order")
        );
        assert!(
            write_path(&root, &path, Value::I64(1))
                .unwrap_err()
                .to_string()
                .contains("references have no order")
        );
    }

    #[cfg(target_os = "linux")]
    #[test]
    fn retained_path_prefixes_use_linear_memory() {
        const CHILD: &str = "GRAPHIX_PATH_MEMORY_CHILD";
        if std::env::var_os(CHILD).is_none() {
            let out = std::process::Command::new(std::env::current_exe().unwrap())
                .args([
                    "--exact",
                    "node::place::tests::retained_path_prefixes_use_linear_memory",
                    "--nocapture",
                ])
                .env(CHILD, "1")
                .output()
                .unwrap();
            assert!(
                out.status.success(),
                "{}\n{}",
                String::from_utf8_lossy(&out.stdout),
                String::from_utf8_lossy(&out.stderr)
            );
            return;
        }
        let rss = || {
            let status = std::fs::read_to_string("/proc/self/status").unwrap();
            status
                .lines()
                .find_map(|l| l.strip_prefix("VmRSS:"))
                .unwrap()
                .split_whitespace()
                .next()
                .unwrap()
                .parse::<usize>()
                .unwrap()
        };
        let before = rss();
        let mut paths: LPooled<Vec<Path>> = LPooled::take();
        let mut path = Path::new();
        for _ in 0..3_000 {
            path.push(Step::Index(0));
            paths.push(path.clone());
        }
        let used = rss().saturating_sub(before);
        assert!(used < 32 * 1024, "3000 retained prefixes used {used} KiB");
        assert_eq!(paths.last().unwrap().len(), 3_000);
    }

    #[test]
    fn unchanged_path_reuses_its_link_and_pack_order() {
        let mut prefix = Path::new();
        prefix.push(Step::Index(2));
        let suffix = [Step::Field(arcstr::literal!("a")), Step::Index(-1)];
        let mut path = Path::new();
        path.set(&prefix, &suffix);
        let previous = path.clone();
        path.set(&prefix, &suffix);
        assert!(path.same_link(&previous));
        let flat: Path =
            [Step::Index(2), Step::Field(arcstr::literal!("a")), Step::Index(-1)]
                .as_slice()
                .into();
        assert_eq!(path, flat);
        let mut encoded = bytes::BytesMut::new();
        path.encode(&mut encoded).unwrap();
        assert_eq!(encoded.len(), path.encoded_len());
        let mut expected = bytes::BytesMut::new();
        flat.encode(&mut expected).unwrap();
        assert_eq!(encoded, expected);
        assert_eq!(Path::decode(&mut encoded.freeze()).unwrap(), path);
    }

    #[test]
    fn deep_shared_path_drops_on_a_small_stack() {
        std::thread::Builder::new()
            .stack_size(512 * 1024)
            .spawn(|| {
                let mut path = Path::new();
                for _ in 0..50_000 {
                    path.push(Step::Index(0));
                }
                assert_eq!(path.iter().count(), 50_000);
                drop(path);
            })
            .unwrap()
            .join()
            .unwrap();
    }

    /// A path is as long as a chain of place references, so a write
    /// along it must not take a frame per step.
    #[test]
    fn deep_write_keeps_a_flat_stack() {
        const DEPTH: usize = 50_000;
        std::thread::Builder::new()
            .stack_size(512 * 1024)
            .spawn(|| {
                let mut root =
                    Value::Array(ValArray::from_iter_exact(std::iter::empty()));
                for _ in 0..DEPTH {
                    root = Value::Array(ValArray::from_iter_exact(std::iter::once(root)));
                }
                let path: Path = vec![Step::Index(0); DEPTH].as_slice().into();
                let written = write_path(&root, &path, Value::I64(7)).unwrap();
                assert_eq!(read_path(&written, &path).unwrap(), Value::I64(7));
            })
            .expect("spawn")
            .join()
            .expect("the write panicked");
    }

    #[test]
    fn chainless_mut_never_resets_cell_to_bottom_on_birth_and_step() -> Result<()> {
        let mut state = crate::rt::GXRt::new_state()?;
        let scope = Scope::root();
        let e = crate::expr::parser::parse_one("&mut never()")?;
        let mut node = crate::node::compiler::compile(
            &mut state.cx,
            BitFlags::empty(),
            e,
            &scope,
            ExprId::new(),
        )?;
        let cell = match node.view() {
            NodeView::ByRef(br) => br.id,
            _ => panic!("expected ByRef"),
        };
        let mut ctx = state.view();
        ctx.apply_deferred();

        // Run 1: birth stands bottom, then a write through `*r <- 88` stores 88.
        ctx.under(crate::View::Birth, |ctx| {
            let _ = node.update(ctx);
        });
        ctx.deliver(cell, TagValue::fired(Value::I64(88)), Notify::Walk);
        assert_eq!(
            ctx.rt
                .store_get(&cell)
                .map(|(tv, _)| (tv.tag().is_bottom(), tv.value_cloned())),
            Some((false, Value::I64(88)))
        );

        // Wake (non-birth) keeps the written value.
        ctx.under(crate::View::Wake, |ctx| {
            let _ = node.update(ctx);
        });
        assert_eq!(
            ctx.rt
                .store_get(&cell)
                .map(|(tv, _)| (tv.tag().is_bottom(), tv.value_cloned())),
            Some((false, Value::I64(88)))
        );

        // Rebirth (`View::Birth` and `View::Step`) resets chainless `&mut never()` to bottom.
        for view in [crate::View::Birth, crate::View::Step] {
            ctx.deliver(cell, TagValue::fired(Value::I64(88)), Notify::Walk);
            ctx.under(view, |ctx| {
                let _ = node.update(ctx);
            });
            let (tv, _) = ctx.rt.store_get(&cell).expect("cell stored");
            assert!(
                tv.tag().is_bottom(),
                "chainless &mut never() leaked {:?} across {view:?}",
                tv.value_cloned()
            );
        }
        Ok(())
    }
}
