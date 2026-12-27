//! The runtime box of a Graphix-minted abstract type: a value of
//! `type T = Abstract<rep>` is a `Value::Abstract` carrying the type's
//! identity and its payload, minted only by the constructor `T(..)`.

use crate::{
    TypSlice,
    typ::{AbstractId, ResolvedRef, Type},
};
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError};
use netidx_value::{Abstract, Value, abstract_type::AbstractWrapper};
use poolshark::local::LPooled;
use std::{
    cell::Cell,
    cmp::Ordering,
    fmt,
    hash::{Hash, Hasher},
    ptr,
    sync::{self, LazyLock},
};
use triomphe::Arc;

/// The seam through which user `Eq`/`Ord`/`Display` impls reach
/// `Value`'s own comparison and printing, and `Cast` impls the cast walk
/// and the writers. A frame holding `&mut
/// ExecCtx` loans a type-erased dispatch handle into a thread-local
/// for the duration of an operation (`node::coretraits::
/// with_hooks`); with no loan installed the structural case
/// applies.
#[repr(C)]
#[doc(hidden)]
pub struct ValueHookDispatch {
    /// Type-erased pointer to the context the dispatch borrows
    /// (`ExecCtx<R>`).
    #[doc(hidden)]
    pub state: *mut u8,
    /// `None` means no implementation: take the structural case.
    /// `Some` is always a definite answer.
    #[doc(hidden)]
    pub eq: fn(*mut u8, &GxAbstract, &GxAbstract) -> Option<bool>,
    /// Whether an implementation of `Eq` may decide this value's
    /// equality; when not, equality is the payload's.
    #[doc(hidden)]
    pub eq_applies: fn(*mut u8, &GxAbstract) -> bool,
    /// The part of the value its `Eq` implementation reads, which a hash
    /// takes; `None` when the implementation leaves `hash` out.
    #[doc(hidden)]
    pub hash: fn(*mut u8, &GxAbstract) -> Option<Value>,
    #[doc(hidden)]
    pub cmp: fn(*mut u8, &GxAbstract, &GxAbstract) -> Option<Ordering>,
    #[doc(hidden)]
    pub cmp_applies: fn(*mut u8, &GxAbstract) -> bool,
    #[doc(hidden)]
    pub fmt: fn(*mut u8, &GxAbstract) -> Option<ArcStr>,
    /// `None` means no `Cast` implementation.
    #[doc(hidden)]
    pub to_value: fn(*mut u8, &GxAbstract) -> Option<CastHook>,
    /// The value read as the abstract type, the `Type::Abstract` given;
    /// `None` means no `Cast` implementation.
    #[doc(hidden)]
    pub from_value: fn(*mut u8, &Type, &Value) -> Option<CastHook>,
    /// Whether the abstract type's `Cast` implementation reads by its
    /// representation (no custom `from_value`).
    #[doc(hidden)]
    pub read_as_rep: fn(*mut u8, &GxAbstract) -> bool,
}

/// What a `Cast` implementation made of a value.
#[doc(hidden)]
pub enum CastHook {
    /// The implementation leaves the method out: the representation.
    Representation,
    /// Its result, `None` when it produced none.
    Ran(Option<Value>),
}

thread_local! {
    static VALUE_HOOKS: Cell<*const ValueHookDispatch> = const { Cell::new(ptr::null()) };
}

/// Run `f` with `h` as the thread's value-hook dispatch (loans nest);
/// the previous dispatch is back when `f` returns or unwinds. `h.state`
/// must stay valid while `f` runs.
#[doc(hidden)]
pub fn with_value_hooks<T>(h: &ValueHookDispatch, f: impl FnOnce() -> T) -> T {
    let _restore = crate::Restore::replace(&VALUE_HOOKS, h as *const ValueHookDispatch);
    f()
}

/// Whether this thread runs under a value-hook loan, which no other
/// thread can share.
pub fn value_hooks_loaned() -> bool {
    VALUE_HOOKS.with(|c| !c.get().is_null())
}

/// Dispatch through the installed handle, which is suspended for the
/// dispatch's duration: the code an implementation runs sees no loan
/// but one it arms itself, so nothing inherits a context it was not
/// lent. The handle is restored on return and on unwind.
fn hooked<T>(f: impl FnOnce(&ValueHookDispatch) -> Option<T>) -> Option<T> {
    let restore = crate::Restore::replace(&VALUE_HOOKS, ptr::null());
    let p = restore.prev();
    if p.is_null() {
        return None;
    }
    // SAFETY: only `with_value_hooks` installs a pointer, and it is the
    // borrow of a handle alive for the whole of that call's `f`.
    f(unsafe { &*p })
}

/// Shared regular-tree key and strong typedef owners for a parametric abstract
/// type's type arguments, keeping referenced `ResolvedRef`s alive past module
/// unload/reload so `Type::is_a` and core-trait dispatch never observe expired
/// weak refs.
#[derive(Debug)]
pub struct ParamsKeyData {
    key: Arc<[u8]>,
    _defs: Box<[sync::Arc<ResolvedRef>]>,
}

/// Shared regular-tree parameter key handle for an abstract value.
pub type ParamsKey = Arc<ParamsKeyData>;

static EMPTY_PARAMS_KEY: LazyLock<ParamsKey> = LazyLock::new(|| {
    Arc::new(ParamsKeyData { key: crate::typ::regular::key(&[]), _defs: Box::from([]) })
});

/// Pre-compute a shared regular-tree parameter key and retain strong owners for
/// all referenced typedef resolutions in `params`.
pub fn params_key_for(params: &[Type]) -> ParamsKey {
    if params.is_empty() {
        return EMPTY_PARAMS_KEY.clone();
    }
    let key = crate::typ::regular::key(params);
    let mut cells = crate::typ::PinnedNodeSet::new();
    let mut defs: LPooled<ahash::AHashMap<usize, sync::Arc<ResolvedRef>>> =
        LPooled::take();
    for p in params {
        p.named_defs(&mut cells, &mut defs);
    }
    Arc::new(ParamsKeyData { key, _defs: defs.drain().map(|(_, d)| d).collect() })
}

#[derive(Clone)]
pub struct GxAbstract {
    #[doc(hidden)]
    pub id: AbstractId,
    /// Load-independent base id used to order values deterministically
    /// across reloads and collection slots (`id` for non-load-private types).
    #[doc(hidden)]
    pub base_id: AbstractId,
    /// The type's name, for rendering (`Counter(5)`); identity is `id`.
    #[doc(hidden)]
    pub name: ArcStr,
    /// The type arguments the value was constructed at, so a core-trait
    /// implementation for one instantiation is told from another's.
    #[doc(hidden)]
    pub params: TypSlice<Type>,
    #[doc(hidden)]
    pub payload: Value,
    /// `params` read as regular trees ([`crate::typ::regular`]), made at
    /// the first comparison and shared among values built at one site:
    /// two instantiations are two values, whatever form each wrote its
    /// parameters in.
    params_key: ParamsKey,
}

impl GxAbstract {
    fn new(id: AbstractId, name: ArcStr, params: TypSlice<Type>, payload: Value) -> Self {
        let params_key = params_key_for(&params);
        Self::new_with_key(id, name, params, params_key, payload)
    }

    fn new_with_key(
        id: AbstractId,
        name: ArcStr,
        params: TypSlice<Type>,
        params_key: ParamsKey,
        payload: Value,
    ) -> Self {
        Self { id, base_id: id.base_id(), name, params, payload, params_key }
    }

    /// Mint a new value with the same abstract type, type arguments, and
    /// cached regular-tree parameter key around `payload`.
    pub fn with_payload(&self, payload: Value) -> Value {
        WRAPPER.wrap(Self {
            id: self.id,
            base_id: self.base_id,
            name: self.name.clone(),
            params: self.params.clone(),
            params_key: self.params_key.clone(),
            payload,
        })
    }

    pub fn has_order_impl(&self) -> bool {
        hooked(|h| (h.cmp_applies)(h.state, self).then_some(())).is_some()
    }

    /// The value's type.
    pub fn typ(&self) -> Type {
        Type::Abstract { id: self.id, params: self.params.clone() }
    }

    pub fn params_key(&self) -> &[u8] {
        &self.params_key.key
    }
}

impl GxAbstract {
    /// The value as a user Display impl prints it, when the hooks are
    /// armed and one applies.
    pub(crate) fn displayed(&self) -> Option<ArcStr> {
        hooked(|h| (h.fmt)(h.state, self))
    }

    /// The data this value is written as, by its `Cast` implementation;
    /// `None` when there is none or the hooks are not armed.
    pub fn to_value(&self) -> Option<CastHook> {
        hooked(|h| (h.to_value)(h.state, self))
    }

    /// Whether this value's `Cast` implementation reads by its representation.
    pub(crate) fn read_as_rep(&self) -> bool {
        hooked(|h| Some((h.read_as_rep)(h.state, self))).unwrap_or(true)
    }
}

/// `v` as a writer writes it: every abstract value in it replaced by the
/// data its `Cast` implementation writes it as, through the hooks, and
/// every tuple, struct, variant and list in its data form
/// ([`crate::rep::strip`]). An abstract value with no implementation, a
/// Rust-backed one included, is refused, and so is an implementation
/// that writes its own type inside itself without end, and a map two of
/// whose keys write as the same data (`"A"` and `` `A ``).
pub fn to_data(v: &Value) -> Result<Value> {
    Ok(rewrite(v, 0, Forms::Strip)?.unwrap_or_else(|| v.clone()))
}

/// [`to_data`] with every tuple, struct, variant and list kept as a
/// value, so what differs or orders apart as a value still does: a
/// store's keys.
pub fn to_marked_data(v: &Value) -> Result<Value> {
    Ok(rewrite(v, 0, Forms::Keep)?.unwrap_or_else(|| v.clone()))
}

#[derive(Clone, Copy, PartialEq)]
enum Forms {
    Strip,
    Keep,
    KeepBareAbstract,
}

/// [`to_data`] or [`to_marked_data`] of `v`, `None` when nothing in it
/// changed; `depth` counts the implementations written through so far.
/// One walk: each level's markers go ([`crate::rep::strip_with`]) or stay
/// ([`crate::rep::map_parts`]) and each abstract writes as its data.
fn rewrite(v: &Value, depth: usize, forms: Forms) -> Result<Option<Value>> {
    crate::stack::ensure_sufficient(|| match v {
        Value::Abstract(_)
            if matches!(forms, Forms::Keep | Forms::KeepBareAbstract)
                && crate::rep::marker_kind(v).is_some() =>
        {
            Ok(None)
        }
        Value::Abstract(_) => {
            let data = match written_as(v, depth)? {
                Written::Representation(g) => g.payload.clone(),
                Written::Ran(d) => d,
            };
            let g = get(v).expect("written_as checked GxAbstract");
            let child_forms = match forms {
                Forms::Strip => Forms::Strip,
                Forms::Keep if !g.read_as_rep() => Forms::KeepBareAbstract,
                Forms::Keep => Forms::Keep,
                Forms::KeepBareAbstract => Forms::KeepBareAbstract,
            };
            let inner = rewrite(&data, depth + 1, child_forms)?.unwrap_or(data);
            Ok(Some(match forms {
                Forms::Strip | Forms::KeepBareAbstract => inner,
                // CR claude for eric: [bug/high] The tag is the type's bare name, with
                // no module and no parameters, and `cast_abstract` reads it back by
                // that name alone. Two members of a union that share a name write as
                // one: `[Id<`User>, Id<`Order>]` and `[ma::Id, mb::Id]` come back from
                // pack as the wrong type with no error, `[Box<i64>, Box<string>]` reads
                // `Box("2")` back as `Box(2)`, and in a db tree keyed by such a union
                // inserting order 1 overwrites user 1. `JsonData` and `TomlData` refuse
                // these unions because the members share a tag; `Data`, which pack and
                // db use, does not, and design/distinct_composite_forms.md, pack's
                // interface and the book say they round-trip. Either refuse a union
                // whose members share a tag where pack and db write and read one (a
                // bound of their own: `Data` is also `sys::net`'s, which is ruled
                // permissive, and the text formats' other refusals do not apply here),
                // or write the module path and the parameters in the tag, which changes
                // the stored format. probe:
                // design/review-2026-12-26/repro/t-rep-pack-same-name-abstracts.sh The
                // choice is D96 in cr-discuss.md. (t-rep-02)
                Forms::Keep => crate::rep::make_abstract(g.name.clone(), inner),
            }))
        }
        v => {
            let mut part = |c: &Value| rewrite(c, depth, forms);
            let data = match forms {
                Forms::Strip => crate::rep::strip_with(v, &mut part)?,
                Forms::Keep | Forms::KeepBareAbstract => {
                    crate::rep::map_parts(v, &mut part)?
                }
            };
            // keys that differ as values may write as the same data
            if let (Value::Map(m), Some(Value::Map(d))) = (v, &data)
                && d.len() < m.len()
            {
                return Err(anyhow!("two keys of a map write as the same data"));
            }
            Ok(data)
        }
    })
}

/// What one abstract value is written as.
pub enum Written<'a> {
    /// Its representation, the payload of the value held.
    Representation(&'a GxAbstract),
    /// What its `Cast` implementation made of it.
    Ran(Value),
}

/// The abstract value `v`, `depth` implementations into a write, as its
/// `Cast` implementation writes it. A reference, a function, a value of a
/// type backed by Rust, a type with no implementation, an implementation that
/// produced nothing and a write through more implementations than a
/// reader could read are refused.
pub fn written_as(v: &Value, depth: usize) -> Result<Written<'_>> {
    if crate::reference::cell(v).is_some() {
        return Err(anyhow!("a reference is not data"));
    }
    let Some(g) = get(v) else {
        return Err(anyhow!(
            "a function or a value of a type backed by Rust is not data"
        ));
    };
    if depth >= MAX_DEPTH {
        return Err(anyhow!(
            "{} is written as data more than {MAX_DEPTH} abstract values deep",
            g.name
        ));
    }
    match g.to_value() {
        None => Err(anyhow!("{} has no Cast implementation", g.name)),
        Some(CastHook::Representation) => Ok(Written::Representation(g)),
        Some(CastHook::Ran(Some(d))) => Ok(Written::Ran(d)),
        Some(CastHook::Ran(None)) => {
            Err(anyhow!("the Cast implementation of {} produced nothing", g.name))
        }
    }
}

/// `v` read as the abstract type `t` by its `Cast` implementation;
/// `None` when there is none or the hooks are not armed.
pub fn from_value(t: &Type, v: &Value) -> Option<CastHook> {
    hooked(|h| (h.from_value)(h.state, t, v))
}

impl fmt::Debug for GxAbstract {
    fn fmt(&self, f: &mut fmt::Formatter<'_>) -> fmt::Result {
        // Debug is the printed form of an abstract value; every
        // printer converges here, so a user Display impl is consulted here.
        crate::stack::ensure_sufficient(|| {
            if let Some(s) = self.displayed() {
                return f.write_str(&s);
            }
            write!(f, "{}(", self.name)?;
            crate::typ::tval::fmt_naked_composite(f, &self.payload)?;
            write!(f, ")")
        })
    }
}

/// How deeply abstract values may nest in bytes: each level is a reader
/// around the last, which netidx walks recursively, so the writer refuses
/// what no reader could read.
pub(crate) const MAX_DEPTH: usize = 1024;

thread_local! {
    static DECODE_DEPTH: Cell<usize> = const { Cell::new(0) };
    static ENCODE_DEPTH: Cell<usize> = const { Cell::new(0) };
}

/// `f` one level deeper in the walk `depth` counts, refused past
/// [`MAX_DEPTH`].
fn nested<T>(
    depth: &'static std::thread::LocalKey<Cell<usize>>,
    f: impl FnOnce() -> Result<T, PackError>,
) -> Result<T, PackError> {
    let d = depth.with(Cell::get);
    if d >= MAX_DEPTH {
        return Err(PackError::TooBig);
    }
    let _restore = crate::Restore::replace(depth, d + 1);
    crate::stack::ensure_sufficient(f)
}

/// The fields in order, as the derived codec wrote them; every walk of
/// the payload, which may hold the next level, is guarded.
impl Pack for GxAbstract {
    fn encoded_len(&self) -> usize {
        crate::stack::ensure_sufficient(|| {
            self.id.encoded_len()
                + self.name.encoded_len()
                + self.params.encoded_len()
                + self.payload.encoded_len()
        })
    }

    fn encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        nested(&ENCODE_DEPTH, || {
            self.id.encode(buf)?;
            self.name.encode(buf)?;
            self.params.encode(buf)?;
            self.payload.encode(buf)
        })
    }

    /// Only an image restores an abstract value: everything else is data,
    /// where an abstract type comes from its `Cast` implementation, and
    /// bytes holding one are forged or stale.
    fn decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        if !crate::ids::in_session() {
            return Err(PackError::InvalidFormat);
        }
        nested(&DECODE_DEPTH, || {
            Ok(GxAbstract::new(
                Pack::decode(buf)?,
                Pack::decode(buf)?,
                Pack::decode(buf)?,
                Pack::decode(buf)?,
            ))
        })
    }
}

/// The payload may hold the next level: dropped under the guard.
impl Drop for GxAbstract {
    fn drop(&mut self) {
        let payload = std::mem::replace(&mut self.payload, Value::Null);
        crate::stack::ensure_sufficient(move || drop(payload))
    }
}

impl PartialEq for GxAbstract {
    fn eq(&self, other: &Self) -> bool {
        // CR claude for eric: [bug/high] A value built where nothing decides its
        // parameter (`Opt(`None)`, `Stack([])`, a record whose `['a, null]` field is
        // null) carries the key of ⊥, and by D50 the check and the type test both take
        // it for an `Opt<i64>`. Here, in `cmp` and in `hash` the parameters are
        // compared before the payload and before any `Eq` or `Ord` implementation. So
        // with `let one: Opt<i64> = Opt(`None)`, `one == Opt(`None)` is false, even
        // under an `Eq` that always answers true; in a stack module `pop(push(empty(),
        // 1)) == empty()` is false; `array::dedup` keeps both, a map keyed by one
        // misses the other, and `array::sort` over an unannotated `Array<Job<string>>`
        // with an `Ord` on `pri` gives [3, 5, 1]. Both engines agree. You ruled that
        // the parameters are compared, and on 11-19 that a construction left at ⊥ is
        // unequal to a decided one ("fine as is; annotate to decide it", pinned by
        // `block_types::abstract_parameters_an_annotation_decides_compare`), but that
        // question was about a phantom parameter under `Any`, and its note said only a
        // parameter the payload does not use can be left open, which these cases show
        // is not so. ⊥ is below every instance and equality must be transitive, so the
        // consistent rule is to leave the parameters out of all three and let the
        // payload or the implementation decide (then `Box<i64>(1)` equals `Box<[i64,
        // null]>(1)` again, and those pins change); the other way is to stop a value at
        // ⊥ from standing for a decided instance. book/src/modules/interfaces.md
        // already says same tag and equal payloads. probe:
        // design/review-2026-12-26/repro/t-rep-bottom-param-unequal.gx The choice is
        // D93 in cr-discuss.md. (t-rep-01)
        if self.id != other.id || self.params_key() != other.params_key() {
            return false;
        }
        if let Some(b) = hooked(|h| (h.eq)(h.state, self, other)) {
            return b;
        }
        crate::stack::ensure_sufficient(|| self.payload == other.payload)
    }
}

impl Eq for GxAbstract {}

impl PartialOrd for GxAbstract {
    fn partial_cmp(&self, other: &Self) -> Option<Ordering> {
        Some(self.cmp(other))
    }
}

impl Ord for GxAbstract {
    fn cmp(&self, other: &Self) -> Ordering {
        match (self.base_id, self.id).cmp(&(other.base_id, other.id)) {
            Ordering::Equal => {}
            o => return o,
        }
        match self.params_key().cmp(other.params_key()) {
            Ordering::Equal => {}
            o => return o,
        }
        if let Some(o) = hooked(|h| (h.cmp)(h.state, self, other)) {
            return o;
        }
        crate::stack::ensure_sufficient(|| self.payload.cmp(&other.payload))
    }
}

/// Where an `Eq` implementation may decide equality the id, the
/// parameters and what its `hash` returns are hashed, since no hash of
/// the payload can agree with it; elsewhere equality is the payload's,
/// and so is the hash.
impl Hash for GxAbstract {
    fn hash<H: Hasher>(&self, state: &mut H) {
        self.id.hash(state);
        self.params_key().hash(state);
        match hooked(|h| (h.eq_applies)(h.state, self).then(|| (h.hash)(h.state, self))) {
            None => crate::stack::ensure_sufficient(|| self.payload.hash(state)),
            Some(part) => crate::stack::ensure_sufficient(|| part.hash(state)),
        }
    }
}

static WRAPPER: LazyLock<AbstractWrapper<GxAbstract>> = LazyLock::new(|| {
    let id = uuid::Uuid::from_bytes([
        0x5a, 0x0c, 0x31, 0x7e, 0x92, 0x4b, 0x4e, 0x61, 0xb8, 0x2d, 0x6f, 0x13, 0xc9,
        0xa4, 0x7d, 0x08,
    ]);
    Abstract::register::<GxAbstract>(id).expect("failed to register GxAbstract")
});

/// Register the wrapper with netidx before any value decodes: a value
/// read before the first mint must still downcast to a [`GxAbstract`].
#[doc(hidden)]
pub fn register() {
    LazyLock::force(&WRAPPER);
}

/// Mint a value of the abstract type `id<params>` around `payload`.
#[doc(hidden)]
pub fn wrap(
    id: AbstractId,
    name: ArcStr,
    params: TypSlice<Type>,
    payload: Value,
) -> Value {
    WRAPPER.wrap(GxAbstract::new(id, name, params, payload))
}

/// Mint a value of the abstract type `id<params>` around `payload`, sharing
/// `params_key` across values constructed at one site.
#[doc(hidden)]
pub fn wrap_with_key(
    id: AbstractId,
    name: ArcStr,
    params: TypSlice<Type>,
    params_key: ParamsKey,
    payload: Value,
) -> Value {
    WRAPPER.wrap(GxAbstract::new_with_key(id, name, params, params_key, payload))
}

/// The box inside `v`, if `v` is a Graphix-minted abstract value.
pub fn get(v: &Value) -> Option<&GxAbstract> {
    match v {
        Value::Abstract(a) => a.downcast_ref::<GxAbstract>(),
        _ => None,
    }
}

/// The payload of a Graphix-minted abstract value — for Rust code
/// that consumes a type whose constructor lives in Graphix.
pub fn payload(v: &Value) -> Option<&Value> {
    get(v).map(|g| &g.payload)
}

#[cfg(test)]
#[path = "abstract_value_test.rs"]
mod test;
