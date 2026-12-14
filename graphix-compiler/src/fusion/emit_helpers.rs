#![allow(improper_ctypes_definitions)]
//! `extern "C"` entry points the JIT calls for ops that cannot be
//! lowered in CLIF. Every helper is declared through [`jit_helpers!`],
//! which derives its CLIF wire signature from the Rust types;
//! `emit/jit.rs` registers each symbol by pointer from [`all_helpers`]
//! and `emit/lower.rs` declares its signature.
//!
//! Two-word values cross the helper seam through pointers on every host
//! (`design/helper_abi_portability.md`).
//! `improper_ctypes_definitions` is suppressed because the outer layout
//! is stable even where a payload is not `repr(C)`.
//!
//! Pointer arguments must stay valid for the call. Element/field reads
//! are total: an out-of-bounds index or an unexpected slot shape reads
//! as the return shape's placeholder (0 / "" / empty array / `Null`),
//! because tainted placeholders are `Value::Null` in composite slots.

use crate::{
    FastFn, Tag,
    fusion::{
        emit::ConstructSite,
        kernel_abi::{
            ActivationLayout, KEY_FREE, KEY_LIVE, KEY_SPENT, KEY_STRIDE,
            LOOP_CACHE_STRIDE, SiteLeaf,
        },
    },
    node::{
        array::{array_index, array_slice, index_i64, value_index},
        collection::{self, Flavor},
        error::{QopSite, report_failure, report_ignored, unhandled_msg},
        list,
        map::{build_map, map_get},
        op::{ArithOp, arith, neg},
    },
    rep,
    typ::{PlainScalar, Type},
};
use compact_str::format_compact;
use netidx_value::{ValArray, Value};
use poolshark::local::LPooled;
use smallvec::SmallVec;
use std::{
    any::Any,
    cell::{Cell, RefCell},
    mem::{ManuallyDrop, MaybeUninit},
    ops::Bound,
    panic::AssertUnwindSafe,
    sync::{
        OnceLock,
        atomic::{AtomicU64, Ordering::Relaxed},
    },
};

/// The Value ABI the helpers' two-`I64` signatures depend on: two
/// 8-byte words, and every externally-defined payload fits the second.
const _: () = {
    assert!(std::mem::size_of::<Value>() == 16);
    assert!(std::mem::align_of::<Value>() == 8);
    assert!(
        std::mem::size_of::<netidx_value::Map>() <= 8,
        "netidx_value::Map must fit in Value's 8-byte payload word"
    );
    assert!(
        std::mem::size_of::<arcstr::ArcStr>() <= 8,
        "arcstr::ArcStr must fit in Value's 8-byte payload word"
    );
};

pub(crate) use crate::tval::TagValue;

/// One register slot of a helper's wire signature. The C ABI has the
/// CALLER extend sub-register integers, so `emit/lower.rs` applies the u/s
/// flags to parameters only; returns are read at their narrow type.
#[derive(Debug, Clone, Copy, PartialEq, Eq)]
pub(crate) enum AbiTy {
    I64,
    I32,
    F64,
    F32,
    /// I16, zero-extended by the caller when a parameter.
    I16u,
    /// I16, sign-extended by the caller when a parameter.
    I16s,
    /// I8, zero-extended by the caller when a parameter (u8, bools).
    I8u,
    /// I8, sign-extended by the caller when a parameter.
    I8s,
    /// A two-word struct: two values at the call site, and on the wire a
    /// pointer to them as a parameter, or a pointer the helper writes
    /// them through as a return. No C ABI agrees on a struct by value.
    Pair,
}

/// The wire slots a Rust type occupies as a helper parameter, one per
/// register, and the word it crosses the seam as. A type without an impl
/// cannot appear in a helper signature.
pub(crate) trait HelperArg: Sized {
    const ABI: &'static [AbiTy];
    type Wire;

    /// SAFETY: `w` is what a call site passes for this parameter.
    unsafe fn from_wire(w: Self::Wire) -> Self;
}

/// The wire slots of a helper return; `()` returns nothing.
pub(crate) trait HelperRet {
    const ABI: &'static [AbiTy];
}

impl<T: HelperArg> HelperRet for T {
    const ABI: &'static [AbiTy] = T::ABI;
}

impl HelperRet for () {
    const ABI: &'static [AbiTy] = &[];
}

macro_rules! impl_helper_arg {
    ($($t:ty => $abi:expr;)*) => {
        $(impl HelperArg for $t {
            const ABI: &'static [AbiTy] = $abi;
            type Wire = $t;

            unsafe fn from_wire(w: $t) -> $t {
                w
            }
        })*
    };
}

impl_helper_arg! {
    u64 => &[AbiTy::I64];
    i64 => &[AbiTy::I64];
    usize => &[AbiTy::I64];
    u32 => &[AbiTy::I32];
    i32 => &[AbiTy::I32];
    u16 => &[AbiTy::I16u];
    i16 => &[AbiTy::I16s];
    u8 => &[AbiTy::I8u];
    i8 => &[AbiTy::I8s];
    f64 => &[AbiTy::F64];
    f32 => &[AbiTy::F32];
}

/// A pair parameter arrives as a pointer to the call site's two words,
/// which the helper takes over.
macro_rules! impl_pair_arg {
    ($($t:ty => $read:expr;)*) => {
        $(impl HelperArg for $t {
            const ABI: &'static [AbiTy] = &[AbiTy::Pair];
            type Wire = *const [u64; 2];

            unsafe fn from_wire(w: *const [u64; 2]) -> $t {
                $read(w)
            }
        })*
    };
}

impl_pair_arg! {
    TagValue => |w: *const [u64; 2]| unsafe { std::ptr::read(w.cast::<TagValue>()) };
    // a borrowed value: the helper reads it and never drops it
    ManuallyDrop<TagValue> => |w: *const [u64; 2]| {
        ManuallyDrop::new(unsafe { std::ptr::read(w.cast::<TagValue>()) })
    };
}

impl<T> HelperArg for *mut T {
    const ABI: &'static [AbiTy] = &[AbiTy::I64];
    type Wire = *mut T;

    unsafe fn from_wire(w: *mut T) -> *mut T {
        w
    }
}

impl<T> HelperArg for *const T {
    const ABI: &'static [AbiTy] = &[AbiTy::I64];
    type Wire = *const T;

    unsafe fn from_wire(w: *const T) -> *const T {
        w
    }
}

/// One registered helper: symbol name, address, and wire signature
/// (per-parameter slot lists + return slots).
pub(crate) struct HelperSpec {
    pub(crate) name: &'static str,
    pub(crate) ptr: *const u8,
    pub(crate) params: &'static [&'static [AbiTy]],
    pub(crate) ret: &'static [AbiTy],
}

macro_rules! jit_helper_ret {
    () => {
        <() as HelperRet>::ABI
    };
    ($t:ty) => {
        <$t as HelperRet>::ABI
    };
}

/// One helper's `unsafe extern "C"` definition: each parameter crosses
/// as its [`HelperArg::Wire`], and a pair return (`-> TagValue`) through
/// a trailing out-pointer. Every helper is unsafe to call: the wire forms
/// carry pointers its body reads.
macro_rules! jit_helper_fn {
    ([$($attr:meta)*] $name:ident ($($p:ident: $t:ty),*) [pair $ret:ty] $body:block) => {
        $(#[$attr])*
        pub(crate) unsafe extern "C" fn $name($($p: <$t as HelperArg>::Wire,)* out: *mut $ret) {
            // SAFETY: the call site passes each parameter's wire form
            $(let $p: $t = unsafe { <$t as HelperArg>::from_wire($p) };)*
            let r: $ret = (move || $body)();
            // SAFETY: the call site passes a two-word slot
            unsafe { out.write(r) }
        }
    };
    ([$($attr:meta)*] $name:ident ($($p:ident: $t:ty),*) [$($ret:ty)?] $body:block) => {
        $(#[$attr])*
        pub(crate) unsafe extern "C" fn $name($($p: <$t as HelperArg>::Wire),*) $(-> $ret)? {
            // a pair return is spelled `-> TagValue`, the out-pointer arm:
            // by value, its words would never be written
            $(const {
                assert!(
                    !matches!(<$ret as HelperRet>::ABI, [AbiTy::Pair]),
                    "a pair return must be written -> TagValue"
                )
            };)?
            // SAFETY: the call site passes each parameter's wire form
            $(let $p: $t = unsafe { <$t as HelperArg>::from_wire($p) };)*
            $body
        }
    };
}

/// Declare JIT helpers: each entry is an ordinary `fn`. Emits the
/// `pub(crate) unsafe extern "C"` definitions plus a `$registry()` function
/// pushing one [`HelperSpec`] per helper.
macro_rules! jit_helpers {
    (@parse [$registry:ident] [$({ $name:ident; ($($t:ty),*); ($($ret:ty)?) })*]) => {
        fn $registry(v: &mut Vec<HelperSpec>) {
            $(v.push(HelperSpec {
                name: stringify!($name),
                ptr: $name as *const u8,
                params: &[$(<$t as HelperArg>::ABI),*],
                ret: jit_helper_ret!($($ret)?),
            });)*
        }
    };
    (@parse [$registry:ident] [$($acc:tt)*]
        $(#[$attr:meta])*
        fn $name:ident($($p:ident: $t:ty),* $(,)?) -> TagValue $body:block
        $($rest:tt)*
    ) => {
        jit_helper_fn!([$($attr)*] $name ($($p: $t),*) [pair TagValue] $body);
        jit_helpers!(@parse [$registry]
            [$($acc)* { $name; ($($t),*); (TagValue) }] $($rest)*);
    };
    (@parse [$registry:ident] [$($acc:tt)*]
        $(#[$attr:meta])*
        fn $name:ident($($p:ident: $t:ty),* $(,)?) $(-> $ret:ty)? $body:block
        $($rest:tt)*
    ) => {
        jit_helper_fn!([$($attr)*] $name ($($p: $t),*) [$($ret)?] $body);
        jit_helpers!(@parse [$registry]
            [$($acc)* { $name; ($($t),*); ($($ret)?) }] $($rest)*);
    };
    (registry = $registry:ident; $($items:tt)*) => {
        jit_helpers!(@parse [$registry] [] $($items)*);
    };
}

/// Every registered helper.
pub(crate) fn all_helpers() -> Vec<HelperSpec> {
    let mut v = Vec::new();
    buf_helpers(&mut v);
    value_buf_push_helpers(&mut v);
    control_helpers(&mut v);
    value_helpers(&mut v);
    variant_payload_helpers(&mut v);
    abstract_get_helpers(&mut v);
    string_helpers(&mut v);
    string_buf_push_helpers(&mut v);
    string_bool_helpers(&mut v);
    collection_helpers(&mut v);
    elem_helpers(&mut v);
    valarray_get_helpers(&mut v);
    cursor_get_helpers(&mut v);
    struct_get_helpers(&mut v);
    #[cfg(debug_assertions)]
    debug_helpers(&mut v);
    v
}

// A composite travels through the JIT as its `ValArray` bits in a `u64`:
// the zero pending sentinel would violate `ValArray`'s NonNull niche as a
// typed parameter. Owned bits drop exactly once; borrowed bits never do.

/// Borrow ValArray bits for the duration of a call.
///
/// SAFETY: `bits` are the bits of a `ValArray` that is alive for the
/// borrow.
#[inline]
unsafe fn va_ref(bits: &u64) -> &ValArray {
    assert!(*bits != 0, "graphix: zero ValArray bits — JIT codegen bug");
    unsafe { &*(bits as *const u64 as *const ValArray) }
}

/// Take ownership of ValArray bits.
///
/// SAFETY: `bits` are the bits of a `ValArray` the caller owns.
#[inline]
unsafe fn va_owned(bits: u64) -> ValArray {
    assert!(bits != 0, "graphix: zero ValArray bits — JIT codegen bug");
    unsafe { std::mem::transmute::<u64, ValArray>(bits) }
}

/// Release an ArcStr as owned bits.
#[inline]
fn arcstr_bits(s: arcstr::ArcStr) -> u64 {
    unsafe { std::mem::transmute::<arcstr::ArcStr, u64>(s) }
}

/// The ArcStr a kernel's string word holds. A zero word is the pending
/// sentinel, never a string: a codegen bug `helper` names.
///
/// # Safety
///
/// `bits` came from an ArcStr-producing helper; a borrowed word's
/// result is forgotten, never dropped.
#[inline]
unsafe fn arcstr_from_bits(bits: u64, helper: &str) -> arcstr::ArcStr {
    assert!(bits != 0, "{helper}: null ArcStr — JIT codegen bug");
    unsafe { std::mem::transmute::<u64, arcstr::ArcStr>(bits) }
}

/// Release a ValArray as owned bits.
#[inline]
fn va_bits(a: ValArray) -> u64 {
    unsafe { std::mem::transmute::<ValArray, u64>(a) }
}

/// The bits of a borrowed `&ValArray`, no refcount bump; never dropped.
#[inline]
fn va_borrowed_bits(a: &ValArray) -> u64 {
    unsafe { *(a as *const ValArray as *const u64) }
}

// Producer ops build a `Vec<Value>` through `graphix_value_buf_*` and
// finalize it into a `ValArray`. Every buf pointer is owned and must be
// finalized or dropped exactly once.

type ValueBuf = LPooled<Vec<Value>>;
type StringBuf = LPooled<String>;

/// The boxes a builder's pointer names, kept empty for reuse. The
/// builder itself comes from its pool and goes back to it, under the
/// pool's limits; only the box is recycled here.
struct Shells<T>(RefCell<Vec<Box<MaybeUninit<T>>>>);

const SHELLS_MAX: usize = 64;

impl<T> Shells<T> {
    const fn new() -> Self {
        Self(RefCell::new(Vec::new()))
    }

    fn take(&self, builder: T) -> *mut T {
        let shell = self.0.borrow_mut().pop();
        let mut shell = shell.unwrap_or_else(Box::new_uninit);
        shell.write(builder);
        Box::into_raw(shell).cast()
    }

    /// Drop the builder at `p`, which came from `take`.
    unsafe fn give(&self, p: *mut T) {
        let mut shell = unsafe { Box::from_raw(p.cast::<MaybeUninit<T>>()) };
        unsafe { shell.assume_init_drop() };
        let mut s = self.0.borrow_mut();
        if s.len() < SHELLS_MAX {
            s.push(shell);
        }
    }
}

thread_local! {
    static VALUE_SHELLS: Shells<ValueBuf> = const { Shells::new() };
    static STRING_SHELLS: Shells<StringBuf> = const { Shells::new() };
}

fn buf_take(cap: usize) -> *mut ValueBuf {
    let buf = VALUE_SHELLS.with(|s| s.take(LPooled::take()));
    unsafe { (*buf).reserve(cap) };
    buf
}

unsafe fn buf_give(buf: *mut ValueBuf) {
    VALUE_SHELLS.with(|s| unsafe { s.give(buf) })
}

jit_helpers! { registry = buf_helpers;

fn graphix_value_buf_new(cap: usize) -> *mut LPooled<Vec<Value>> {
    buf_take(cap)
}

/// Push a `Value::Array` slot, taking ownership of `inner`.
fn graphix_value_buf_push_array(buf: *mut LPooled<Vec<Value>>, inner: u64) {
    unsafe { (*buf).push(Value::Array(va_owned(inner))) }
}

/// Extend `buf` with the elements of an owned ValArray, then drop it.
fn graphix_value_buf_extend_from_array(buf: *mut LPooled<Vec<Value>>, inner: u64) {
    let v = Value::Array(unsafe { va_owned(inner) });
    Flavor::Array.extend(unsafe { &mut *buf }, &v)
}

/// Push a clone of borrowed ValArray bits; the caller keeps its ref.
fn graphix_value_buf_push_array_borrowed(buf: *mut LPooled<Vec<Value>>, src: u64) {
    unsafe { (*buf).push(Value::Array(va_ref(&src).clone())) }
}

/// Push a clone of a borrowed Value; the caller keeps its ref.
fn graphix_value_buf_push_value_borrowed(buf: *mut LPooled<Vec<Value>>, v: ManuallyDrop<TagValue>) {
    let dup = v.with_value(|v| v.clone());
    unsafe { (*buf).push(dup) }
}

/// Push an owned Value, consuming it. The buffer holds clean Values:
/// the tag is stripped here.
fn graphix_value_buf_push_value(buf: *mut LPooled<Vec<Value>>, tv: TagValue) {
    unsafe { (*buf).push(tv.value()) }
}

/// Push a clone of a borrowed filter_map result's kept element.
fn graphix_value_buf_push_kept_borrowed(buf: *mut LPooled<Vec<Value>>, v: ManuallyDrop<TagValue>) {
    if let Some(dup) = v.with_value(|v| collection::kept(v).cloned()) {
        unsafe { (*buf).push(dup) }
    }
}

/// Push an owned filter_map result's kept element, consuming the result.
fn graphix_value_buf_push_kept(buf: *mut LPooled<Vec<Value>>, tv: TagValue) {
    if let Some(k) = collection::kept(&tv.value()) {
        unsafe { (*buf).push(k.clone()) }
    }
}

/// Drop a buf that never reached `finalize`.
fn graphix_value_buf_drop(buf: *mut LPooled<Vec<Value>>) {
    assert!(!buf.is_null(), "graphix_value_buf_drop: null buf — JIT codegen bug");
    unsafe { buf_give(buf) }
}

/// Push the marker of the kind `kind` (a `rep::Kind`), which opens a
/// tuple, struct or variant.
fn graphix_value_buf_push_marker(buf: *mut LPooled<Vec<Value>>, kind: u64) {
    let kind = rep::Kind::from_u8(kind as u8).expect("a kind marker");
    unsafe { (*buf).push(rep::marker(kind)) }
}

/// Push a `Value::String` cloned from a kernel strings-table slot.
fn graphix_value_buf_push_arcstr(
    buf: *mut LPooled<Vec<Value>>,
    ptr: *const arcstr::ArcStr,
) {
    unsafe { (*buf).push(Value::String((*ptr).clone())) }
}

/// Push an owned `ArcStr` as `Value::String`, consuming it.
fn graphix_value_buf_push_string(buf: *mut LPooled<Vec<Value>>, s: u64) {
    let s = unsafe { arcstr_from_bits(s, "graphix_value_buf_push_string") };
    unsafe { (*buf).push(Value::String(s)) }
}

/// Finalize the buffer into owned `ValArray` bits, consuming the buf.
fn graphix_valarray_finalize(buf: *mut LPooled<Vec<Value>>) -> u64 {
    unsafe {
        let bits = va_bits(ValArray::from_iter_exact((*buf).drain(..)));
        buf_give(buf);
        bits
    }
}

/// Borrowed ValArray bits → owned bits (refcount bump).
fn graphix_valarray_clone(bits: u64) -> u64 {
    va_bits(unsafe { va_ref(&bits) }.clone())
}

/// Drop owned ValArray bits.
fn graphix_valarray_drop(bits: u64) {
    drop(unsafe { va_owned(bits) })
}

/// Extend `buf` with a map value's entries, key then value, consuming
/// it: what a map's `flat_map` gathers of a result. Another value adds
/// nothing.
fn graphix_value_buf_extend_from_map(
    buf: *mut LPooled<Vec<Value>>,
    tv: TagValue,
) {
    if let Value::Map(m) = tv.value() {
        let entries = m.into_iter().flat_map(|(k, v)| [k.clone(), v.clone()]);
        unsafe { &mut *buf }.extend(entries)
    }
}

/// Extend `buf` with a list value's elements, consuming it, as the
/// node-walk's `flat_map` does (`Flavor::extend`).
fn graphix_value_buf_extend_from_list(
    buf: *mut LPooled<Vec<Value>>,
    tv: TagValue,
) {
    Flavor::List.extend(unsafe { &mut *buf }, &tv.value())
}

}

jit_helpers! { registry = control_helpers;

/// A fused call returned a Value whose shape is not its declared return
/// type: a builtin violating its signature, or a compiler bug. Either
/// way an invariant is gone, and a panic here aborts (the helper ABI
/// cannot unwind), which is what the fuzzer records as a crash.
fn graphix_shape_mismatch(got_disc: u64) {
    panic!(
        "fused call returned a Value whose shape (disc {got_disc:#x}) does not \
         match its declared return type"
    )
}

/// Rust's float `%`, which cranelift has no instruction for.
fn graphix_f64_rem(a: f64, b: f64) -> f64 {
    a % b
}

/// Rust's float `%`, which cranelift has no instruction for.
fn graphix_f32_rem(a: f32, b: f32) -> f32 {
    a % b
}

/// A collection init count past the element limit, on the cycle it fired.
fn graphix_init_oversize(n: i64) {
    crate::node::collection::log_init_oversize(n)
}

/// Set `KERNEL_ABORT`; emitted on every whole-kernel abort path.
fn graphix_abort_set() {
    KERNEL_ABORT.with(|c| c.set(true))
}

/// A fused select matched no arm: a hole in the check's coverage, said
/// once per site, as the node-walk says it once per select.
fn graphix_select_no_match(site: *const super::emit::NoMatchSite) {
    let site = unsafe { &*site };
    if !site.said.swap(true, Relaxed) {
        crate::node::error::report_coverage_hole(&format_args!(
            "{}: no arm matches",
            site.spec
        ));
    }
}

/// Run an outlined loop's `len` slots through its `chunk` over `frame`,
/// in order or forked (`fusion::par_loop`), filling `out`; 1 when a
/// chunk aborted the kernel.
fn graphix_par_loop(
    chunk: u64,
    frame: u64,
    len: u64,
    site: *const crate::cost::LoopSite,
    kind: u64,
    out: *mut u64,
) -> i8 {
    unsafe { super::par_loop::run(chunk, frame, len, site, kind, out) }
}

/// A `$` or handler-less `?` site swallowing a fresh error: the same
/// diagnostic the node-walk emits. `site` is the interned "origin at
/// position" string; `(disc, payload)` is the error Value, borrowed.
fn graphix_swallowed_error(
    site: *const arcstr::ArcStr,
    unhandled: u8,
    disc: u64,
    payload: u64,
) {
    // SAFETY: the words are a valid clean `Value`; viewed, never owned.
    let tv = ManuallyDrop::new(unsafe { TagValue::from_raw(disc, payload) });
    // SAFETY: the kernel's interned string outlives this invocation.
    let site = unsafe { &*site };
    guard_panic((), || {
        tv.with_value(|v| {
            if let Value::Error(e) = v {
                if unhandled == 0 {
                    report_ignored!(site, e)
                } else {
                    report_failure!(&unhandled_msg(site, e))
                }
            }
        })
    })
}

/// Raise a `?` site's error onto the invocation's delivery queue
/// (`DEFERRED`). `(disc, payload)` is the error Value, borrowed: the
/// queue takes a clone. `FusedKernel::update` drains the queue in order.
fn graphix_qop_raise(site: u64, disc: u64, payload: u64) {
    // SAFETY: the words are a valid clean `Value`; viewed, never owned.
    let tv = ManuallyDrop::new(unsafe { TagValue::from_raw(disc, payload) });
    let v = tv.value_cloned();
    // SAFETY: the kernel's interned QopSite outlives this invocation.
    let site = unsafe { &*(site as *const QopSite) };
    DEFERRED.with(|q| q.borrow_mut().raise((site, v)));
}

/// Raise a `?` site's `NullError` for a fresh null operand onto the
/// invocation's delivery queue (`DEFERRED`).
fn graphix_qop_raise_null(site: u64) {
    // SAFETY: the kernel's interned QopSite outlives this invocation.
    let site = unsafe { &*(site as *const QopSite) };
    let e = Value::Error(site.values.null_error(&site.spec).into());
    DEFERRED.with(|q| q.borrow_mut().raise((site, e)));
}

/// A failure a site reports as the node-walk does (a handler-less `?`
/// meeting a fresh null, an integer division that bottoms): its
/// diagnostic, interned whole as `msg`.
fn graphix_report_failure(msg: *const arcstr::ArcStr) {
    // SAFETY: the kernel's interned string outlives this invocation.
    report_failure!(unsafe { &*msg });
}

/// 1 if the active runtime has an `interrupt()`/`abort()` pending or
/// the run recorded a panic ([`guard_panic`]), else 0. Emitted at every
/// JIT loop head.
fn graphix_interrupted() -> i8 {
    i8::from(run_stops())
}

/// The kernel twin of `stack::ensure_sufficient`, asked at every native
/// self-call: 0 = interrupted or panicked (skip the call), 1 = call
/// directly, 2 = re-enter the callee on a fresh segment via
/// [`graphix_grow_stack`].
fn graphix_stack_check() -> i8 {
    if run_stops() {
        0
    } else if stacker::remaining_stack().unwrap_or(0) < crate::stack::RED_ZONE {
        if crate::stack::grow_exceeds_budget() {
            crate::stack::budget_abort();
            0
        } else {
            2
        }
    } else {
        1
    }
}

/// Run a kernel's `__spill` thunk on a fresh stack segment: `args` is
/// the caller's spilled parameter words in signature order, `out` two
/// words the thunk fills with the (disc, payload) result.
fn graphix_grow_stack(thunk: i64, args: i64, out: i64) {
    // SAFETY: `thunk` has the fixed spill signature this crate emits;
    // `args`/`out` are the calling kernel's stack slots, live for the call.
    let f: extern "C" fn(i64, i64) = unsafe { std::mem::transmute(thunk as usize) };
    crate::stack::grow(|| f(args, out))
}

/// Call a builtin's registered `FastFn` directly. `args`/`n` is the
/// call site's stack buffer of (disc, payload) pairs, borrowed. See
/// [`fast_dispatch`] for the tag rules.
fn graphix_fastcall(
    fn_ptr: u64,
    args: u64,
    n: u64,
    taint_mask: u64,
    stale_mask: u64,
) -> TagValue {
    // SAFETY: `fn_ptr` is the `FastFn` constant the kernel's record names.
    let f: FastFn =
        unsafe { std::mem::transmute::<usize, FastFn>(fn_ptr as usize) };
    unsafe { fast_dispatch(|args| f(args), args, n, taint_mask, stale_mask) }
}

/// Call an `Effect::Io` builtin's result fn with [`graphix_fastcall`]'s
/// buffer and tag rules, and when its trigger (`trigger`, a mask bit)
/// fired with no argument tainted, queue the call (`DEFERRED`) for the
/// wrapper to perform after the run.
fn graphix_iocall(
    fn_ptr: u64,
    site: u64,
    args: u64,
    n: u64,
    taint_mask: u64,
    stale_mask: u64,
    trigger: u64,
) -> TagValue {
    // SAFETY: `fn_ptr` is the `FastFn` constant the kernel's record names.
    let f: FastFn =
        unsafe { std::mem::transmute::<usize, FastFn>(fn_ptr as usize) };
    let tv = unsafe { fast_dispatch(|args| f(args), args, n, taint_mask, stale_mask) };
    if taint_mask == 0 && stale_mask & trigger == 0 {
        // SAFETY: the call site's buffer holds `n` clean Values for the call.
        let args = unsafe { std::slice::from_raw_parts(args as *const Value, n as usize) };
        let call = (site as *const crate::IoSite, args.iter().cloned().collect());
        DEFERRED.with(|q| q.borrow_mut().perform(call));
    }
    tv
}

/// Call a `TypedFastFn` with the site's interned `Type` and the
/// invoking kernel's env loan ([`with_kernel_env`]). Same buffer and
/// tag rules as [`graphix_fastcall`].
fn graphix_typedcall(
    fn_ptr: u64,
    typ: u64,
    args: u64,
    n: u64,
    taint_mask: u64,
    stale_mask: u64,
) -> TagValue {
    // SAFETY: `fn_ptr` and `typ` are constants of the kernel's record,
    // which outlives its code; the site interns its function type.
    let f: crate::TypedFastFn =
        unsafe { std::mem::transmute::<usize, crate::TypedFastFn>(fn_ptr as usize) };
    let Type::Fn(ft) = (unsafe { &*(typ as *const Type) }) else {
        unreachable!("a typed fast call's type is its site's function type")
    };
    let env = unsafe { kernel_env() };
    unsafe { fast_dispatch(|args| f(env, ft, args), args, n, taint_mask, stale_mask) }
}

/// A cast site's call: [`graphix_typedcall`] over its `(target, source)`
/// pair.
fn graphix_castcall(
    fn_ptr: u64,
    typ: u64,
    args: u64,
    n: u64,
    taint_mask: u64,
    stale_mask: u64,
    check_keys: u64,
) -> TagValue {
    // SAFETY: as graphix_typedcall's
    let f: crate::fusion::lowering::CastFn = unsafe {
        std::mem::transmute::<usize, crate::fusion::lowering::CastFn>(fn_ptr as usize)
    };
    let typ = unsafe { &*(typ as *const Type) };
    let env = unsafe { kernel_env() };
    unsafe { fast_dispatch(|args| f(env, typ, args, check_keys != 0), args, n, taint_mask, stale_mask) }
}

}

/// Run `f`, which may run Graphix code (a fast fn, a value's `Eq`/`Ord`
/// impl): a panic there is recorded and `placeholder` stands for the
/// result. The run leaves by its abort path at its next poll (a loop
/// head, a self-call), releasing what it owns as it would; the kernel
/// then discards what it deferred and resumes the panic.
fn guard_panic<T>(placeholder: T, f: impl FnOnce() -> T) -> T {
    match std::panic::catch_unwind(AssertUnwindSafe(f)) {
        Ok(r) => r,
        Err(payload) => {
            set_kernel_panic(payload);
            placeholder
        }
    }
}

/// The trampoline core. The argument discs decide the tag: a tainted
/// argument bottoms the result without calling, all-stale arguments
/// make it STALE, and `None` from the fn is this cycle's bottom. A
/// panic in the fn cannot unwind through the kernel: it aborts the
/// kernel and `FusedKernel::update` resumes it ([`guard_panic`]), as the
/// node-walk's call would have unwound.
///
/// SAFETY: `args` is `n` valid clean `Value`s on the call site's stack,
/// viewed and never owned; the site releases what it owned afterwards.
unsafe fn fast_dispatch(
    call: impl FnOnce(&[Value]) -> Option<Value>,
    args: u64,
    n: u64,
    taint_mask: u64,
    stale_mask: u64,
) -> TagValue {
    let args_vec: &[Value] =
        unsafe { std::slice::from_raw_parts(args as *const Value, n as usize) };
    let n = n as usize;
    // A zero-argument call site is refused at emission.
    let all_stale = n > 0 && stale_mask == u64::MAX >> (64 - n);
    let bottom = if all_stale { Tag::STALE_BOTTOM } else { Tag::FRESH_BOTTOM };
    let tv = if taint_mask != 0 {
        TagValue::tagged(Value::Null, bottom)
    } else {
        guard_panic(TagValue::tagged(Value::Null, bottom), || match call(args_vec) {
            Some(v) => {
                TagValue::tagged(v, if all_stale { Tag::STALE } else { Tag::FIRED })
            }
            None => TagValue::tagged(Value::Null, bottom),
        })
    };
    if crate::dbgenv::gxdbg_dync() {
        eprintln!(
            "FASTCALL n={n} taint={taint_mask:b} stale={stale_mask:b} -> {:?}",
            tv.tag()
        );
    }
    tv
}

/// Borrowed read of payload `payload_idx` (0 is the first payload,
/// `rep::payload`). A placeholder or short array reads as the default.
fn variant_payload_read<T: Default>(
    v: &TagValue,
    payload_idx: usize,
    read: impl Fn(&Value) -> T,
) -> T {
    v.with_value(|v| rep::payload(v, payload_idx).map(&read).unwrap_or_default())
}

/// The j-th spine cell of a list value; `None` on a short or malformed chain.
fn list_walk(v: &Value, j: usize) -> Option<&Value> {
    let mut cur = v;
    for _ in 0..j {
        match list::split(cur) {
            Some((_, t)) => cur = t,
            None => return None,
        }
    }
    Some(cur)
}

/// `l op r` over operands with no register form, borrowed: unchecked, a
/// failure reports under [`crate::FAILURE_TARGET`] on a fired operand
/// (matching `node/op.rs`) and bottoms; checked, it returns the catchable
/// `ArithError` value.
fn value_arith(
    op: ArithOp,
    checked: bool,
    l: &TagValue,
    r: &TagValue,
    site: Option<&arcstr::ArcStr>,
) -> TagValue {
    if l.is_bottom() || r.is_bottom() {
        return TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM);
    }
    match l.with_value(|a| r.with_value(|b| arith(op, checked, a.clone(), b.clone()))) {
        Value::Error(e) if !checked => {
            if l.tag().join(r.tag()).triggers()
                && let Some(site) = site
            {
                report_failure!(&format_compact!(
                    "arith error {site} {}",
                    crate::typ::Naked(&e)
                ));
            }
            TagValue::tagged(Value::Null, Tag::FRESH_BOTTOM)
        }
        v => TagValue::fired(v),
    }
}

jit_helpers! { registry = value_helpers;

/// Unwrap an owned `Value::Array` into owned ValArray bits. Its caller
/// sends a tainted operand elsewhere; the shape check only stops a
/// codegen bug from reading another value's payload as array bits.
fn graphix_value_into_array(v: TagValue) -> u64 {
    match v.value() {
        Value::Array(a) => va_bits(a),
        v => panic!("graphix_value_into_array: expected Value::Array, got {v:?}"),
    }
}

/// Borrowed form of [`graphix_value_into_array`]: owned bits out, the
/// caller keeps its Value.
fn graphix_value_into_array_borrowed(v: ManuallyDrop<TagValue>) -> u64 {
    let bits = v.with_value(|v| match v {
        Value::Array(a) => va_bits(a.clone()),
        v => {
            panic!("graphix_value_into_array_borrowed: expected Value::Array, got {v:?}")
        }
    });
    bits
}

/// Drop an owned Value. Disc 0 is never a real Value, so the pending
/// sentinel is rejected before an invalid `Value` materializes.
fn graphix_value_drop(tv: TagValue) {
    // out of drop's reach while the assert may unwind: a sentinel is no Value
    let tv = ManuallyDrop::new(tv);
    assert!(
        !tv.is_sentinel(),
        "graphix_value_drop: zero discriminant — JIT codegen bug \
         (a pending sentinel leaked into a drop)"
    );
    drop(ManuallyDrop::into_inner(tv))
}

/// Clone a borrowed Value (tag preserved); the caller keeps its ref.
fn graphix_value_clone(tv: ManuallyDrop<TagValue>) -> TagValue {
    TagValue::clone(&tv)
}

/// Clone a `Value` from a kernel's value-constants table slot.
///
/// # Safety
/// `ptr` must point to a live `Value` that outlives the JIT'd code.
fn graphix_value_clone_from_static(ptr: *const Value) -> TagValue {
    TagValue::fired(unsafe { (*ptr).clone() })
}

/// The abstract constructor `T(v)`: box `tv` under the abstract type of
/// `site` (a `ConstructSite` constant of the kernel's record, sharing
/// one regular-tree parameter key cell across values minted at this
/// site). Consumes `tv`. A bottom `tv` stays the placeholder: a value of
/// `T` built from one would reach `T`'s core-trait impls, which run only
/// on values that exist.
fn graphix_abstract_wrap(site: *const ConstructSite, tv: TagValue) -> TagValue {
    if tv.is_bottom() {
        return tv;
    }
    let site = unsafe { &*site };
    let (id, params) = match &site.typ.typ {
        Type::Abstract { id, params } => (*id, params.clone()),
        t => {
            panic!("graphix_abstract_wrap: {t} is not an abstract type — JIT codegen bug")
        }
    };
    TagValue::fired(crate::abstract_value::wrap_with_key(
        id,
        site.name.clone(),
        params,
        site.params_key.clone(),
        tv.value(),
    ))
}

fn graphix_abstract_get_arcstr(tv: ManuallyDrop<TagValue>) -> u64 {
    let r = tv.with_value(|v| slot_arcstr(payload_of(v)));
    arcstr_bits(r)
}

fn graphix_abstract_get_array(tv: ManuallyDrop<TagValue>) -> u64 {
    let r = tv.with_value(|v| va_bits(slot_array(payload_of(v)).clone()));
    r
}

fn graphix_abstract_get_value(tv: ManuallyDrop<TagValue>) -> TagValue {
    let r = tv.with_value(|v| {
        TagValue::fired(payload_of(v).cloned().unwrap_or(Value::Null))
    });
    r
}

fn graphix_value_neg(v: ManuallyDrop<TagValue>) -> TagValue {
    v.with_value(neg).map(TagValue::fired).unwrap_or_else(|| TagValue::bottom_null(true).clone())
}

/// # Safety
/// `typ` must point to a type that outlives the kernel invocation.
fn graphix_inferred_type_matches(v: ManuallyDrop<TagValue>, typ: *const Type) -> u8 {
    let typ = unsafe { &*typ };
    guard_panic(0, || v.with_value(|v| typ.is_a(unsafe { kernel_env() }, v) as u8))
}

fn graphix_value_add(
    l: ManuallyDrop<TagValue>,
    r: ManuallyDrop<TagValue>,
    site: *const arcstr::ArcStr,
) -> TagValue {
    value_arith(ArithOp::Add, false, &l, &r, Some(unsafe { &*site }))
}

fn graphix_value_sub(
    l: ManuallyDrop<TagValue>,
    r: ManuallyDrop<TagValue>,
    site: *const arcstr::ArcStr,
) -> TagValue {
    value_arith(ArithOp::Sub, false, &l, &r, Some(unsafe { &*site }))
}

fn graphix_value_mul(
    l: ManuallyDrop<TagValue>,
    r: ManuallyDrop<TagValue>,
    site: *const arcstr::ArcStr,
) -> TagValue {
    value_arith(ArithOp::Mul, false, &l, &r, Some(unsafe { &*site }))
}

fn graphix_value_div(
    l: ManuallyDrop<TagValue>,
    r: ManuallyDrop<TagValue>,
    site: *const arcstr::ArcStr,
) -> TagValue {
    value_arith(ArithOp::Div, false, &l, &r, Some(unsafe { &*site }))
}

fn graphix_value_rem(
    l: ManuallyDrop<TagValue>,
    r: ManuallyDrop<TagValue>,
    site: *const arcstr::ArcStr,
) -> TagValue {
    value_arith(ArithOp::Mod, false, &l, &r, Some(unsafe { &*site }))
}

fn graphix_value_checked_add(l: ManuallyDrop<TagValue>, r: ManuallyDrop<TagValue>) -> TagValue {
    value_arith(ArithOp::Add, true, &l, &r, None)
}

fn graphix_value_checked_sub(l: ManuallyDrop<TagValue>, r: ManuallyDrop<TagValue>) -> TagValue {
    value_arith(ArithOp::Sub, true, &l, &r, None)
}

fn graphix_value_checked_mul(l: ManuallyDrop<TagValue>, r: ManuallyDrop<TagValue>) -> TagValue {
    value_arith(ArithOp::Mul, true, &l, &r, None)
}

fn graphix_value_checked_div(l: ManuallyDrop<TagValue>, r: ManuallyDrop<TagValue>) -> TagValue {
    value_arith(ArithOp::Div, true, &l, &r, None)
}

fn graphix_value_checked_rem(l: ManuallyDrop<TagValue>, r: ManuallyDrop<TagValue>) -> TagValue {
    value_arith(ArithOp::Mod, true, &l, &r, None)
}

/// `l` against `r` in the total order of values: -1, 0 or 1. Borrows
/// both operands.
fn graphix_value_cmp(l: ManuallyDrop<TagValue>, r: ManuallyDrop<TagValue>) -> i8 {
    if l.is_bottom() || r.is_bottom() {
        return 0;
    }
    guard_panic(0, || l.with_value(|a| r.with_value(|b| a.cmp(b) as i8)))
}

/// Value equality; borrows both operands.
fn graphix_value_eq(l: ManuallyDrop<TagValue>, r: ManuallyDrop<TagValue>) -> u8 {
    if l.is_bottom() || r.is_bottom() {
        return 0;
    }
    guard_panic(0, || l.with_value(|a| r.with_value(|b| (a == b) as u8)))
}

/// `bytes[i]`: the `u8` or the index error, via the node-walk's own
/// [`value_index`]. Borrows `v`.
fn graphix_bytes_index(v: ManuallyDrop<TagValue>, i: i64) -> TagValue {
    TagValue::fired(v.with_value(|v| value_index(v, i)))
}

/// `m{key}`: the value or the not-found error, via the shared
/// [`map_get`]. Borrows both operands.
fn graphix_map_ref(map: ManuallyDrop<TagValue>, key: ManuallyDrop<TagValue>, check_key: u64) -> TagValue {
    guard_panic(TagValue::phantom(), || {
        map.with_value(|m| key.with_value(|k| map_get(m, k, check_key != 0)))
            .map(TagValue::fired).unwrap_or_else(TagValue::phantom)
    })
}

/// `a[i..j]` over an array or bytes: `flags` bit0 = `start` present,
/// bit1 = `end` present. Borrows `src`.
fn graphix_array_slice(src: ManuallyDrop<TagValue>, start: i64, end: i64, flags: i64) -> TagValue {
    let s = if flags & 1 != 0 { Some(start) } else { None };
    let e = if flags & 2 != 0 { Some(end) } else { None };
    TagValue::fired(src.with_value(|v| array_slice(v, s, e)))
}

/// Whether `v` is the string `*lit`. Borrows `v`.
fn graphix_value_is_str(v: ManuallyDrop<TagValue>, lit: *const arcstr::ArcStr) -> u8 {
    let lit = unsafe { &*lit };
    v.with_value(|v| matches!(v, Value::String(s) if s == lit)) as u8
}

/// Borrowed test of a variant's tag AND arity against `expected`
/// (`rep::is_variant`): the tag alone does not discriminate
/// `` [`A, `A(i64)] ``.
fn graphix_variant_tag_eq(
    v: ManuallyDrop<TagValue>,
    expected: *const arcstr::ArcStr,
    arity: usize,
) -> u8 {
    let exp = unsafe { &*expected };
    v.with_value(|v| rep::is_variant(v, exp, arity) as u8)
}

/// Owned clone of a variant payload slot as a Value; a shape mismatch
/// yields the drop-safe `Value::Null`.
fn graphix_variant_payload_value(v: ManuallyDrop<TagValue>, payload_idx: usize) -> TagValue {
    let r = v.with_value(|v| rep::payload(v, payload_idx).cloned().unwrap_or(Value::Null));
    TagValue::fired(r)
}

/// Owned `ArcStr` clone of a string variant payload slot; mismatch
/// yields the static empty string.
fn graphix_variant_payload_string(v: ManuallyDrop<TagValue>, payload_idx: usize) -> u64 {
    let r = v.with_value(|v| match rep::payload(v, payload_idx) {
        Some(Value::String(s)) => s.clone(),
        _ => arcstr::ArcStr::new(),
    });
    arcstr_bits(r)
}

/// A variant payload slot's words, borrowed. A shape mismatch yields
/// `Value::Null`.
///
/// # Safety
///
/// The result aliases the parent's slot: it is valid while the parent
/// variant is alive and is never dropped or passed to a consuming
/// helper.
fn graphix_variant_payload_borrowed(v: ManuallyDrop<TagValue>, payload_idx: usize) -> TagValue {
    let r = v.with_value(|v| match rep::payload(v, payload_idx) {
        // SAFETY: a bitwise alias of the slot; the kernel never drops
        // it, so the parent keeps the only ownership.
        Some(p) => TagValue::fired(unsafe { std::ptr::read(p) }),
        None => TagValue::fired(Value::Null),
    });
    r
}

/// Owned `ArcStr` clone of a nullable's string payload; null yields the
/// static empty string.
fn graphix_nullable_string(v: ManuallyDrop<TagValue>) -> u64 {
    let r = v.with_value(|v| match v {
        Value::String(s) => s.clone(),
        _ => arcstr::ArcStr::new(),
    });
    arcstr_bits(r)
}

/// Owned `ValArray` clone of a nullable's composite payload; null
/// yields the empty array.
fn graphix_nullable_array(v: ManuallyDrop<TagValue>) -> u64 {
    let r = v.with_value(|v| match v {
        Value::Array(a) => a.clone(),
        _ => EMPTY_ARR.clone(),
    });
    va_bits(r)
}

/// List-pattern structure test: `k` cells exist; `exact` also requires
/// nil after them. A non-list fails the walk.
fn graphix_list_match(v: ManuallyDrop<TagValue>, k: usize, exact: u8) -> u8 {
    let r = v.with_value(|v| match list_walk(v, k) {
        None => 0,
        Some(cur) => {
            if exact != 0 {
                list::is_nil(cur) as u8
            } else {
                (list::is_nil(cur) || list::split(cur).is_some()) as u8
            }
        }
    });
    r
}

/// Owned clone of the j-th head of a list as a Value; `Null` on a short chain.
fn graphix_list_get_value(v: ManuallyDrop<TagValue>, j: usize) -> TagValue {
    let r = v.with_value(|v| match list_walk(v, j).and_then(|c| list::split(c)) {
        Some((h, _)) => h.clone(),
        None => Value::Null,
    });
    TagValue::fired(r)
}

/// The j-th head of a list's words, borrowed; `Value::Null` on a short
/// chain.
///
/// # Safety
///
/// The result aliases the list's cell: it is valid while the list is
/// alive and is never dropped or passed to a consuming helper.
fn graphix_list_head_borrowed(v: ManuallyDrop<TagValue>, j: usize) -> TagValue {
    let r = v.with_value(|v| match list_walk(v, j).and_then(|c| list::split(c)) {
        // SAFETY: a bitwise alias of the cell's head; the kernel never
        // drops it, so the list keeps the only ownership.
        Some((h, _)) => TagValue::fired(unsafe { std::ptr::read(h) }),
        None => TagValue::fired(Value::Null),
    });
    r
}

/// Owned `ValArray` bits of the j-th head; the empty array on mismatch.
fn graphix_list_get_array(v: ManuallyDrop<TagValue>, j: usize) -> u64 {
    let r = v.with_value(|v| match list_walk(v, j).and_then(|c| list::split(c)) {
        Some((Value::Array(a), _)) => a.clone(),
        _ => EMPTY_ARR.clone(),
    });
    va_bits(r)
}

/// Owned `ArcStr` of the j-th head; the empty string on mismatch.
fn graphix_list_get_string(v: ManuallyDrop<TagValue>, j: usize) -> u64 {
    let r = v.with_value(|v| {
        match list_walk(v, j).and_then(|c| list::split(c)) {
            Some((Value::String(s), _)) => s.clone(),
            _ => arcstr::ArcStr::new(),
        }
    });
    arcstr_bits(r)
}

/// Owned clone of the k-th tail (the `[<h, rest..>]` rest bind), O(1)
/// shared structure; `Null` on a short chain.
fn graphix_list_tail(v: ManuallyDrop<TagValue>, k: usize) -> TagValue {
    let r = v.with_value(|v| match list_walk(v, k) {
        Some(cur) => cur.clone(),
        None => Value::Null,
    });
    TagValue::fired(r)
}

/// Owned `ValArray` bits of a composite variant payload slot; the
/// empty array on mismatch.
fn graphix_variant_payload_array(v: ManuallyDrop<TagValue>, payload_idx: usize) -> u64 {
    let r = v.with_value(|v| match rep::payload(v, payload_idx) {
        Some(Value::Array(inner)) => inner.clone(),
        _ => EMPTY_ARR.clone(),
    });
    va_bits(r)
}

}

// A String SSA value is the raw `ArcStr` pointer; every owned one is
// consumed by a helper or returned across the kernel boundary.

/// Append `v` as its `Display` writes it.
fn push_display<T: std::fmt::Display>(buf: *mut StringBuf, v: T) {
    use std::fmt::Write;
    let _ = write!(unsafe { &mut **buf }, "{v}");
}

jit_helpers! { registry = string_helpers;

/// Owned clone of a kernel strings-table slot.
fn graphix_arcstr_clone_from_static(p: *const arcstr::ArcStr) -> u64 {
    arcstr_bits(unsafe { (*p).clone() })
}

/// Drop an owned ArcStr. Takes raw bits so the zero pending sentinel is
/// rejected before an invalid `ArcStr` (NonNull) materializes.
fn graphix_arcstr_drop(s: u64) {
    drop(unsafe { arcstr_from_bits(s, "graphix_arcstr_drop") })
}

/// Clone a borrowed ArcStr; the caller keeps its ref.
fn graphix_arcstr_clone(s: u64) -> u64 {
    let s = ManuallyDrop::new(unsafe { arcstr_from_bits(s, "graphix_arcstr_clone") });
    arcstr_bits((*s).clone())
}

/// The empty-`ArcStr` placeholder for a tainted String position, as bits.
fn graphix_arcstr_empty() -> u64 {
    arcstr_bits(arcstr::ArcStr::new())
}

/// The empty-`ValArray` placeholder for a tainted composite position,
/// as owned bits.
fn graphix_valarray_empty() -> u64 {
    va_bits(EMPTY_ARR.clone())
}

/// An empty `ValArray` to read borrowed, as bits: one reference held for
/// the process, so a read that never drops it is sound.
fn graphix_valarray_empty_borrowed() -> u64 {
    static HELD: std::sync::LazyLock<u64> =
        std::sync::LazyLock::new(|| va_bits(EMPTY_ARR.clone()));
    *HELD
}

/// Whether `v` is a `*typ`, as a select arm's written type test asks
/// (`Type::is_a`), under the invoking kernel's env loan. Borrows `v`.
fn graphix_value_is_a(typ: *const Type, v: ManuallyDrop<TagValue>) -> u8 {
    let (typ, env) = unsafe { (&*typ, kernel_env()) };
    v.with_value(|v| typ.is_a(env, v)) as u8
}

/// Start an owned string buffer; pair with `graphix_string_buf_finalize`
/// or `graphix_string_buf_drop`.
fn graphix_string_buf_new() -> *mut StringBuf {
    STRING_SHELLS.with(|s| s.take(LPooled::take()))
}

/// Drop a string buf without finalizing.
fn graphix_string_buf_drop(buf: *mut StringBuf) {
    assert!(!buf.is_null(), "graphix_string_buf_drop: null buf — JIT codegen bug");
    STRING_SHELLS.with(|s| unsafe { s.give(buf) })
}

/// Finalize a string buf into an owned ArcStr, consuming the buf.
fn graphix_string_buf_finalize(buf: *mut StringBuf) -> u64 {
    let s = arcstr::ArcStr::from(unsafe { (*buf).as_str() });
    STRING_SHELLS.with(|st| unsafe { st.give(buf) });
    arcstr_bits(s)
}

/// Append an ArcStr's contents to the buf, consuming the ArcStr.
fn graphix_string_buf_push_arcstr(buf: *mut StringBuf, s: u64) {
    let s = unsafe { arcstr_from_bits(s, "graphix_string_buf_push_arcstr") };
    unsafe { &mut *buf }.push_str(&s);
}

/// Append `tv` as string interpolation renders a part of type `typ`
/// (`StringInterpolate::update`), under the invoking kernel's env loan;
/// a bottom part renders nothing, its taint the result's. Consumes `tv`.
fn graphix_string_buf_push_value(buf: *mut StringBuf, typ: *const Type, tv: TagValue) {
    use std::fmt::Write;
    if tv.is_bottom() {
        return;
    }
    let (buf, typ, env) = unsafe { (&mut **buf, &*typ, kernel_env()) };
    guard_panic((), || {
        tv.with_value(|v| match v {
            Value::String(s) => buf.push_str(s),
            v => write!(buf, "{}", crate::typ::TVal { env, typ, v }).unwrap(),
        })
    })
}

}

// The scaffold loops read an Array by index and walk a List or a Map in
// place. List and Map results rebuild on exit through the same
// `node::collection` functions the interpreted MapQ/FoldQ use.

/// How far apart a walked collection's split points stand. A cursor
/// opened at a slot starts from the split point at or before it and
/// steps the rest, so this bounds those steps and sizes the table of
/// points. It has no say in how a loop's slots are chunked.
const SPLIT: usize = 64;

/// A list or a map a fused loop reads in place, a slot an element or an
/// entry. The loop's chunks share it, read-only, and each opens a
/// [`Cursor`] at its first slot. The split points borrow from `held`.
pub(crate) struct Walked {
    len: usize,
    source: Source,
    /// In a keyed loop, the row each slot's key holds in the loop's
    /// per-slot tables, with [`ROW_NEW`] where the key was not held the
    /// run before ([`graphix_walk_keyed`]).
    rows: LPooled<Vec<u64>>,
    /// A key the collection kept stands at another slot than it did.
    reseated: bool,
}

/// A slot's row is new: no state of an earlier run is in it.
pub(crate) const ROW_NEW: u64 = 1 << 63;

/// The table a chain word owns, made at its first use.
///
/// SAFETY: `word` is a chain word of the running kernel's state.
unsafe fn owned_table<'a>(word: *mut u64) -> &'a mut Vec<u64> {
    let word = unsafe { &mut *word };
    if *word == 0 {
        *word = Box::into_raw(Box::new(Vec::<u64>::new())) as u64;
    }
    unsafe { &mut *(*word as *mut Vec<u64>) }
}

/// Read the key a live key row holds.
///
/// SAFETY: `row` is a key row whose flag is [`KEY_LIVE`].
unsafe fn with_key<T>(row: &[u64], f: impl FnOnce(&Value) -> T) -> T {
    debug_assert_eq!(row[0], KEY_LIVE, "with_key on non-live row");
    ManuallyDrop::new(unsafe { TagValue::from_raw(row[1], row[2]) }).with_value(f)
}

/// A live key row holding `key`.
fn key_row(key: &Value) -> [u64; 3] {
    let key = ManuallyDrop::new(key.clone());
    let [disc, payload] = crate::tval::value_words(&key);
    [KEY_LIVE, disc, payload]
}

fn map_len(v: &Value) -> usize {
    match v {
        Value::Map(m) => m.len(),
        _ => 0,
    }
}

/// The key of row `row` leaves: the row keeps what the loop's other
/// tables hold for it until the loop's exit resets them.
fn spend_key(keys: &mut [u64], row: usize) {
    let at = row * KEY_STRIDE as usize;
    if let [KEY_LIVE, disc, payload] = keys[at..][..3] {
        drop(unsafe { TagValue::from_raw(disc, payload) }.value())
    }
    keys[at..][..3].copy_from_slice(&[KEY_SPENT, 0, 0])
}

enum Source {
    /// The cells at slots `SPLIT`, 2 * `SPLIT`, ..
    List { splits: LPooled<Vec<*const Value>>, held: Value },
    /// The keys at slots `SPLIT`, 2 * `SPLIT`, .., found by the first
    /// cursor opened past them: a loop run as one chunk never asks.
    Map { splits: OnceLock<Vec<*const Value>>, held: netidx_value::Map },
}

/// A map's entries from its first, in key order.
type Entries = <&'static netidx_value::Map as IntoIterator>::IntoIter;

/// A map's entries from some key on: the crate does not name the type.
type EntriesFrom = Box<dyn Iterator<Item = (&'static Value, &'static Value)>>;

/// A chunk's place in a [`Walked`] collection, which outlives it.
pub(crate) struct Cursor {
    next: Next,
    /// The parts of the slot the cursor stands on: a list's head, or a
    /// map's key and its value; null before the first step and past the
    /// last slot.
    parts: [*const Value; 2],
}

/// What a cursor's next step reads.
enum Next {
    Cell(*const Value),
    Entries(Entries),
    EntriesFrom(EntriesFrom),
}

impl Walked {
    /// `value` to walk: a list's length and split cells are one walk of
    /// it, from where the box holds it.
    fn new(value: Value) -> Box<Self> {
        let source = match value {
            Value::Map(held) => {
                let len = held.len();
                return Box::new(Self {
                    len,
                    source: Source::Map { splits: OnceLock::new(), held },
                    rows: LPooled::take(),
                    reseated: false,
                });
            }
            held => Source::List { splits: LPooled::take(), held },
        };
        // XCR gemini for gemini: [risk/high] `Walked::new` stores a self-referential raw
        // pointer into `Box<Walked>` (`splits[0] = &walked.source.held`, derived from
        // `&mut *walked`) and then returns `Box<Walked>` by value into
        // `Box::into_raw(walked)` in `graphix_walk`. Moving `Box<Walked>` across
        // function boundaries asserts unique/`noalias` ownership over the heap
        // allocation under Rust's aliasing model, invalidating `splits[0]`, which
        // `Walked::cursor` reads and `Cursor::step` dereferences via `unsafe { &**cell
        // }` on every non-empty fused `list::*` loop. Mirror `Source::Map` by only
        // pushing split points past slot 0 (`*len != 0 && *len % SPLIT == 0`) and
        // starting `lo / SPLIT == 0` cursors directly from `held` (or convert to raw
        // via `Box::into_raw` before taking interior pointers). Found by reading; not
        // run. (f-helpers-04)
        // 2026-12-13 gemini: Walked::new omits self-referential split at len==0 and
        // Walked::cursor starts lo < SPLIT from &self.held; pin
        // fusion::emit_helpers::tests::walked_list_cursor_handles_all_split_boundaries
        let mut walked =
            Box::new(Self { len: 0, source, rows: LPooled::take(), reseated: false });
        let Self { len, source, .. } = &mut *walked;
        if let Source::List { splits, held } = source {
            let mut cell: *const Value = held;
            while let Some((_, tail)) = list::split(unsafe { &*cell }) {
                if *len != 0 && *len % SPLIT == 0 {
                    splits.push(cell)
                }
                *len += 1;
                cell = tail;
            }
        }
        walked
    }

    /// A cursor whose first step stands on slot `lo`.
    fn cursor(&self, lo: usize) -> Cursor {
        let next = match &self.source {
            Source::List { splits, held } => {
                let (mut cell, start): (*const Value, usize) = match lo / SPLIT {
                    0 => (held as *const Value, 0),
                    at => {
                        let idx = (at - 1).min(splits.len().saturating_sub(1));
                        match splits.get(idx) {
                            Some(&c) => (c, (idx + 1) * SPLIT),
                            None => (held as *const Value, 0),
                        }
                    }
                };
                for _ in start..lo {
                    match list::split(unsafe { &*cell }) {
                        Some((_, tail)) => cell = tail,
                        None => break,
                    }
                }
                Next::Cell(cell)
            }
            Source::Map { splits, held } => {
                // SAFETY: the map is boxed with `self`, which outlives
                // every cursor into it.
                let held: &'static netidx_value::Map = unsafe { &*(held as *const _) };
                match lo / SPLIT {
                    0 => {
                        let mut entries = held.into_iter();
                        (0..lo).take_while(|_| entries.next().is_some()).for_each(drop);
                        Next::Entries(entries)
                    }
                    at => {
                        let splits = splits.get_or_init(|| {
                            let keys = held.into_iter().skip(SPLIT).step_by(SPLIT);
                            keys.map(|(k, _)| k as *const Value).collect()
                        });
                        guard_panic(
                            Next::EntriesFrom(Box::new(std::iter::empty())),
                            || {
                                let mut entries: EntriesFrom =
                                    match splits.get(at - 1) {
                                        Some(key) => {
                                            let from = Bound::Included(unsafe { &**key });
                                            Box::new(held.range::<Value, _>((
                                                from,
                                                Bound::Unbounded,
                                            )))
                                        }
                                        None => Box::new(std::iter::empty()),
                                    };
                                let rest = at * SPLIT..lo;
                                rest.take_while(|_| entries.next().is_some())
                                    .for_each(drop);
                                Next::EntriesFrom(entries)
                            },
                        )
                    }
                }
            }
        };
        Cursor { next, parts: NO_PARTS }
    }
}

/// The parts of a cursor that stands on no slot.
const NO_PARTS: [*const Value; 2] = [std::ptr::null(); 2];

impl Cursor {
    fn step(&mut self) {
        let entry = |e: Option<(&'static Value, &'static Value)>| match e {
            Some((k, v)) => [k as *const Value, v as *const Value],
            None => NO_PARTS,
        };
        self.parts = match &mut self.next {
            Next::Cell(cell) => match list::split(unsafe { &**cell }) {
                Some((head, tail)) => {
                    *cell = tail;
                    [head, std::ptr::null()]
                }
                None => NO_PARTS,
            },
            Next::Entries(entries) => entry(entries.next()),
            Next::EntriesFrom(entries) => guard_panic(NO_PARTS, || entry(entries.next())),
        }
    }
}

/// A part of the slot `cursor` stands on: a list's head or a map's key
/// (0), a map's value (1).
fn cursor_part<'a>(cursor: *mut Cursor, part: usize) -> Option<&'a Value> {
    unsafe { (*cursor).parts.get(part)?.as_ref() }
}

jit_helpers! { registry = collection_helpers;

/// A List or a Map value to walk in place, consuming it; the caller owns
/// the [`Walked`] and drops it (`graphix_walk_drop`). Any other value
/// (the tainted placeholder) has no slot.
fn graphix_walk(tv: TagValue) -> *mut Walked {
    Box::into_raw(Walked::new(tv.value()))
}

/// The number of slots of a walked collection.
fn graphix_walk_len(walked: *mut Walked) -> usize {
    unsafe { &*walked }.len
}


/// Give each slot of a walked map its row in a keyed loop's per-slot
/// tables, the row its key held the run before or a free one, and answer
/// how many rows the tables need. `s_word`, `k_word` and `o_word` are the
/// chain words owning the map of the run before, the loop's key rows and
/// the rows its slots held, in order. The last two are made by the first
/// run to meet another map than the one before it: until then a slot's
/// row is its rank. A key that left spends its row. A bottom source
/// (`source_present == 0`) keeps all three as they are: its slots pause.
/// Key order is a core trait's under the kernel's loaned hooks.
fn graphix_walk_keyed(
    walked: *mut Walked,
    s_word: *mut u64,
    k_word: *mut u64,
    o_word: *mut u64,
    source_present: u64,
) -> u64 {
    let stride = KEY_STRIDE as usize;
    let walked = unsafe { &mut *walked };
    let (seen, keys, order) =
        unsafe { (owned_table(s_word), owned_table(k_word), owned_table(o_word)) };
    walked.rows.clear();
    walked.reseated = false;
    let rows = |seen: &[u64], keys: &[u64]| match (keys.len(), seen) {
        (0, []) => 0,
        (0, seen) => unsafe { with_key(seen, |m| map_len(m) as u64) },
        (n, _) => (n / stride) as u64,
    };
    let held = match &walked.source {
        Source::Map { held, .. } if source_present != 0 => held,
        Source::Map { .. } | Source::List { .. } => return rows(seen, keys),
    };
    let now = key_row(&Value::Map(held.clone()));
    match seen[..] {
        [] => {
            seen.extend_from_slice(&now);
            walked.rows.extend((0..held.len() as u64).map(|row| row | ROW_NEW));
            return held.len() as u64;
        }
        // the same words are the same map
        [_, disc, payload] if [disc, payload] == now[1..] => {
            drop(unsafe { TagValue::from_raw(disc, payload) }.value());
            match keys.is_empty() {
                true => walked.rows.extend(0..held.len() as u64),
                false => walked.rows.extend_from_slice(order),
            }
            return rows(seen, keys);
        }
        _ => {}
    }
    if keys.is_empty() {
        unsafe {
            with_key(seen, |prev| {
                if let Value::Map(prev) = prev {
                    keys.reserve(stride * prev.len());
                    prev.into_iter().for_each(|(k, _)| keys.extend_from_slice(&key_row(k)));
                    order.extend(0..prev.len() as u64)
                }
            })
        }
    }
    // Run every map-key `Eq`/`Ord` comparison before mutating `seen`, `keys`,
    // or `order`, so a panic in a user hook leaves them consistent and `order`
    // never points at a `KEY_SPENT` row.
    type MergePlan = (LPooled<Vec<Option<usize>>>, LPooled<Vec<usize>>);
    let outcome: Option<(bool, Option<MergePlan>)> = guard_panic(None, || {
        // the same words are the same value; other words may be an equal one
        let stands = |row: u64, k: &Value| {
            let held = &keys[row as usize * stride..][..3];
            let [disc, payload] = crate::tval::value_words(k);
            (held[1] == disc && held[2] == payload)
                || unsafe { with_key(held, |held| held == k) }
        };
        let reseated =
            held.into_iter().zip(order.iter()).any(|((k, _), row)| !stands(*row, k));
        if !reseated && order.len() == held.len() {
            return Some((false, None));
        }
        let mut olds = order.iter().map(|row| *row as usize).peekable();
        let mut plan: LPooled<Vec<Option<usize>>> = LPooled::take();
        let mut spent: LPooled<Vec<usize>> = LPooled::take();
        plan.reserve(held.len());
        for (k, _) in held.into_iter() {
            let mut kept = None;
            while let Some(row) = olds.peek().copied() {
                match unsafe { with_key(&keys[row * stride..], |held| held.cmp(k)) } {
                    std::cmp::Ordering::Greater => break,
                    std::cmp::Ordering::Equal => {
                        olds.next();
                        kept = Some(row);
                        break;
                    }
                    std::cmp::Ordering::Less => {
                        olds.next();
                        spent.push(row);
                    }
                }
            }
            plan.push(kept);
        }
        spent.extend(olds);
        Some((reseated, Some((plan, spent))))
    });
    let Some((reseated, merge)) = outcome else {
        drop(unsafe { TagValue::from_raw(now[1], now[2]) }.value());
        walked.rows.resize(held.len(), 0);
        return ((keys.len() / stride) as u64).max(1);
    };
    drop(unsafe { TagValue::from_raw(seen[1], seen[2]) }.value());
    seen.copy_from_slice(&now);
    walked.reseated = reseated;
    let Some((mut plan, mut spent)) = merge else {
        walked.rows.extend_from_slice(order);
        return (keys.len() / stride) as u64;
    };
    for row in spent.drain(..) {
        spend_key(keys, row);
    }
    let mut free = 0;
    for ((k, _), kept) in held.into_iter().zip(plan.drain(..)) {
        let row = match kept {
            Some(row) => row as u64,
            None => {
                while free * stride < keys.len() && keys[free * stride] != KEY_FREE {
                    free += 1
                }
                if free * stride == keys.len() {
                    keys.resize(keys.len() + stride, KEY_FREE)
                }
                keys[free * stride..][..3].copy_from_slice(&key_row(k));
                free as u64 | ROW_NEW
            }
        };
        walked.rows.push(row)
    }
    while keys.len() >= stride && keys[keys.len() - stride] == KEY_FREE {
        keys.truncate(keys.len() - stride)
    }
    order.clear();
    order.extend(walked.rows.iter().map(|row| row & !ROW_NEW));
    (keys.len() / stride) as u64
}

/// The rows [`graphix_walk_keyed`] gave the slots, one a slot.
fn graphix_walk_rows(walked: *mut Walked) -> *const u64 {
    unsafe { &*walked }.rows.as_ptr()
}

/// Whether a kept key stands at another slot than it did
/// ([`graphix_walk_keyed`]): 1 or 0.
fn graphix_walk_reseated(walked: *mut Walked) -> u64 {
    unsafe { &*walked }.reseated as u64
}

/// Clear what one of a keyed loop's tables holds for the rows whose keys
/// left ([`KEY_SPENT`] in the key rows `k_word` owns): the table `word`
/// owns, of chains `own_levels` deep or of `stride`-word rows that are
/// `leaf`'s blocks where it is given.
fn graphix_slot_rows_reset(
    word: *mut u64,
    own_levels: u64,
    leaf: *const SiteLeaf,
    stride: u64,
    k_word: *mut u64,
) {
    let (table, keys) =
        unsafe { (*word as *mut Vec<u64>, *k_word as *const Vec<u64>) };
    let (Some(table), Some(keys)) = (unsafe { table.as_mut() }, unsafe { keys.as_ref() })
    else {
        return;
    };
    let (leaf, stride) = (unsafe { leaf.as_ref() }, stride as usize);
    let spent = keys.chunks_exact(KEY_STRIDE as usize).enumerate();
    for (row, _) in spent.filter(|(_, key)| key[0] == KEY_SPENT) {
        if own_levels > 0 {
            if let Some(chain) = table.get_mut(row) {
                unsafe { free_slot_chain(*chain, own_levels - 1, leaf) };
                *chain = 0
            }
        } else if let Some(block) = table.get_mut(row * stride..(row + 1) * stride) {
            if let Some(leaf) = leaf {
                unsafe { free_blocks(block, leaf) }
            }
            block.fill(0)
        }
    }
}

/// Free the rows whose keys left, once every table of the loop has
/// cleared them ([`graphix_slot_rows_reset`]).
fn graphix_keyed_commit(k_word: *mut u64) {
    if let Some(keys) = unsafe { (*k_word as *mut Vec<u64>).as_mut() } {
        for key in keys.chunks_exact_mut(KEY_STRIDE as usize) {
            if key[0] == KEY_SPENT {
                key[0] = KEY_FREE
            }
        }
    }
}

/// Drop a walked collection, once no cursor reads it.
fn graphix_walk_drop(walked: *mut Walked) {
    assert!(!walked.is_null(), "graphix_walk_drop: null — JIT codegen bug");
    drop(unsafe { Box::from_raw(walked) })
}

/// Check a loop's result cache word for a hit on invocation `run_gen` with
/// capture bottom-mask `taint_mask`. `run_gen == 0` disables caching (e.g.
/// under a tail-loop caller whose iterations share a site block). On a hit,
/// advances `last_gen = run_gen` and returns the pointer to
/// `[KEY_LIVE, disc, payload, last_gen, taint_mask]`; otherwise returns null.
fn graphix_loop_cache_hit(
    word: *mut u64,
    run_gen: u64,
    taint_mask: u64,
) -> *const u64 {
    if run_gen == 0 {
        return std::ptr::null();
    }
    let p = unsafe { *word };
    if p == 0 {
        return std::ptr::null();
    }
    let v = unsafe { &mut *(p as *mut Vec<u64>) };
    if v.len() >= LOOP_CACHE_STRIDE as usize
        && v[0] == KEY_LIVE
        && v[3] == run_gen.wrapping_sub(1)
        && v[4] == taint_mask
    {
        v[3] = run_gen;
        v.as_ptr()
    } else {
        std::ptr::null()
    }
}

/// Store a cloned copy of `(disc, payload)` in a loop's result cache word
/// for invocation `run_gen` and capture bottom-mask `taint_mask`, dropping
/// any prior cached value. `run_gen == 0` disables caching and clears any
/// prior entry without allocating.
fn graphix_loop_cache_store(
    word: *mut u64,
    disc: u64,
    payload: u64,
    run_gen: u64,
    taint_mask: u64,
) {
    if run_gen == 0 {
        unsafe { graphix_loop_cache_clear(word) };
        return;
    }
    let slot = unsafe { &mut *word };
    let v = if *slot == 0 {
        let b = Box::new(vec![0u64; LOOP_CACHE_STRIDE as usize]);
        *slot = Box::into_raw(b) as u64;
        unsafe { &mut *(*slot as *mut Vec<u64>) }
    } else {
        let v = unsafe { &mut *(*slot as *mut Vec<u64>) };
        if v[0] == KEY_LIVE {
            drop(unsafe { TagValue::from_raw(v[1], v[2]) }.value());
            v[0] = KEY_FREE;
        }
        v
    };
    let owned = unsafe {
        let borrowed = TagValue::from_raw(disc, payload);
        let cloned = borrowed.value_cloned();
        std::mem::forget(borrowed);
        cloned
    };
    let [clean_disc, c_payload] = crate::tval::value_words(&owned);
    std::mem::forget(owned);
    v[0] = KEY_LIVE;
    v[1] = clean_disc | (disc & crate::tval::TAG_MASK);
    v[2] = c_payload;
    v[3] = run_gen;
    v[4] = taint_mask;
}

/// Invalidate a loop's result cache word and drop any cached value.
fn graphix_loop_cache_clear(word: *mut u64) {
    let p = unsafe { *word };
    if p != 0 {
        let v = unsafe { &mut *(p as *mut Vec<u64>) };
        if v.len() >= LOOP_CACHE_STRIDE as usize {
            if v[0] == KEY_LIVE {
                drop(unsafe { TagValue::from_raw(v[1], v[2]) }.value());
                v[0] = KEY_FREE;
            }
            v[3] = 0;
        }
    }
}

/// A cursor into `walked` whose first step stands on slot `lo`; the
/// caller owns it and drops it (`graphix_cursor_drop`).
fn graphix_walk_cursor(walked: *mut Walked, lo: usize) -> *mut Cursor {
    Box::into_raw(Box::new(unsafe { &*walked }.cursor(lo)))
}

/// Step a cursor to its next slot.
fn graphix_cursor_next(cursor: *mut Cursor) {
    unsafe { &mut *cursor }.step()
}

/// Push each part of the cursor's slot onto a value buf: what a filter
/// keeps of a walked collection, a list's head or a map's key then value.
fn graphix_cursor_keep(cursor: *mut Cursor, buf: *mut LPooled<Vec<Value>>) {
    let parts = unsafe { (*cursor).parts };
    let kept = parts.iter().filter_map(|part| unsafe { part.as_ref() });
    unsafe { &mut *buf }.extend(kept.cloned())
}

/// The slot the cursor stands on as an owned Value, what a find takes
/// of a walked collection: a list's head, or a map's entry as the pair
/// the node-walk answers ([`crate::node::collection::make_pair`]).
fn graphix_cursor_taken(cursor: *mut Cursor) -> TagValue {
    let taken = match (cursor_part(cursor, 0), cursor_part(cursor, 1)) {
        (Some(k), Some(v)) => crate::node::collection::make_pair(k, v),
        (Some(head), None) => head.clone(),
        (None, _) => Value::Null,
    };
    TagValue::fired(taken)
}

/// Drop a cursor.
fn graphix_cursor_drop(cursor: *mut Cursor) {
    assert!(!cursor.is_null(), "graphix_cursor_drop: null — JIT codegen bug");
    drop(unsafe { Box::from_raw(cursor) })
}

/// A part of the cursor's slot (a list's head or a map's key, 0; a map's
/// value, 1) as owned ValArray bits.
fn graphix_cursor_get_array(cursor: *mut Cursor, part: usize) -> u64 {
    va_bits(slot_array(cursor_part(cursor, part)).clone())
}

/// As [`graphix_cursor_get_array`], an owned `ArcStr`.
fn graphix_cursor_get_arcstr(cursor: *mut Cursor, part: usize) -> u64 {
    arcstr_bits(slot_arcstr(cursor_part(cursor, part)))
}

/// As [`graphix_cursor_get_array`], an owned `Value`.
fn graphix_cursor_get_value(cursor: *mut Cursor, part: usize) -> TagValue {
    TagValue::fired(cursor_part(cursor, part).cloned().unwrap_or(Value::Null))
}

/// A List value's first cell as owned ValArray bits, consuming it: what a
/// loop walks in place. A non-list (the tainted placeholder) yields the
/// empty array, which is no cell.
fn graphix_list_cells(tv: TagValue) -> u64 {
    match tv.value() {
        Value::Array(cell) => va_bits(cell),
        _ => va_bits(EMPTY_ARR.clone()),
    }
}

/// The cell after the cell `bits`, borrowed from it; 0 where `bits` is
/// nil or no cell, which ends a walk.
fn graphix_list_next(bits: u64) -> u64 {
    list::tail_cell(unsafe { va_ref(&bits) }).map_or(0, va_borrowed_bits)
}

/// Finalize a value buf into the List of its elements, consuming the buf.
fn graphix_list_finalize(buf: *mut LPooled<Vec<Value>>) -> TagValue {
    let list = list::from_iter(unsafe { (*buf).drain(..) });
    unsafe { buf_give(buf) };
    TagValue::fired(list)
}

/// Finalize a value buf of keys and values, alternating, into the Map of
/// its entries in written order, a later key replacing an earlier one as
/// the node-walk's literal does; consumes the buf. Key order is a core
/// trait's under the kernel's loaned hooks.
fn graphix_map_finalize(buf: *mut LPooled<Vec<Value>>, check_keys: u64) -> TagValue {
    let map = guard_panic(TagValue::phantom(), || {
        let mut drained = unsafe { (*buf).drain(..) };
        let entries = std::iter::from_fn(|| Some((drained.next()?, drained.next()?)));
        match build_map(entries, check_keys != 0, None) {
            Some(v) => TagValue::fired(v),
            None => TagValue::phantom(),
        }
    });
    unsafe { buf_give(buf) };
    map
}

/// Consume finalized ValArray bits and build the List value.
fn graphix_valarray_into_list(bits: u64) -> TagValue {
    let arr = unsafe { va_owned(bits) };
    TagValue::fired(list::from_iter(arr.iter().cloned()))
}

/// Consume finalized ValArray bits of keys and values, alternating (a
/// filter's kept entries, a flat_map's results'), and build the
/// `Value::Map` of them, a later entry of a key replacing an earlier
/// ([`crate::node::collection::entries_to_map`]).
fn graphix_valarray_into_cmap_entries(bits: u64) -> TagValue {
    let arr = unsafe { va_owned(bits) };
    guard_panic(TagValue::phantom(), || {
        let entries = arr.chunks_exact(2).map(|e| (e[0].clone(), e[1].clone()));
        TagValue::fired(crate::node::collection::entries_to_map(&mut entries.collect()))
    })
}

/// Consume finalized ValArray bits of `[k, v]` pairs and build the
/// `Value::Map` ([`crate::node::collection::pairs_to_map`]).
fn graphix_valarray_into_cmap(bits: u64, check_keys: u64) -> TagValue {
    let arr = unsafe { va_owned(bits) };
    guard_panic(TagValue::phantom(), || {
        crate::node::collection::pairs_to_map(arr.iter(), check_keys != 0)
            .map(TagValue::fired).unwrap_or_else(TagValue::phantom)
    })
}

}

/// The payload `.0` reads: an abstract value's, or an error's.
fn payload_of(v: &Value) -> Option<&Value> {
    match v {
        Value::Error(e) => Some(e),
        v => crate::abstract_value::payload(v),
    }
}

/// Borrowed read of an abstract value's payload (`.0`); a non-abstract
/// value reads as the shape's placeholder.
fn abstract_payload_read<T: Default>(tv: &TagValue, f: fn(&Value) -> T) -> T {
    tv.with_value(|v| payload_of(v).map(f).unwrap_or_default())
}

macro_rules! slot_readers {
    ($($fn:ident, $ty:ty, [$($variant:ident)|+];)+) => {
        $(fn $fn(v: &Value) -> $ty {
            match v {
                $(Value::$variant(x) => *x as $ty,)+
                _ => Default::default(),
            }
        })+
    };
}

// Total scalar slot readers: the payload if the slot carries the
// family (fixed-width and varint alike), else 0.
slot_readers! {
    read_slot_i64, i64, [I64 | Z64];
    read_slot_u64, u64, [U64 | V64];
    read_slot_i32, i32, [I32 | Z32];
    read_slot_u32, u32, [U32 | V32];
    read_slot_i16, i16, [I16];
    read_slot_u16, u16, [U16];
    read_slot_i8, i8, [I8];
    read_slot_u8, u8, [U8];
    read_slot_f32, f32, [F32];
    read_slot_f64, f64, [F64];
}

fn read_slot_bool(v: &Value) -> u8 {
    match v {
        Value::Bool(b) => *b as u8,
        _ => 0,
    }
}

/// The placeholder a mismatched or out-of-bounds composite read returns;
/// static so borrowed pointers into it stay valid.
pub(crate) static EMPTY_ARR: std::sync::LazyLock<ValArray> =
    std::sync::LazyLock::new(|| ValArray::from_iter_exact(std::iter::empty()));

/// Free a slot-state chain: `word` is 0 or a `Box<Vec<u64>>`. With
/// `own_levels > 0` each entry is a chain one level down; at 0 the Vec
/// is plain words, or call-site blocks owning chains when `leaf` is given.
///
/// SAFETY: `word` is 0 or the sole owner of a chain the kernel's state
/// words describe; it is not read again.
pub(crate) unsafe fn free_slot_chain(
    word: u64,
    own_levels: u64,
    leaf: Option<&SiteLeaf>,
) {
    if word == 0 {
        return;
    }
    let v = unsafe { Box::from_raw(word as *mut Vec<u64>) };
    if own_levels > 0 {
        for e in v.iter() {
            unsafe { free_slot_chain(*e, own_levels - 1, leaf) };
        }
    } else if let Some(l) = leaf {
        unsafe { free_blocks(&v, l) };
    }
}

/// Free the per-activation block tree rooted at `root` (one
/// `Box<Vec<u64>>` per activation) whose blocks have `layout`: each
/// block's chains, the trees nested in it and its child activations.
/// Iterative: the tree is as deep as the recursion was. Returns the
/// blocks freed.
///
/// SAFETY: `root` is 0 or the sole owner of a tree laid out by `layout`;
/// it is not read again.
pub(crate) unsafe fn free_self_block_tree(root: u64, layout: &ActivationLayout) -> u64 {
    let mut freed = 0u64;
    let mut work: LPooled<Vec<(u64, &ActivationLayout)>> = LPooled::take();
    work.push((root, layout));
    while let Some((p, l)) = work.pop() {
        if p == 0 {
            continue;
        }
        let v = unsafe { Box::from_raw(p as *mut Vec<u64>) };
        freed += 1;
        crate::stack::self_block_freed();
        let word = |rel: u32| v.get(rel as usize).copied().unwrap_or(0);
        for a in l.anchors.iter() {
            unsafe {
                free_slot_chain(word(a.rel), a.own_levels as u64, a.leaf.as_deref())
            };
        }
        for r in l.slot_roots.iter() {
            unsafe {
                free_slot_roots(word(r.rel), r.own_levels, &mut |c| work.push((c, l)))
            };
        }
        work.extend(l.nested.iter().map(|n| (word(n.rel), &*n.layout)));
        work.extend(l.slots.iter().map(|s| (word(*s), l)));
    }
    freed
}

/// Free the tables of the [`SlotRoots`](super::kernel_abi::SlotRoots)
/// chain at `word`, `own_levels` directory levels deep, handing each root
/// word of its leaf to `root`.
///
/// SAFETY: `word` is 0 or the sole owner of such a chain; it is not read
/// again.
unsafe fn free_slot_roots(word: u64, own_levels: u32, root: &mut impl FnMut(u64)) {
    if word == 0 {
        return;
    }
    let v = unsafe { Box::from_raw(word as *mut Vec<u64>) };
    for e in v.iter() {
        match own_levels {
            0 => root(*e),
            n => unsafe { free_slot_roots(*e, n - 1, root) },
        }
    }
}

/// The address of each root word at the leaf of the
/// [`SlotRoots`](super::kernel_abi::SlotRoots) chain whose word is at
/// `word`, `own_levels` directory levels deep.
///
/// SAFETY: `word` addresses 0 or the owner of such a chain.
unsafe fn each_slot_root(
    word: *mut u64,
    own_levels: u32,
    root: &mut impl FnMut(*mut u64),
) {
    let p = unsafe { *word };
    if p == 0 {
        return;
    }
    let v: &mut Vec<u64> = unsafe { &mut *(p as *mut Vec<u64>) };
    for e in v.iter_mut() {
        match own_levels {
            0 => root(e),
            n => unsafe { each_slot_root(e, n - 1, root) },
        }
    }
}

thread_local! {
    /// The reach generation of the running kernel invocation; every
    /// activation block reached is stamped with it and the reclaim
    /// frees the rest. Saved/restored around every kernel invocation.
    pub(crate) static SELF_BLOCK_GEN: Cell<u64> = const { Cell::new(0) };
    /// Activation reaches this invocation; the reclaim runs only when
    /// it is below the live tree size. Saved/restored like
    /// [`SELF_BLOCK_GEN`].
    pub(crate) static SELF_BLOCK_REACHED: Cell<u64> = const { Cell::new(0) };
    /// Activation blocks this invocation allocated. Saved/restored like
    /// [`SELF_BLOCK_GEN`].
    pub(crate) static SELF_BLOCK_MADE: Cell<u64> = const { Cell::new(0) };
}

// XCR gemini for gemini: [bug/high] `reclaim_self_block_tree` and `reclaim_slot_chain`
// free every activation block whose generation stamp differs from the current
// invocation's generation, even when the enclosing non-recursive call site slept (e.g.
// an inactive `select` arm, a bottom scrutinee, or a paused loop slot under a bottom
// source). In the node-walk (`CallSite::sleep`), sleeping a non-recursive call to a
// recursive function preserves its activation tree; freeing it here zeroes
// per-activation state (such as inner loop `prev_len` words) on wake and causes
// spurious re-fires/raises and interp-vs-JIT divergence. Stamp each recursive callee's
// top-level call-site block on entry so `reclaim_self_block_tree` and
// `reclaim_slot_chain` only reclaim subtrees whose enclosing call site ran in this
// generation, and update `FusedKernel::update`'s `tree_size` as `live - freed` instead
// of `reached`. probe:
// design/review-2026-12-12/repro/f-helpers-sleep-reclaim-self-blocks.gx (f-helpers-01)
// 2026-12-13 gemini: non-tail-loop recursive callees stamp entry word 0
// (graphix_site_stamp), SelfBlock/SiteAnchor carry validated stamp: Option<u32>,
// reclaim_self_block_tree/reclaim_slot_chain reclaim only reached sites, and
// SELF_BLOCK_REACHED increments once per block; pins
// fusion::emit::jit::tests::wrapped_kernel_decode_rejects_corrupt_kind_caps_and_layout_bounds
// and lang::cr_w2d::f_helpers_01_sleep_preserves_recursive_self_blocks
/// Free the subtrees of the per-activation block tree at `root` not
/// stamped with `generation`, nulling each freed subtree's root word;
/// the trees nested in a kept block are reclaimed the same way.
/// `root` is the address of the tree's root word. Returns the blocks
/// freed.
///
/// SAFETY: `*root` is 0 or the owner of a tree laid out by `layout`.
pub(crate) unsafe fn reclaim_self_block_tree(
    root: *mut u64,
    layout: &ActivationLayout,
    generation: u64,
) -> u64 {
    let mut freed = 0u64;
    let mut work: LPooled<Vec<(*mut u64, &ActivationLayout)>> = LPooled::take();
    work.push((root, layout));
    while let Some((wp, l)) = work.pop() {
        let p = unsafe { *wp };
        if p == 0 {
            continue;
        }
        let v: &mut Vec<u64> = unsafe { &mut *(p as *mut Vec<u64>) };
        // A block with no stamp word counts as reached: never free what
        // is not proven shed.
        let stamp = v.get(l.words as usize).copied().unwrap_or(generation);
        if stamp != generation {
            unsafe { *wp = 0 };
            freed += unsafe { free_self_block_tree(p, l) };
        } else {
            let len = v.len();
            let base = v.as_mut_ptr();
            let at = |rel: u32| (rel as usize) < len;
            for n in l.nested.iter().filter(|n| at(n.rel)) {
                if n.stamp.is_some_and(|s| v.get(s as usize).copied() != Some(generation))
                {
                    continue;
                }
                work.push((unsafe { base.add(n.rel as usize) }, &*n.layout));
            }
            for s in l.slots.iter().filter(|s| at(**s)) {
                work.push((unsafe { base.add(*s as usize) }, l));
            }
            for r in l.slot_roots.iter().filter(|r| at(r.rel)) {
                unsafe {
                    each_slot_root(base.add(r.rel as usize), r.own_levels, &mut |c| {
                        work.push((c, l))
                    })
                };
            }
            for a in l.anchors.iter().filter(|a| at(a.rel)) {
                if a.stamp.is_some_and(|s| v.get(s as usize).copied() != Some(generation))
                {
                    continue;
                }
                freed += unsafe {
                    reclaim_slot_chain(
                        base.add(a.rel as usize),
                        a.own_levels as u64,
                        a.leaf.as_deref(),
                        generation,
                    )
                };
            }
        }
    }
    freed
}

/// [`reclaim_self_block_tree`] for every tree rooted in the call-site
/// blocks at the leaf of the slot-state chain whose word is at `word`,
/// and in the chains those blocks root. Returns the blocks freed.
///
/// SAFETY: `word` addresses a chain word laid out as `own_levels` and
/// `leaf` describe.
pub(crate) unsafe fn reclaim_slot_chain(
    word: *mut u64,
    own_levels: u64,
    leaf: Option<&SiteLeaf>,
    generation: u64,
) -> u64 {
    let p = unsafe { *word };
    let Some(leaf) = leaf.filter(|_| p != 0) else { return 0 };
    let v: &mut Vec<u64> = unsafe { &mut *(p as *mut Vec<u64>) };
    let mut freed = 0u64;
    if own_levels > 0 {
        for e in v.iter_mut() {
            freed +=
                unsafe { reclaim_slot_chain(e, own_levels - 1, Some(leaf), generation) };
        }
        return freed;
    }
    for block in v.chunks_exact_mut(leaf.stride as usize) {
        for b in leaf.self_blocks.iter() {
            if b.stamp.is_some_and(|s| block[s as usize] != generation) {
                continue;
            }
            freed += unsafe {
                reclaim_self_block_tree(&mut block[b.rel as usize], &b.layout, generation)
            };
        }
        for a in leaf.anchors.iter() {
            if a.stamp.is_some_and(|s| block[s as usize] != generation) {
                continue;
            }
            freed += unsafe {
                reclaim_slot_chain(
                    &mut block[a.rel as usize],
                    a.own_levels as u64,
                    a.leaf.as_deref(),
                    generation,
                )
            };
        }
    }
    freed
}

/// Free what a run of call-site blocks owns: the chains its anchors
/// root and the activation trees its self blocks root.
///
/// SAFETY: `words` are blocks laid out by `leaf`, which own what it names.
unsafe fn free_blocks(words: &[u64], leaf: &SiteLeaf) {
    for block in words.chunks_exact(leaf.stride as usize) {
        if let Some(at) = leaf.key
            && let [KEY_LIVE, disc, payload] = block[at as usize..][..3]
        {
            drop(unsafe { TagValue::from_raw(disc, payload) }.value())
        }
        for a in leaf.anchors.iter() {
            unsafe {
                free_slot_chain(
                    block[a.rel as usize],
                    a.own_levels as u64,
                    a.leaf.as_deref(),
                )
            };
        }
        for b in leaf.self_blocks.iter() {
            unsafe { free_self_block_tree(block[b.rel as usize], &b.layout) };
        }
    }
}

/// The value of struct field `sorted_idx`; `None` past the end, where no
/// field is, or in a tainted position's empty placeholder.
fn struct_field(p: &ValArray, sorted_idx: usize) -> Option<&Value> {
    rep::field_at(p.get(rep::STRUCT_BASE..)?, sorted_idx).map(|(_, v)| v)
}

/// The returned words borrow the slot; no consumer may drop them or outlive it.
unsafe fn slot_value_borrowed(v: Option<&Value>) -> TagValue {
    TagValue::fired(match v {
        Some(v) => unsafe { std::ptr::read(v) },
        None => Value::Null,
    })
}

/// A slot as an array; the static empty array on mismatch.
fn slot_array(v: Option<&Value>) -> &ValArray {
    match v {
        Some(Value::Array(a)) => a,
        _ => &EMPTY_ARR,
    }
}

fn slot_arcstr(v: Option<&Value>) -> arcstr::ArcStr {
    match v {
        Some(Value::String(s)) => s.clone(),
        _ => arcstr::ArcStr::new(),
    }
}

// Element reads return an owned clone (except the `_borrowed` variants),
// so the source array keeps its own ref.

/// The per-prim helper families: one helper per scalar prim, the
/// family fixing the shape. Scalar reads are total (`slot_readers!`);
/// a bool travels as a `u8`.
macro_rules! prim_family {
    (valarray_get $registry:ident: $($name:ident, $t:ty, $read:ident;)*) => {
        jit_helpers! { registry = $registry;
            $(fn $name(bits: u64, idx: usize) -> $t {
                unsafe { va_ref(&bits) }.get(idx).map($read).unwrap_or_default()
            })*
        }
    };
    (cursor_get $registry:ident: $($name:ident, $t:ty, $read:ident;)*) => {
        jit_helpers! { registry = $registry;
            $(fn $name(cursor: *mut Cursor, part: usize) -> $t {
                cursor_part(cursor, part).map($read).unwrap_or_default()
            })*
        }
    };
    (struct_get $registry:ident: $($name:ident, $t:ty, $read:ident;)*) => {
        jit_helpers! { registry = $registry;
            $(fn $name(bits: u64, sorted_idx: usize) -> $t {
                struct_field(unsafe { va_ref(&bits) }, sorted_idx)
                    .map($read)
                    .unwrap_or_default()
            })*
        }
    };
    (variant_payload $registry:ident: $($name:ident, $t:ty, $read:ident;)*) => {
        jit_helpers! { registry = $registry;
            $(fn $name(v: ManuallyDrop<TagValue>, payload_idx: usize) -> $t {
                variant_payload_read(&v, payload_idx, $read)
            })*
        }
    };
    (abstract_get $registry:ident: $($name:ident, $t:ty, $read:ident;)*) => {
        jit_helpers! { registry = $registry;
            $(fn $name(tv: ManuallyDrop<TagValue>) -> $t {
                abstract_payload_read(&tv, $read)
            })*
        }
    };
    (value_buf_push $registry:ident: $($name:ident, $t:ty, $ctor:expr;)*) => {
        jit_helpers! { registry = $registry;
            $(fn $name(buf: *mut LPooled<Vec<Value>>, v: $t) {
                unsafe { (*buf).push($ctor(v)) }
            })*
        }
    };
    (string_buf_push $registry:ident: $($name:ident, $t:ty, $ctor:expr;)*) => {
        jit_helpers! { registry = $registry;
            $(fn $name(buf: *mut StringBuf, v: $t) {
                push_display(buf, PlainScalar(&$ctor(v)))
            })*
        }
    };
}

prim_family! { valarray_get valarray_get_helpers:
    graphix_valarray_get_i64, i64, read_slot_i64;
    graphix_valarray_get_u64, u64, read_slot_u64;
    graphix_valarray_get_i32, i32, read_slot_i32;
    graphix_valarray_get_u32, u32, read_slot_u32;
    graphix_valarray_get_i16, i16, read_slot_i16;
    graphix_valarray_get_u16, u16, read_slot_u16;
    graphix_valarray_get_i8, i8, read_slot_i8;
    graphix_valarray_get_u8, u8, read_slot_u8;
    graphix_valarray_get_f64, f64, read_slot_f64;
    graphix_valarray_get_f32, f32, read_slot_f32;
    graphix_valarray_get_bool, u8, read_slot_bool;
}

prim_family! { cursor_get cursor_get_helpers:
    graphix_cursor_get_i64, i64, read_slot_i64;
    graphix_cursor_get_u64, u64, read_slot_u64;
    graphix_cursor_get_i32, i32, read_slot_i32;
    graphix_cursor_get_u32, u32, read_slot_u32;
    graphix_cursor_get_i16, i16, read_slot_i16;
    graphix_cursor_get_u16, u16, read_slot_u16;
    graphix_cursor_get_i8, i8, read_slot_i8;
    graphix_cursor_get_u8, u8, read_slot_u8;
    graphix_cursor_get_f64, f64, read_slot_f64;
    graphix_cursor_get_f32, f32, read_slot_f32;
    graphix_cursor_get_bool, u8, read_slot_bool;
}

prim_family! { struct_get struct_get_helpers:
    graphix_struct_get_i64, i64, read_slot_i64;
    graphix_struct_get_u64, u64, read_slot_u64;
    graphix_struct_get_i32, i32, read_slot_i32;
    graphix_struct_get_u32, u32, read_slot_u32;
    graphix_struct_get_i16, i16, read_slot_i16;
    graphix_struct_get_u16, u16, read_slot_u16;
    graphix_struct_get_i8, i8, read_slot_i8;
    graphix_struct_get_u8, u8, read_slot_u8;
    graphix_struct_get_f64, f64, read_slot_f64;
    graphix_struct_get_f32, f32, read_slot_f32;
    graphix_struct_get_bool, u8, read_slot_bool;
}

prim_family! { variant_payload variant_payload_helpers:
    graphix_variant_payload_i64, i64, read_slot_i64;
    graphix_variant_payload_u64, u64, read_slot_u64;
    graphix_variant_payload_i32, i32, read_slot_i32;
    graphix_variant_payload_u32, u32, read_slot_u32;
    graphix_variant_payload_i16, i16, read_slot_i16;
    graphix_variant_payload_u16, u16, read_slot_u16;
    graphix_variant_payload_i8, i8, read_slot_i8;
    graphix_variant_payload_u8, u8, read_slot_u8;
    graphix_variant_payload_f64, f64, read_slot_f64;
    graphix_variant_payload_f32, f32, read_slot_f32;
    graphix_variant_payload_bool, u8, read_slot_bool;
}

prim_family! { abstract_get abstract_get_helpers:
    graphix_abstract_get_i64, i64, read_slot_i64;
    graphix_abstract_get_u64, u64, read_slot_u64;
    graphix_abstract_get_i32, i32, read_slot_i32;
    graphix_abstract_get_u32, u32, read_slot_u32;
    graphix_abstract_get_i16, i16, read_slot_i16;
    graphix_abstract_get_u16, u16, read_slot_u16;
    graphix_abstract_get_i8, i8, read_slot_i8;
    graphix_abstract_get_u8, u8, read_slot_u8;
    graphix_abstract_get_f64, f64, read_slot_f64;
    graphix_abstract_get_f32, f32, read_slot_f32;
    graphix_abstract_get_bool, u8, read_slot_bool;
}

prim_family! { value_buf_push value_buf_push_helpers:
    graphix_value_buf_push_i64, i64, Value::I64;
    graphix_value_buf_push_u64, u64, Value::U64;
    graphix_value_buf_push_i32, i32, Value::I32;
    graphix_value_buf_push_u32, u32, Value::U32;
    graphix_value_buf_push_i16, i16, Value::I16;
    graphix_value_buf_push_u16, u16, Value::U16;
    graphix_value_buf_push_i8, i8, Value::I8;
    graphix_value_buf_push_u8, u8, Value::U8;
    graphix_value_buf_push_f64, f64, Value::F64;
    graphix_value_buf_push_f32, f32, Value::F32;
    graphix_value_buf_push_bool, u8, |v: u8| Value::Bool(v != 0);
}

prim_family! { string_buf_push string_buf_push_helpers:
    graphix_string_buf_push_i64, i64, Value::I64;
    graphix_string_buf_push_u64, u64, Value::U64;
    graphix_string_buf_push_i32, i32, Value::I32;
    graphix_string_buf_push_u32, u32, Value::U32;
    graphix_string_buf_push_i16, i16, Value::I16;
    graphix_string_buf_push_u16, u16, Value::U16;
    graphix_string_buf_push_i8, i8, Value::I8;
    graphix_string_buf_push_u8, u8, Value::U8;
    graphix_string_buf_push_f64, f64, Value::F64;
    graphix_string_buf_push_f32, f32, Value::F32;
}

jit_helpers! { registry = string_bool_helpers;

fn graphix_string_buf_push_bool(buf: *mut StringBuf, v: u8) {
    push_display(buf, v != 0)
}

}

/// The table at `word` when an ensure of `len` words would leave it as
/// it is, read without a write: an outlined loop's chunks ensure a
/// level the kernel sized before forking them, all at once.
unsafe fn sized_table(
    word: *const u64,
    len: usize,
    source_present: u64,
) -> Option<*mut u64> {
    let table = unsafe { *word } as *const Vec<u64>;
    if table.is_null() {
        return None;
    }
    let v = unsafe { &*table };
    let unchanged = v.len() == len || (v.len() > len && source_present == 0);
    unchanged.then(|| v.as_ptr() as *mut u64)
}

/// Resize a boxed per-slot `Vec<u64>` owned by `*word` to `len` with
/// prefix retention, invoking `free_tail` on dropped slots when
/// `source_present != 0`. With a tainted source (`source_present == 0`)
/// the table only grows, zero-filled, so in-loop accesses stay in bounds.
unsafe fn resize_slot_table(
    word: *mut u64,
    len: usize,
    source_present: u64,
    free_tail: impl FnOnce(&[u64]),
) -> *mut u64 {
    if let Some(table) = unsafe { sized_table(word, len, source_present) } {
        return table;
    }
    let word = unsafe { &mut *word };
    if *word == 0 {
        *word = Box::into_raw(Box::new(Vec::<u64>::new())) as u64;
    }
    let v = unsafe { &mut *(*word as *mut Vec<u64>) };
    if source_present != 0 && len < v.len() {
        free_tail(&v[len..]);
        v.truncate(len)
    } else if len > v.len() {
        v.resize(len, 0)
    }
    v.as_mut_ptr()
}

jit_helpers! { registry = elem_helpers;

fn graphix_valarray_len(bits: u64) -> usize {
    unsafe { va_ref(&bits) }.len()
}

/// Owned subslice `[start, len - back)` of borrowed ValArray bits; a
/// range the array is too short for yields the empty array (a masked
/// bind reads an array its pattern did not match).
fn graphix_valarray_subslice(bits: u64, start: usize, back: usize) -> u64 {
    let a = unsafe { va_ref(&bits) };
    let r = match a.len().checked_sub(back) {
        Some(end) if end >= start => a.subslice(start..end).unwrap_or_else(|_| EMPTY_ARR.clone()),
        _ => EMPTY_ARR.clone(),
    };
    va_bits(r)
}

/// Widen an integer index or slice bound (`z32`/`z64`/`v32`/`v64` or an
/// integer union) to `i64` via the shared [`index_i64`].
fn graphix_value_index_i64(v: ManuallyDrop<TagValue>) -> i64 {
    v.with_value(index_i64).unwrap_or(i64::MAX)
}

/// Source-level `arr[idx]` via the shared [`array_index`]: the element
/// or the index error; negative `idx` counts from the end.
fn graphix_valarray_index(bits: u64, idx: i64) -> TagValue {
    TagValue::fired(array_index(unsafe { va_ref(&bits) }, idx))
}

/// Resize a scaffold loop's per-slot state table (a boxed `Vec<u64>`
/// owned by `*word`, one word per slot, 0 = no prior observation) to
/// `len` with prefix retention; truncation frees the dropped slots'
/// subtrees (`own_levels`, `leaf` as in [`free_slot_chain`]).
fn graphix_slot_state_table(
    word: *mut u64,
    len: u64,
    source_present: u64,
    own_levels: u64,
    leaf: *const SiteLeaf,
) -> *mut u64 {
    let leaf = unsafe { leaf.as_ref() };
    unsafe {
        resize_slot_table(word, len as usize, source_present, |tail| {
            if own_levels > 0 {
                for e in tail {
                    free_slot_chain(*e, own_levels - 1, leaf);
                }
            }
        })
    }
}

/// [`graphix_slot_state_table`] for the level a forked chunk shares with
/// the others: sized before the fork, so read-only here.
fn graphix_slot_state_table_shared(
    word: *mut u64,
    len: u64,
    source_present: u64,
) -> *mut u64 {
    unsafe { sized_table(word, len as usize, source_present) }.expect(
        "graphix_slot_state_table_shared: a shared chain level not sized before \
         the fork — JIT codegen bug",
    )
}

/// The per-activation block for a self-call, allocated on first use
/// and stamped with the reach generation. `word` is the root word in
/// the caller's block; `desc` is the callee's
/// `KernelSig::site_block_words`, read at run time because a self-call's
/// block size is unknown while its body is still emitting.
fn graphix_site_child_block(
    word: *mut u64,
    desc: *const AtomicU64,
) -> *mut u64 {
    let words = unsafe { (*desc).load(Relaxed) } as usize;
    if words == 0 {
        return std::ptr::null_mut();
    }
    let word = unsafe { &mut *word };
    if *word == 0 {
        // Index `words`, past the emitted layout, holds the generation stamp.
        *word = Box::into_raw(Box::new(vec![0u64; words + 1])) as u64;
        crate::stack::self_block_born();
        SELF_BLOCK_MADE.set(SELF_BLOCK_MADE.get() + 1);
    }
    let v = unsafe { &mut *(*word as *mut Vec<u64>) };
    let generation = SELF_BLOCK_GEN.get();
    if v[words] != generation {
        v[words] = generation;
        SELF_BLOCK_REACHED.set(SELF_BLOCK_REACHED.get() + 1);
    }
    v.as_mut_ptr()
}

/// Stamp a recursive callee's call-site block with the current reach
/// generation on entry so reclamation skips sleeping call sites.
fn graphix_site_stamp(word: *mut u64) {
    if !word.is_null() {
        unsafe { *word = SELF_BLOCK_GEN.get() };
    }
}

/// [`graphix_slot_state_table`] for a chain leaf of per-slot call-site
/// blocks (`stride` words each); truncation frees the dropped blocks'
/// anchor-owned chains.
fn graphix_slot_state_blocks(
    word: *mut u64,
    slots: u64,
    source_present: u64,
    leaf: *const SiteLeaf,
) -> *mut u64 {
    let leaf_ref = unsafe { &*leaf };
    let len = (slots as usize) * (leaf_ref.stride as usize);
    unsafe {
        resize_slot_table(word, len, source_present, |tail| free_blocks(tail, leaf_ref))
    }
}

/// `arr[idx]` as owned ValArray bits.
fn graphix_valarray_get_array(bits: u64, idx: usize) -> u64 {
    va_bits(slot_array(unsafe { va_ref(&bits) }.get(idx)).clone())
}

/// `arr[idx]` as borrowed ValArray bits: valid only while the parent
/// array is alive, never passed to a consuming or dropping helper.
fn graphix_valarray_get_array_borrowed(bits: u64, idx: usize) -> u64 {
    va_borrowed_bits(slot_array(unsafe { va_ref(&bits) }.get(idx)))
}

/// A struct field as borrowed ValArray bits; same lifetime contract as
/// [`graphix_valarray_get_array_borrowed`].
fn graphix_struct_get_array_borrowed(bits: u64, sorted_idx: usize) -> u64 {
    va_borrowed_bits(slot_array(struct_field(unsafe { va_ref(&bits) }, sorted_idx)))
}

/// `arr[idx]` as an owned `ArcStr` (String elem).
fn graphix_valarray_get_arcstr(bits: u64, idx: usize) -> u64 {
    arcstr_bits(slot_arcstr(unsafe { va_ref(&bits) }.get(idx)))
}

/// The result borrows the array slot and must never be dropped.
fn graphix_valarray_get_value_borrowed(bits: u64, idx: usize) -> TagValue {
    unsafe { slot_value_borrowed(va_ref(&bits).get(idx)) }
}

/// The result borrows the struct field and must never be dropped.
fn graphix_struct_get_value_borrowed(bits: u64, idx: usize) -> TagValue {
    unsafe { slot_value_borrowed(struct_field(va_ref(&bits), idx)) }
}

/// `arr[idx]` as an owned `Value`.
fn graphix_valarray_get_value(bits: u64, idx: usize) -> TagValue {
    TagValue::fired(unsafe { va_ref(&bits) }.get(idx).cloned().unwrap_or(Value::Null))
}

/// A struct field as owned ValArray bits.
fn graphix_struct_get_array(bits: u64, sorted_idx: usize) -> u64 {
    va_bits(slot_array(struct_field(unsafe { va_ref(&bits) }, sorted_idx)).clone())
}

fn graphix_struct_get_arcstr(bits: u64, sorted_idx: usize) -> u64 {
    arcstr_bits(slot_arcstr(struct_field(unsafe { va_ref(&bits) }, sorted_idx)))
}

fn graphix_struct_get_value(bits: u64, sorted_idx: usize) -> TagValue {
    TagValue::fired(
        struct_field(unsafe { va_ref(&bits) }, sorted_idx).cloned().unwrap_or(Value::Null),
    )
}

/// Copy the struct `bits`, replacing every field whose name appears in
/// `pairs_buf` (`[name0, val0, ...]`, consumed). Returns the empty array
/// when `bits` is an empty tainted placeholder.
fn graphix_struct_with_entries(
    bits: u64,
    pairs_buf: *mut LPooled<Vec<Value>>,
) -> u64 {
    let mut repls: LPooled<Vec<(arcstr::ArcStr, Value)>> = LPooled::take();
    {
        let mut pairs = unsafe { (*pairs_buf).drain(..) };
        while let (Some(k), Some(v)) = (pairs.next(), pairs.next()) {
            if let Value::String(name) = k {
                repls.push((name, v));
            }
        }
    }
    unsafe { buf_give(pairs_buf) };
    let src = unsafe { va_ref(&bits) };
    if src.len() <= rep::STRUCT_BASE {
        return va_bits(EMPTY_ARR.clone());
    }
    let out = ValArray::from_iter_exact(src.iter().enumerate().map(|(i, slot)| {
        if i < rep::STRUCT_BASE {
            return slot.clone();
        }
        if let Some((name, _)) = rep::field(slot)
            && let Some(pos) = repls.iter().position(|(rn, _)| rn == name)
        {
            let (rn, rv) = repls.swap_remove(pos);
            return rep::make_field(rn, rv);
        }
        slot.clone()
    }));
    va_bits(out)
}

}

/// What a `GXDBG_CALLRET` print shows.
#[cfg(debug_assertions)]
#[derive(Clone, Copy)]
#[repr(u64)]
pub(crate) enum CallRetTag {
    /// A cross-kernel call's result disc.
    CallResult = 1,
    /// A kernel's return disc before the tail folds.
    Return = 2,
    /// The tail-select scrutinee STALE accumulator at a return.
    TailScrutAcc = 3,
    /// The init flag at kernel entry.
    InitFlag = 4,
}

#[cfg(debug_assertions)]
impl CallRetTag {
    fn name(tag: u64) -> &'static str {
        match tag {
            1 => "call-result",
            2 => "return",
            3 => "tail-scrut-acc",
            4 => "init-flag",
            _ => "?",
        }
    }
}

#[cfg(debug_assertions)]
jit_helpers! { registry = debug_helpers;

/// Print a disc word from inside JIT'd code (`GXDBG_CALLRET`); `tag`
/// is a [`CallRetTag`].
fn graphix_dbg_disc(tag: u64, disc: u64) {
    eprintln!("CLIF-DISC {} disc={disc:x}", CallRetTag::name(tag));
}

/// Count a JIT wrapper entry against the running runtime; emitted at the
/// start of every wrapper.
fn graphix_record_jit_invocation() {
    crate::stack::record_invocation(true)
}

}

/// One `?` raise a kernel queued: the site's interned `QopSite` and the
/// error.
pub(crate) type QopRaise = (*const QopSite, Value);

/// An `Effect::Io` call a kernel queued: its site and its arguments.
pub(crate) type IoQueued = (*const crate::IoSite, SmallVec<[Value; 2]>);

/// What a kernel run leaves its wrapper to do, each in execution order:
/// deliver its `?` raises and perform its `Io` calls.
pub(crate) struct Deferred {
    pub(crate) raises: LPooled<Vec<QopRaise>>,
    pub(crate) io: LPooled<Vec<IoQueued>>,
}

impl Deferred {
    pub(crate) fn new() -> Self {
        Self { raises: LPooled::take(), io: LPooled::take() }
    }

    fn raise(&mut self, raise: QopRaise) {
        self.raises.push(raise);
        self.charge()
    }

    fn perform(&mut self, call: IoQueued) {
        self.io.push(call);
        self.charge()
    }

    /// A queue grows with its run, so it counts against the runtime's
    /// activation budget.
    fn charge(&self) {
        let total = DEFERRED_TOTAL.with(|c| c.get());
        let queued = match total.is_null() {
            // SAFETY: installed by `with_deferred` (and loaned to scoped
            // `par_loop` chunks) for the duration of the kernel invocation.
            false => unsafe { (*total).fetch_add(1, Relaxed) + 1 },
            true => (self.raises.len() + self.io.len()) as u64,
        };
        crate::stack::effects_queued(queued)
    }
}

thread_local! {
    /// Sticky abort flag: set on a whole-kernel abort path, reset by
    /// `FusedKernel::update` before each wrapper call and read after; set
    /// means the result is the abort sentinel.
    pub(crate) static KERNEL_ABORT: Cell<bool> = const { Cell::new(false) };

    /// A panic a fast fn or a value hook raised inside the running
    /// kernel, which `FusedKernel::update` resumes after the run.
    static KERNEL_PANIC: RefCell<Option<Box<dyn Any + Send>>> = const { RefCell::new(None) };

    /// The invoking kernel's type environment, loaned for one wrapper
    /// call ([`with_kernel_env`]); null when no kernel is in flight.
    pub(crate) static KERNEL_ENV: Cell<*const crate::env::Env> =
        const { Cell::new(std::ptr::null()) };

    /// The invocation's deferred work, drained after the wrapper returns
    /// ([`with_deferred`]); a kernel never delivers or performs mid-run.
    static DEFERRED: RefCell<Deferred> = RefCell::new(Deferred::new());

    /// Shared deferred-effect count for the running kernel invocation and all
    /// its outlined `par_loop` chunks, so chunking cannot split a run below
    /// `Control::activation_budget`; null outside [`with_deferred`].
    pub(crate) static DEFERRED_TOTAL: Cell<*const AtomicU64> =
        const { Cell::new(std::ptr::null()) };
}

/// What a kernel run reports through this thread (its abort, panic and
/// activation reach and made counts), cleared for a run nested in an
/// enclosing one, whose own is set aside and put back when this drops, an
/// unwind included.
pub(crate) struct RunLocals {
    abort: bool,
    panic: Option<Box<dyn Any + Send>>,
    reached: u64,
    made: u64,
}

/// What a kernel run reported.
pub(crate) struct RunReport {
    pub(crate) aborted: bool,
    pub(crate) panic: Option<Box<dyn Any + Send>>,
    pub(crate) reached: u64,
    pub(crate) made: u64,
}

impl RunLocals {
    pub(crate) fn enter() -> Self {
        Self {
            abort: KERNEL_ABORT.with(|c| c.replace(false)),
            panic: take_kernel_panic(),
            reached: SELF_BLOCK_REACHED.with(|c| c.replace(0)),
            made: SELF_BLOCK_MADE.with(|c| c.replace(0)),
        }
    }

    /// What the run reported, taken before the enclosing run's comes back.
    pub(crate) fn report(&self) -> RunReport {
        RunReport {
            aborted: KERNEL_ABORT.with(|c| c.get()),
            panic: take_kernel_panic(),
            reached: SELF_BLOCK_REACHED.with(|c| c.get()),
            made: SELF_BLOCK_MADE.with(|c| c.get()),
        }
    }
}

impl Drop for RunLocals {
    fn drop(&mut self) {
        KERNEL_ABORT.with(|c| c.set(self.abort));
        KERNEL_PANIC.with(|q| *q.borrow_mut() = self.panic.take());
        SELF_BLOCK_REACHED.with(|c| c.set(self.reached));
        SELF_BLOCK_MADE.with(|c| c.set(self.made));
    }
}

pub(crate) fn take_kernel_panic() -> Option<Box<dyn Any + Send>> {
    KERNEL_PANIC.with(|p| p.borrow_mut().take())
}

/// Report `p` as the running kernel's panic; the run's first stands.
pub(crate) fn set_kernel_panic(p: Box<dyn Any + Send>) {
    KERNEL_PANIC.with(|q| {
        let mut q = q.borrow_mut();
        if q.is_none() {
            *q = Some(p)
        }
    })
}

/// Whether the running kernel must leave at its next poll: the runtime
/// asked it to, or it recorded a panic.
fn run_stops() -> bool {
    crate::stack::interrupted() || KERNEL_PANIC.with(|q| q.borrow().is_some())
}

/// Append what a chunk run deferred to this thread's queue.
pub(crate) fn queue_deferred(d: &mut Deferred) {
    let added = d.raises.len() + d.io.len();
    let shared = !DEFERRED_TOTAL.with(|c| c.get()).is_null();
    DEFERRED.with(|q| {
        let mut q = q.borrow_mut();
        q.raises.extend(d.raises.drain(..));
        q.io.extend(d.io.drain(..));
        if added > 0 && !shared {
            crate::stack::effects_queued((q.raises.len() + q.io.len()) as u64);
        }
    })
}

/// A chunk's value buf of capacity `cap`, taken on the thread that will
/// finalize or discard it, so a pool's take and give stay on one thread.
pub(crate) fn value_buf_new(cap: usize) -> u64 {
    buf_take(cap) as u64
}

/// Drop a chunk's value buf whose slots are not taken.
pub(crate) unsafe fn value_buf_discard(buf: u64) {
    unsafe { buf_give(buf as *mut ValueBuf) }
}

/// One chunk's value buf as owned `ValArray` bits.
pub(crate) unsafe fn value_buf_finalize(buf: u64) -> u64 {
    unsafe { graphix_valarray_finalize(buf as *mut ValueBuf) }
}

/// Concatenate chunks' value bufs, in order, into owned `ValArray`
/// bits, consuming the bufs.
pub(crate) unsafe fn value_bufs_finalize(bufs: impl Iterator<Item = u64>) -> u64 {
    let bufs: LPooled<Vec<*mut ValueBuf>> = bufs.map(|b| b as *mut ValueBuf).collect();
    let left = bufs.iter().map(|b| unsafe { (**b).len() }).sum();
    let values = bufs.iter().flat_map(|b| unsafe { (**b).drain(..) });
    let bits = va_bits(crate::valarray_of(left, values));
    for b in bufs.iter() {
        unsafe { buf_give(*b) }
    }
    bits
}

/// Count a fused kernel run against the running runtime once a kernel
/// commits to running.
#[cfg(debug_assertions)]
pub(crate) fn record_fusion_invocation() {
    crate::stack::record_invocation(false)
}

#[cfg(test)]
mod tests {
    use super::*;
    use std::ptr::from_ref;

    #[test]
    fn map_helpers_refuse_reference_keys() {
        let reference = crate::reference::reference(crate::BindId::new(), None);
        for check in [0, 1] {
            for key in [reference.clone(), rep::tuple([Value::I64(1), reference.clone()])]
            {
                unsafe {
                    let mut out = MaybeUninit::<TagValue>::uninit();
                    let buf = graphix_value_buf_new(2);
                    (*buf).extend([key.clone(), Value::I64(2)]);
                    graphix_map_finalize(buf, check, out.as_mut_ptr());
                    assert_eq!(out.assume_init().is_bottom(), check != 0);

                    let pairs = ValArray::from_iter_exact(
                        [rep::tuple([key.clone(), Value::I64(2)])].into_iter(),
                    );
                    let mut out = MaybeUninit::<TagValue>::uninit();
                    graphix_valarray_into_cmap(va_bits(pairs), check, out.as_mut_ptr());
                    assert_eq!(out.assume_init().is_bottom(), check != 0);

                    let map = TagValue::fired(Value::Map(netidx_value::Map::new()));
                    let key = TagValue::fired(key);
                    let mut out = MaybeUninit::<TagValue>::uninit();
                    graphix_map_ref(
                        from_ref(&map).cast(),
                        from_ref(&key).cast(),
                        check,
                        out.as_mut_ptr(),
                    );
                    assert_eq!(out.assume_init().is_bottom(), check != 0);
                }
            }
        }
    }

    #[test]
    fn value_arithmetic_borrows_operands() {
        let site = arcstr::literal!("test:1:1");
        let input = TagValue::fired("decimal:1.5".parse().unwrap());
        let result = value_arith(ArithOp::Add, false, &input, &input, Some(&site));
        assert_eq!(result.value_cloned(), "decimal:3.0".parse::<Value>().unwrap());
        assert_eq!(input.value_cloned(), "decimal:1.5".parse::<Value>().unwrap());
        // Failed varint/decimal division bottoms unchecked and returns ArithError checked.
        let v7 = TagValue::fired(Value::V64(7));
        let v0 = TagValue::fired(Value::V64(0));
        assert!(value_arith(ArithOp::Div, false, &v7, &v0, Some(&site)).is_bottom());
        assert!(matches!(
            value_arith(ArithOp::Div, true, &v7, &v0, None).value_cloned(),
            Value::Error(_)
        ));
        let d7 = TagValue::fired("decimal:7.0".parse().unwrap());
        let d0 = TagValue::fired("decimal:0.0".parse().unwrap());
        assert!(value_arith(ArithOp::Div, false, &d7, &d0, Some(&site)).is_bottom());
    }

    /// A builder dropped with a large capacity leaves none of it behind
    /// for the next builder.
    #[test]
    fn a_builder_keeps_no_outsized_capacity() {
        unsafe {
            let large = graphix_value_buf_new(1_000_000);
            graphix_value_buf_drop(large);
            let small = graphix_value_buf_new(1);
            assert!((*small).capacity() < 1_000_000);
            graphix_value_buf_drop(small);
            let large = graphix_string_buf_new();
            (*large).reserve(1_000_000);
            graphix_string_buf_drop(large);
            let small = graphix_string_buf_new();
            assert!((*small).capacity() < 1_000_000);
            graphix_string_buf_drop(small);
        }
    }

    /// `graphix_fastcall`'s tag rules: the arg masks decide the tag,
    /// a tainted arg bottoms without calling, `None` is a bottom.
    #[test]
    fn fastcall_tags_follow_the_arg_discs() {
        fn len(args: &[Value]) -> Option<Value> {
            match args {
                [Value::Array(a)] => Some(Value::I64(a.len() as i64)),
                _ => None,
            }
        }
        fn never(args: &[Value]) -> Option<Value> {
            panic!("a tainted arg must not reach the fn ({} args)", args.len())
        }
        fn none(_: &[Value]) -> Option<Value> {
            None
        }
        let arr = Value::Array(ValArray::from_iter_exact(
            [Value::I64(1), Value::I64(2), Value::I64(3)].into_iter(),
        ));
        let args = vec![arr];
        let (ap, n) = (args.as_ptr() as u64, args.len() as u64);
        let fp = len as *const () as u64;
        let fastcall = |f: u64, taint: u64, stale: u64| {
            let mut out = std::mem::MaybeUninit::<TagValue>::uninit();
            unsafe {
                graphix_fastcall(f, ap, n, taint, stale, out.as_mut_ptr());
                out.assume_init()
            }
        };
        let tv = fastcall(fp, 0, 0);
        assert_eq!(tv.tag(), Tag::FIRED);
        assert_eq!(tv.value_cloned(), Value::I64(3));
        let tv = fastcall(fp, 0, 0b1);
        assert_eq!(tv.tag(), Tag::STALE);
        assert_eq!(tv.value_cloned(), Value::I64(3));
        let never_p = never as *const () as u64;
        let tv = fastcall(never_p, 0b1, 0);
        assert_eq!(tv.tag(), Tag::FRESH_BOTTOM);
        let tv = fastcall(never_p, 0b1, 0b1);
        assert_eq!(tv.tag(), Tag::STALE_BOTTOM);
        let tv = fastcall(none as *const () as u64, 0, 0);
        assert_eq!(tv.tag(), Tag::FRESH_BOTTOM);
        assert_eq!(args.len(), 1);
    }

    #[test]
    fn walk_keyed_and_cursor_guard_panicking_hooks() {
        use graphix_types::{
            GcSlice,
            abstract_value::{self, GxAbstract, ValueHookDispatch, with_value_hooks},
            typ::AbstractId,
        };
        use std::{
            cmp::Ordering,
            sync::atomic::{AtomicUsize, Ordering as AtomicOrd},
        };

        struct HookState {
            eq_mode: AtomicUsize,      // 0 = normal, 1 = always false, 2 = panic
            cmp_panic_at: AtomicUsize, // 0 = never, n = panic on nth cmp
            cmp_calls: AtomicUsize,
        }

        fn hook_eq(s: *mut u8, a: &GxAbstract, b: &GxAbstract) -> Option<bool> {
            let st = unsafe { &*(s as *const HookState) };
            match st.eq_mode.load(AtomicOrd::SeqCst) {
                0 => Some(a.payload == b.payload),
                1 => Some(false),
                _ => panic!("test eq hook panic"),
            }
        }
        fn hook_eq_applies(_: *mut u8, _: &GxAbstract) -> bool {
            true
        }
        fn hook_hash(_: *mut u8, a: &GxAbstract) -> Option<Value> {
            Some(a.payload.clone())
        }
        fn hook_cmp(s: *mut u8, a: &GxAbstract, b: &GxAbstract) -> Option<Ordering> {
            let st = unsafe { &*(s as *const HookState) };
            let call = st.cmp_calls.fetch_add(1, AtomicOrd::SeqCst) + 1;
            let panic_at = st.cmp_panic_at.load(AtomicOrd::SeqCst);
            if panic_at > 0 && call >= panic_at {
                panic!("test cmp hook panic");
            }
            Some(a.payload.cmp(&b.payload))
        }
        fn hook_cmp_applies(_: *mut u8, _: &GxAbstract) -> bool {
            true
        }
        fn hook_fmt(_: *mut u8, _: &GxAbstract) -> Option<arcstr::ArcStr> {
            None
        }
        fn hook_to_value(_: *mut u8, _: &GxAbstract) -> Option<abstract_value::CastHook> {
            None
        }
        fn hook_from_value(
            _: *mut u8,
            _: &Type,
            _: &Value,
        ) -> Option<abstract_value::CastHook> {
            None
        }

        let id = AbstractId::of(&crate::expr::ModPath::root(), "TestKey");
        let mk_key = |n: i64| {
            abstract_value::wrap(
                id,
                arcstr::literal!("TestKey"),
                GcSlice::from_iter([]),
                Value::I64(n),
            )
        };
        let mut state = HookState {
            eq_mode: AtomicUsize::new(0),
            cmp_panic_at: AtomicUsize::new(0),
            cmp_calls: AtomicUsize::new(0),
        };
        let hooks = ValueHookDispatch {
            state: (&mut state as *mut HookState).cast(),
            eq: hook_eq,
            eq_applies: hook_eq_applies,
            hash: hook_hash,
            cmp: hook_cmp,
            cmp_applies: hook_cmp_applies,
            fmt: hook_fmt,
            to_value: hook_to_value,
            from_value: hook_from_value,
            read_as_rep: |_, _| true,
        };

        // 1. Mid-merge panic inside `graphix_walk_keyed` is caught via `guard_panic`,
        //    leaves `seen`/`keys`/`order` consistent with no `KEY_SPENT` rows in
        //    `order`, and allows subsequent calls to proceed without UB.
        let mut m1 = netidx_value::Map::new();
        m1.insert_cow(mk_key(1), Value::I64(10));
        m1.insert_cow(mk_key(2), Value::I64(20));
        let mut m2 = netidx_value::Map::new();
        m2.insert_cow(mk_key(2), Value::I64(200));
        m2.insert_cow(mk_key(3), Value::I64(300));

        let mut s_word = 0u64;
        let mut k_word = 0u64;
        let mut o_word = 0u64;
        let leaf = SiteLeaf::keys();

        unsafe {
            with_value_hooks(&hooks, || {
                // Run 1: populate initial `seen` with m1.
                let locals = RunLocals::enter();
                let tv1 = TagValue::fired(Value::Map(m1.clone()));
                let w1 = graphix_walk(std::ptr::from_ref(&tv1).cast());
                std::mem::forget(tv1);
                let cap1 =
                    graphix_walk_keyed(w1, &mut s_word, &mut k_word, &mut o_word, 1);
                assert_eq!(cap1, 2);
                assert!(locals.report().panic.is_none());
                graphix_walk_drop(w1);

                // Run 2: force reseat, let 1st cmp (`K(1) < K(2)`) pass and panic on 2nd cmp (`K(2) == K(2)`).
                state.eq_mode.store(1, AtomicOrd::SeqCst);
                state.cmp_calls.store(0, AtomicOrd::SeqCst);
                state.cmp_panic_at.store(2, AtomicOrd::SeqCst);
                let locals = RunLocals::enter();
                let tv2 = TagValue::fired(Value::Map(m2.clone()));
                let w2 = graphix_walk(std::ptr::from_ref(&tv2).cast());
                std::mem::forget(tv2);
                let cap2 =
                    graphix_walk_keyed(w2, &mut s_word, &mut k_word, &mut o_word, 1);
                let report = locals.report();
                assert!(report.panic.is_some(), "expected cmp panic to be recorded");
                assert!(cap2 >= 1);
                assert_eq!((&(*w2).rows).len(), 2);
                assert!((&(*w2).rows).iter().all(|&r| (r & !ROW_NEW) < cap2));
                // Verify every row referenced by `order` is still `KEY_LIVE`.
                let keys = &*(k_word as *const Vec<u64>);
                let order = &*(o_word as *const Vec<u64>);
                assert_eq!(order.len(), 2);
                for &row in order {
                    assert_eq!(keys[row as usize * KEY_STRIDE as usize], KEY_LIVE);
                }
                graphix_walk_drop(w2);

                // Run 3: disarm panic and run with m2; must merge cleanly with no UB.
                state.eq_mode.store(0, AtomicOrd::SeqCst);
                state.cmp_panic_at.store(0, AtomicOrd::SeqCst);
                let locals = RunLocals::enter();
                let tv3 = TagValue::fired(Value::Map(m2.clone()));
                let w3 = graphix_walk(std::ptr::from_ref(&tv3).cast());
                std::mem::forget(tv3);
                let cap3 =
                    graphix_walk_keyed(w3, &mut s_word, &mut k_word, &mut o_word, 1);
                assert!(locals.report().panic.is_none());
                assert_eq!(cap3, 3);
                assert_eq!((&(*w3).rows).as_slice(), &[1, 2 | ROW_NEW]);
                graphix_walk_drop(w3);

                // 2. Panic inside `graphix_walk_cursor` (`held.range` past `SPLIT`)
                //    is caught via `guard_panic` and returns a valid droppable cursor.
                let mut big = netidx_value::Map::new();
                for i in 0..(SPLIT + 8) as i64 {
                    big.insert_cow(mk_key(i), Value::I64(i));
                }
                state.cmp_calls.store(0, AtomicOrd::SeqCst);
                state.cmp_panic_at.store(1, AtomicOrd::SeqCst);
                let locals = RunLocals::enter();
                let tv_big = TagValue::fired(Value::Map(big));
                let w_big = graphix_walk(std::ptr::from_ref(&tv_big).cast());
                std::mem::forget(tv_big);
                let cur = graphix_walk_cursor(w_big, SPLIT + 1);
                assert!(!cur.is_null(), "panicked cursor must stay non-null for drop");
                assert!(locals.report().panic.is_some(), "expected range panic recorded");
                graphix_cursor_next(cur);
                graphix_cursor_drop(cur);
                graphix_walk_drop(w_big);
            });
            free_slot_chain(s_word, 0, Some(&leaf));
            free_slot_chain(k_word, 0, Some(&leaf));
            free_slot_chain(o_word, 0, None);
        }
    }

    #[test]
    fn walked_list_cursor_handles_all_split_boundaries() {
        for len in [
            0usize,
            1,
            SPLIT - 1,
            SPLIT,
            SPLIT + 1,
            2 * SPLIT - 1,
            2 * SPLIT,
            2 * SPLIT + 1,
            200,
        ] {
            let list_val = list::from_iter((0..len as i64).map(Value::I64));
            let walked = Walked::new(list_val);
            assert_eq!(walked.len, len);
            let test_los: Vec<usize> = [
                0,
                1,
                len.saturating_sub(1),
                len,
                len + 5,
                SPLIT.saturating_sub(1),
                SPLIT,
                SPLIT + 1,
                2 * SPLIT - 1,
                2 * SPLIT,
                2 * SPLIT + 1,
            ]
            .into_iter()
            .collect();
            for lo in test_los {
                let mut cur = walked.cursor(lo);
                let mut got = Vec::new();
                loop {
                    cur.step();
                    if cur.parts[0].is_null() {
                        break;
                    }
                    let v = unsafe { &*cur.parts[0] };
                    got.push(match v {
                        Value::I64(n) => *n,
                        other => panic!("unexpected list elem {other:?}"),
                    });
                }
                let expected: Vec<i64> =
                    if lo < len { (lo as i64..len as i64).collect() } else { Vec::new() };
                assert_eq!(got, expected, "len={len} lo={lo}");
            }
        }
    }
}

/// The invoking kernel's env loan ([`with_kernel_env`]).
///
/// SAFETY: the loan is scoped to the enclosing wrapper call, during which
/// `Env` is not touched mutably.
unsafe fn kernel_env<'a>() -> &'a crate::env::Env {
    let env = KERNEL_ENV.with(|c| c.get());
    if env.is_null() {
        panic!(
            "no kernel env loaned — FusedKernel::update must run the wrapper \
             under `with_kernel_env`"
        );
    }
    unsafe { &*env }
}

/// Loan `env` (`KERNEL_ENV`) to the JIT'd code `f` runs; nested
/// invocations stack.
pub(crate) fn with_kernel_env<T>(env: &crate::env::Env, f: impl FnOnce() -> T) -> T {
    let _env = crate::Restore::replace(&KERNEL_ENV, env as *const _);
    f()
}

fn swap_deferred<T>(f: impl FnOnce() -> T) -> (T, Deferred) {
    struct Outer(Option<Deferred>);
    impl Drop for Outer {
        fn drop(&mut self) {
            if let Some(outer) = self.0.take() {
                DEFERRED.with(|q| *q.borrow_mut() = outer)
            }
        }
    }
    let mut outer = Outer(Some(
        DEFERRED.with(|q| std::mem::replace(&mut *q.borrow_mut(), Deferred::new())),
    ));
    let r = f();
    let outer = outer.0.take().expect("set at the start");
    let mine = DEFERRED.with(|q| std::mem::replace(&mut *q.borrow_mut(), outer));
    (r, mine)
}

/// Run `f` against a fresh deferred queue and shared invocation counter,
/// returning what it deferred in order; an enclosing invocation's queue and
/// counter are set aside and restored.
pub(crate) fn with_deferred<T>(f: impl FnOnce() -> T) -> (T, Deferred) {
    let total = AtomicU64::new(0);
    let _total = crate::Restore::replace(&DEFERRED_TOTAL, &total as *const AtomicU64);
    swap_deferred(f)
}

/// Run an outlined `par_loop` chunk against a fresh deferred queue while
/// keeping the enclosing invocation's [`DEFERRED_TOTAL`] counter.
pub(crate) fn with_chunk_deferred<T>(f: impl FnOnce() -> T) -> (T, Deferred) {
    swap_deferred(f)
}
