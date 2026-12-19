#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
#![recursion_limit = "256"]

// Both engines read a narrow scalar from a value word's low bytes.
#[cfg(target_endian = "big")]
compile_error!("graphix supports little-endian targets only");
pub use graphix_types::{
    AbstractTypeRegistry, BindId, CFlag, LambdaId, LambdaInstanceId, LibState, MINT_BASE,
    PrintFlag, SourcePosition, TypArc, TypSlice, TypeFlags, abstract_value, arg,
    block_component, dbg_flag, defetyp, env, err, errf, expr, format_with_flags, ide,
    is_block_component, is_fn_block, is_lowered, is_method_block, list, mod_root,
    place_component, reference, rep, shared_map, tracked, typ, valarray_of,
};
pub(crate) use graphix_types::{
    AddrMap, AddrSet, CAST_ERR, CAST_ERR_TAG, Restore, profile, stack,
};

pub mod analysis;
pub mod branch;
mod callees;
pub mod cost;
mod ctx;
pub(crate) mod dbgenv;
pub mod effects;
mod event;
pub mod explain;
pub mod fusion;
pub mod image;
mod input;
pub mod node;
pub mod node_shape;
pub(crate) mod perfdbg;
pub mod prune;
pub mod rt;
mod scope;
pub mod seek;
mod traits;
pub mod tval;

pub use callees::Saved;
pub(crate) use callees::{StaticCallees, StaticHold};
// Packages implementing `Apply::emit_clif` take cranelift through the
// compiler, so they stay in version lockstep with the JIT.
pub use cranelift_codegen;
pub use cranelift_frontend;
pub use ctx::{CompileCtx, DefAssertionId, DefAssertionKind, ExecCtx, ExecState};
pub(crate) use ctx::{
    DefAssertion, DefAssertions, FnArgIdentity, ResolvingLambda, ResolvingMatch,
    UnresolvedTraitCalls,
};
pub use effects::Effect;
pub use enumflags2::BitFlags;
pub use event::{
    BuiltinBindInfo, CBATCH_POOL, Event, Late, LateFires, LateFiresIter, Notify, Refs,
    View,
};
pub(crate) use expr::ExprId;
pub use fusion::FusionStats;
pub(crate) use input::{
    Completed, Input, Pending, Undecided, ZonkMark, check_and_fuse_with,
    check_attribute_census, check_attribute_targets, check_pending_imports,
    check_pending_names, defer_silent_catch, defer_unresolved_names,
    defer_unresolved_names_seen, defer_written_names, holds_generic,
    recheck_pending_typedefs, resite_pending_name, seed_node_types,
    warn_later_block_names, with_attribute_frame, zonk_ctx,
};
pub use input::{
    check_and_fuse, compile, compile_script, compile_stmt, fusion_on, record_expr_types,
    shown_type,
};
pub use node::{WriteTarget, error::diagnostic_site, module::check_script_sig};
pub(crate) use node::{compiler, lambda::LambdaDef};
pub use scope::{DynScope, HandlerKind, Scope};
pub(crate) use scope::{ErrorHandler, PendingImport, PollerState};
pub use stack::{
    Control, CtlFlag, ParMode, PruneMode, StopCause, WORKER_STACK, with_control,
};
pub use stack::{
    eval_threads, set_activation_budget, set_eval_threads, set_stack_budget,
};
pub use traits::{
    Apply, ApplyView, Attribute, AttributeCheckFn, AttributeTargetFn, BindMode, BuiltIn,
    BuiltInCheckFn, BuiltInDecodeFn, BuiltInInitFn, BuiltInPerformFn, CustomBuiltinType,
    FastCall, FastFn, InitFn, IoSite, Native, Node, NodeView, TypedFastFn, Update,
};
pub use tval::{Tag, TagValue, TagView};

use anyhow::Result;
use expr::Expr;
use std::cell::Cell;

thread_local! {
    static TRACE: Cell<bool> = const { Cell::new(false) };
}

/// Turn compiler tracing ([`tdbg!`]) on or off on this thread.
pub fn set_trace(b: bool) {
    TRACE.set(b)
}

/// Run `f` with compiler tracing on this thread set to `enable`.
pub fn with_trace<F: FnOnce() -> Result<R>, R>(
    enable: bool,
    spec: &Expr,
    f: F,
) -> Result<R> {
    let restore = Restore::replace(&TRACE, enable);
    if !restore.prev() && enable {
        eprintln!("trace enabled at {}, spec: {}", spec.pos, spec);
    } else if restore.prev() && !enable {
        eprintln!("trace disabled at {}, spec: {}", spec.pos, spec);
    }
    let r = f();
    if let Err(e) = &r {
        eprintln!("traced at {} failed with {e:?}", spec.pos);
    }
    if restore.prev() && !enable {
        eprintln!("trace reenabled")
    }
    r
}

pub fn trace() -> bool {
    TRACE.get()
}

#[macro_export]
macro_rules! tdbg {
    ($e:expr) => {
        if $crate::trace() { dbg!($e) } else { $e }
    };
}

/// The log target of a running program's failures: an error nothing
/// handles, a hot operator's failure, a definition assertion a run-time
/// bind breaks. An embedder shows or routes them through its logger.
pub const FAILURE_TARGET: &str = "graphix::failure";

/// The log target of an error a `$` dropped: a warning that names the
/// site and the error. The author asked for the drop, and it is still
/// the cause when nothing happens, so the shell shows it by default.
pub const DROPPED_TARGET: &str = "graphix::dropped";

#[cfg(test)]
mod test;
