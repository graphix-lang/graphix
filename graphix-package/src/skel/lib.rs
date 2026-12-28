use anyhow::Result;
use arcstr::ArcStr;
use graphix_compiler::{
    Apply, BuiltIn, CompileCtx, Effect, ExecCtx, Node, Scope, TagValue, TagView,
    expr::ExprId, image::ImageBuf, typ::FnType,
};
use graphix_derive::{builtin, defpackage};
use netidx_core::pack::PackError;
use netidx_value::Value;
use std::time::Duration;

// A builtin's signature is written once, in src/graphix/mod.gxi, and
// src/graphix/mod.gx binds it by name. The Rust side is an ordinary
// function named as the builtin is, whose parameters are the Graphix
// parameters BY NAME, in any order. The build reads the signature, so a
// parameter it lacks, one left out, or a Rust type that does not read its
// Graphix type is a compile error here.

// A pure function of its arguments. It may run whenever something near its
// call fires, in the interpreter or in native code: it must depend on
// nothing but its arguments.
#[builtin]
fn {{ident}}_repeat(sep: &str, s: &str, n: i64) -> ArcStr {
    let mut out = String::new();
    for i in 0..n.max(0) {
        if i > 0 {
            out.push_str(sep)
        }
        out.push_str(s)
    }
    out.into()
}

// The variadic arguments (`@args`) are the parameter `args`.
#[builtin]
fn {{ident}}_any_true(args: &[Value]) -> bool {
    args.iter().any(|v| matches!(v, Value::Bool(true)))
}

// A builtin that waits is an async function: it runs as a task, and its
// result is the call's value on the cycle it completes. Its arguments are
// owned, since the task keeps them.
#[builtin]
async fn {{ident}}_later(wait: Duration, v: Value) -> Value {
    tokio::time::sleep(wait).await;
    v
}

// Full control: a builtin that drives its argument nodes itself implements
// `BuiltIn` and `Apply`. It reads its arguments by name too, through the
// module the build generates for it.
#[derive(Debug, Default)]
struct Example {
    // The result slot `update` lends to the caller.
    out: TagValue,
}

impl BuiltIn for Example {
    const NAME: &str = crate::sig::{{ident}}_example::NAME;
    // What a builtin's output depends on (graphix_compiler::effects):
    // - `Stateless(fast)`: its arguments alone, in the cycle they arrive; a
    //   `FastCall` lets the JIT call it inside a fused kernel;
    // - `Sync`: the same cycle, but it keeps state across invocations, or
    //   depends on which arguments arrived;
    // - `Async`: it may answer later, on its own, or never;
    // - `Io(call)`: stateless, but it acts on the world at each fire of its
    //   trigger argument (a printer, `exit`).
    const EFFECT: Effect = Effect::Stateless(None);

    fn init<'a, 'b, 'c, 'd>(
        _ctx: &'a mut CompileCtx,
        _typ: &'a FnType,
        _resolved_typ: Option<&'d FnType>,
        _scope: &'b Scope,
        _from: &'c [Node],
        _top_id: ExprId,
    ) -> Result<Box<dyn Apply>> {
        Ok(Box::new(Example::default()))
    }

    // Restore what `image_encode` wrote; `from` is the argument list as
    // `init` saw it. The result slot is never imaged.
    fn image_decode(
        _ctx: &mut ExecCtx<'_>,
        _from: &[Node],
        _buf: &mut &[u8],
    ) -> Result<Box<dyn Apply>, PackError> {
        Ok(Box::new(Example::default()))
    }
}

impl Apply for Example {
    // The image is written before any cycle runs: encode exactly the state
    // `init` built (bind ids, generated nodes, configuration).
    fn image_encode(&self, _buf: &mut ImageBuf) -> Result<(), PackError> {
        Ok(())
    }

    fn update(
        &mut self,
        ctx: &mut ExecCtx<'_>,
        from: &mut [Node],
    ) -> &TagValue {
        let crate::sig::{{ident}}_example::Args { arg } =
            crate::sig::{{ident}}_example::args_mut(from);
        // Every awake arg produces every cycle; match the view exhaustively.
        // A stateless builtin computes from a stale arg too, unfired: the
        // result it holds may be none (an arm's first entry) or from before
        // a sleep the arg changed in.
        let is_err = |tv: &TagValue| {
            tv.with_value(|v| Value::Bool(matches!(v, Value::Error(_))))
        };
        match arg.update(ctx).view() {
            // the result is as new as what fired it: it keeps its tag
            TagView::Fired(tv) => self.out.set(TagValue::tagged(is_err(tv), tv.tag())),
            TagView::Stale(tv) => self.out.set(TagValue::stale(is_err(tv))),
            // A bottom input sets the result bottom: it never rides the
            // value from before.
            TagView::FreshBottom => self.out.set_bottom(true),
            TagView::StaleBottom => self.out.set_bottom(false),
        }
    }

    fn sleep(&mut self, _ctx: &mut ExecCtx<'_>) {}
}

// List each builtin: a `#[builtin]` function by its name, a hand-written
// one by its type.
defpackage! {
    builtins => [
        {{ident}}_repeat,
        {{ident}}_any_true,
        {{ident}}_later,
        Example,
    ]
}

// Each `run!` is four tests: the interpreter, native code, and each again
// with every fork point forked. The predicate pins the value exactly.
#[cfg(test)]
mod test {
    use graphix_package_core::run;
    use netidx_value::Value;

    run!(repeats, r#"{{ident}}::repeat(#sep: "-", "ab", 3)"#, |r| {
        matches!(r, Ok(Value::String(s)) if &**s == "ab-ab-ab")
    });
}
