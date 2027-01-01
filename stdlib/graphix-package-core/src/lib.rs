#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
// what `#[builtin]` and the generated `sig` module name this crate by
extern crate self as graphix_package_core;

pub(crate) mod buffer;
mod cached;
mod format;
pub mod handler;
mod iter;
pub(crate) mod math;
pub mod memo;
mod ops;
pub(crate) mod opt;
mod print;
pub(crate) mod queuefn;
mod reaped;
mod stream;
pub mod testing;

#[cfg(test)]
mod test;

pub use cached::{
    CachedArgs, CachedArgsAsync, CachedVals, Calls, EvalCached, EvalCachedAsync,
    FireOnce, ImageState, Invocation, Reclaim, Resident, RtVar, bottom_of, fast_eval,
    fast_eval_typed, fast_get, seam_arg, seam_tick, seam_value,
};
pub use format::{
    CastTarget, ErrorText, Form, FrontFormat, Keys, ReadFormat, ReadInput, Shape,
    TypedRead, cast_target, castable, data_target, f32_as_written, read_back, shape,
    unnamed, write_data, write_marked_data,
};
pub use handler::{Handler, Held, Inbox, Release, Reply};
pub use iter::{
    Elements, Iter, IterQ, OrderChecked, elements, elements_array, sort_by_key, spread,
};
pub use memo::FastMemo;
pub use print::PrintSink;
pub use reaped::{
    ExitRequest, NetConfig, NetTimeouts, ProgramArgs, Reaped, TLS_HANDSHAKE_TIMEOUT,
    await_reaps,
};

pub(crate) use cached::write_through;

/// What this crate's macros name: a crate that calls them need not depend
/// on these itself.
#[doc(hidden)]
pub mod __m {
    pub use {bytes, graphix_compiler, netidx_core, netidx_value};
}

/// Implement `netidx_core::pack::Pack` as a non-serializable stub.
/// Use this for abstract wrapper types that should never be encoded/decoded.
#[macro_export]
macro_rules! impl_no_pack {
    ($t:ty) => {
        impl $crate::__m::netidx_core::pack::Pack for $t {
            fn encoded_len(&self) -> usize {
                0
            }

            fn encode(
                &self,
                _buf: &mut impl $crate::__m::bytes::BufMut,
            ) -> ::core::result::Result<(), $crate::__m::netidx_core::pack::PackError>
            {
                Err($crate::__m::netidx_core::pack::PackError::Application(0))
            }

            fn decode(
                _buf: &mut impl $crate::__m::bytes::Buf,
            ) -> ::core::result::Result<Self, $crate::__m::netidx_core::pack::PackError>
            {
                Err($crate::__m::netidx_core::pack::PackError::Application(0))
            }
        }
    };
}

/// Generates `PartialEq`, `Eq`, `PartialOrd`, `Ord`, `Hash`, `impl_no_pack!`,
/// and the `LazyLock<AbstractWrapper<T>>` static for an abstract value type
/// whose identity is the address its `inner` Arc points at (`@identity
/// T.field` names another field): equal only to itself, ordered and hashed
/// by that address, so its order holds within a run and not between runs.
#[macro_export]
macro_rules! impl_abstract_arc {
    ($name:ident, $wrapper_vis:vis static $wrapper:ident = $path:literal) => {
        $crate::impl_abstract_arc!(@identity $name);
        $crate::abstract_wrapper!($name, $wrapper_vis static $wrapper = $path);
    };
    (@identity $name:ident) => {
        $crate::impl_abstract_arc!(@identity $name.inner);
    };
    (@identity $name:ident . $field:ident) => {
        impl PartialEq for $name {
            fn eq(&self, other: &Self) -> bool {
                std::ptr::eq(&*self.$field, &*other.$field)
            }
        }
        impl Eq for $name {}
        impl PartialOrd for $name {
            fn partial_cmp(&self, other: &Self) -> ::core::option::Option<::std::cmp::Ordering> {
                Some(self.cmp(other))
            }
        }
        impl Ord for $name {
            fn cmp(&self, other: &Self) -> std::cmp::Ordering {
                (&raw const *self.$field).addr().cmp(&(&raw const *other.$field).addr())
            }
        }
        impl std::hash::Hash for $name {
            fn hash<H: std::hash::Hasher>(&self, state: &mut H) {
                (&raw const *self.$field).addr().hash(state)
            }
        }
        $crate::impl_no_pack!($name);
    };
}

/// The `LazyLock<AbstractWrapper<T>>` static for a Rust-backed abstract
/// type, registered under the UUID derived from its Graphix path
/// (`graphix_compiler::typ::abstract_uuid`), which is what makes a
/// runtime type test (`File as f`) exact; and what a builtin takes and
/// answers a value of the type by. A parameter `&T` reads the handle in
/// place and `T` a clone of it (so `T: Clone`: a handle holds an `Arc`),
/// both panicking on a value of another type, since the parameter's
/// Graphix type is then not the one `T` is registered as; `T` is a
/// `Value` by `into()`.
#[macro_export]
macro_rules! abstract_wrapper {
    ($name:ty, $wrapper_vis:vis static $wrapper:ident = $path:literal) => {
        $wrapper_vis static $wrapper: ::std::sync::LazyLock<
            $crate::__m::netidx_value::abstract_type::AbstractWrapper<$name>,
        > = ::std::sync::LazyLock::new(|| {
            $crate::__m::netidx_value::Abstract::register::<$name>(
                $crate::__m::graphix_compiler::typ::abstract_uuid($path),
            )
            .expect(concat!("failed to register ", $path))
        });

        impl<'a> $crate::__m::graphix_compiler::arg::Arg<'a, $crate::__m::graphix_compiler::arg::kind::Any>
            for &'a $name
        {
            const PARTIAL: bool = true;

            fn arg(v: &'a $crate::__m::netidx_value::Value) -> ::core::option::Option<Self> {
                $crate::__m::graphix_compiler::arg::held(v)
            }
        }

        impl $crate::__m::netidx_value::FromValue for $name {
            fn from_value(v: $crate::__m::netidx_value::Value) -> $crate::__m::graphix_compiler::arg::Cast<Self> {
                $crate::__m::graphix_compiler::arg::held_owned(&v)
            }
        }

        impl ::core::convert::From<$name> for $crate::__m::netidx_value::Value {
            fn from(t: $name) -> Self {
                $wrapper.wrap(t)
            }
        }
    };
}

/// A pure builtin whose eval is its fast fn: the unit evaluator `$ev`,
/// its `CachedArgs` alias `$alias`, its name and its fast fn.
#[macro_export]
macro_rules! fast_builtin {
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; cached; ordered($start:literal..$end:expr)) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc, None,
            $crate::CachedArgs<$crate::OrderChecked<$ev, $start, { $end }>>);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; cached) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc, None,
            $crate::CachedArgs<$ev>);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; ordered($start:literal..$end:expr)) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Plain($fc)),
            $crate::CachedArgs<$crate::OrderChecked<$ev, $start, { $end }>>);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; ordered($start:literal..$end:expr); check($check:path)) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Plain($fc)),
            $crate::CachedArgs<$crate::OrderChecked<$ev, $start, { $end }>>, $check);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path) => {
        $crate::fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Plain($fc)),
            $crate::CachedArgs<$ev>);
    };
    (@impl $(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path, $fast:expr, $wrapped:ty $(, $check:path)? $(; $built:expr)?) => {
        $(#[$meta])*
        #[allow(non_camel_case_types)]
        #[derive(Debug, Default)]
        $vis struct $ev;
        $crate::unit_image_state!($ev);

        impl
            $crate::EvalCached for $ev
        {
            const EFFECT: ::graphix_compiler::effects::Effect =
                ::graphix_compiler::effects::Effect::Stateless($fast);
            const NAME: &str = $name;
            const CAN_PARK: bool = true;
            $(const BUILT: Option<::graphix_compiler::arg::Built> = Some($built);)?

            fn eval(
                &mut self,
                ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                from: &$crate::CachedVals,
            ) -> Option<::netidx_value::Value> {
                $crate::fast_eval(ctx, $fc, from)
            }

            $(
                fn check(
                    env: &::graphix_compiler::env::Env,
                    args: &[::graphix_compiler::typ::Type],
                ) -> ::anyhow::Result<()> {
                    $check(env, args)
                }
            )?
        }

        #[allow(non_camel_case_types)]
        $vis type $alias = $wrapped;
    };
}

/// [`fast_builtin`] for a `FastCall::Typed` fn, directed by the call
/// site's resolved function type.
#[macro_export]
macro_rules! typed_fast_builtin {
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path; cached) => {
        $crate::typed_fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc, None);
    };
    ($(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path) => {
        $crate::typed_fast_builtin!(@impl $(#[$meta])* $vis $alias, $ev, $name, $fc,
            Some(::graphix_compiler::FastCall::Typed($fc)));
    };
    (@impl $(#[$meta:meta])* $vis:vis $alias:ident, $ev:ident, $name:literal, $fc:path, $fast:expr $(; $built:expr)?) => {
        $(#[$meta])*
        #[allow(non_camel_case_types)]
        #[derive(Debug, Default)]
        $vis struct $ev {
            resolved: Option<::graphix_compiler::typ::FnType>,
        }

        impl $crate::ImageState for $ev {
            fn image_encode(
                &self,
                buf: &mut ::graphix_compiler::image::ImageBuf,
            ) -> ::std::result::Result<(), ::netidx_core::pack::PackError> {
                ::netidx_core::pack::Pack::encode(&self.resolved, buf)
            }

            fn image_decode(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                Ok(Self { resolved: ::netidx_core::pack::Pack::decode(buf)? })
            }
        }

        impl
            $crate::EvalCached for $ev
        {
            const EFFECT: ::graphix_compiler::effects::Effect =
                ::graphix_compiler::effects::Effect::Stateless($fast);
            const NAME: &str = $name;
            const CAN_PARK: bool = true;
            $(const BUILT: Option<::graphix_compiler::arg::Built> = Some($built);)?

            fn init(
                _ctx: &mut ::graphix_compiler::CompileCtx,
                _typ: &::graphix_compiler::typ::FnType,
                resolved: Option<&::graphix_compiler::typ::FnType>,
                _scope: &::graphix_compiler::Scope,
                _from: &[::graphix_compiler::Node],
                _top_id: ::graphix_compiler::expr::ExprId,
            ) -> Self {
                Self { resolved: resolved.cloned() }
            }

            fn typecheck1(
                &mut self,
                _ctx: &mut ::graphix_compiler::CompileCtx,
                _from: &mut [::graphix_compiler::Node],
                resolved: &::graphix_compiler::typ::FnType,
            ) -> ::anyhow::Result<()> {
                self.resolved = Some(resolved.clone());
                Ok(())
            }

            fn eval(
                &mut self,
                ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                from: &$crate::CachedVals,
            ) -> Option<::netidx_value::Value> {
                $crate::fast_eval_typed(ctx, $fc, self.resolved.as_ref()?, from)
            }
        }

        #[allow(non_camel_case_types)]
        $vis type $alias = $crate::CachedArgs<$ev>;
    };
}

/// [`ImageState`] for a unit struct; the destructuring fails to
/// compile for a payload that has fields.
#[macro_export]
macro_rules! unit_image_state {
    ($($t:ident),* $(,)?) => {$(
        impl $crate::ImageState for $t {
            fn image_encode(
                &self,
                _buf: &mut ::graphix_compiler::image::ImageBuf,
            ) -> ::std::result::Result<(), ::netidx_core::pack::PackError> {
                let $t = self;
                Ok(())
            }

            fn image_decode(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                _buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                Ok($t)
            }
        }
    )*};
}

/// [`ImageState`] for a payload whose state is its `Pack` encoding
/// (`#[derive(netidx_derive::Pack)]` on a struct with fields).
#[macro_export]
macro_rules! pack_image_state {
    ($($t:ident),* $(,)?) => {$(
        impl $crate::ImageState for $t {
            fn image_encode(
                &self,
                buf: &mut ::graphix_compiler::image::ImageBuf,
            ) -> ::std::result::Result<(), ::netidx_core::pack::PackError> {
                ::netidx_core::pack::Pack::encode(self, buf)
            }

            fn image_decode(
                _ctx: &mut ::graphix_compiler::ExecCtx<'_>,
                buf: &mut &[u8],
            ) -> ::std::result::Result<Self, ::netidx_core::pack::PackError> {
                ::netidx_core::pack::Pack::decode(buf)
            }
        }
    )*};
}

graphix_derive::defpackage! {
    builtins => [
        ops::core_array_len,
        ops::core_list_len,
        ops::core_map_len,
        ops::core_list_cons,
        ops::core_list_to_array,
        ops::core_list_to_array_rev,
        ops::core_map_values,
        ops::core_is_err,
        ops::core_error,
        stream::FilterErr,
        stream::Once,
        stream::Take,
        stream::Skip,
        ops::All,
        ops::core_min,
        ops::core_max,
        ops::core_and,
        ops::core_or,
        ops::core_bit_and,
        ops::core_bit_or,
        ops::core_bit_xor,
        ops::core_bit_not,
        ops::core_shl,
        ops::core_shr,
        stream::Filter,
        stream::Queue,
        queuefn::QueueFn,
        stream::Hold,
        stream::Range,
        stream::Throttle,
        stream::Count,
        ops::core_mean,
        stream::Uniq,
        print::Dbg,
        print::Log,
        print::Print,
        print::Println,
        buffer::core_bytes_to_string,
        buffer::core_bytes_to_string_lossy,
        buffer::core_bytes_from_string,
        buffer::core_bytes_concat,
        buffer::core_bytes_to_array,
        buffer::core_bytes_from_array,
        buffer::core_bytes_len,
        buffer::core_buffer_encode,
        buffer::BufferDecode,
        math::core_math_sin,
        math::core_math_cos,
        math::core_math_tan,
        math::core_math_asin,
        math::core_math_acos,
        math::core_math_atan,
        math::core_math_atan2,
        math::core_math_sinh,
        math::core_math_cosh,
        math::core_math_tanh,
        math::core_math_asinh,
        math::core_math_acosh,
        math::core_math_atanh,
        math::core_math_exp,
        math::core_math_exp2,
        math::core_math_exp_m1,
        math::core_math_ln,
        math::core_math_ln_1p,
        math::core_math_log2,
        math::core_math_log10,
        math::core_math_log,
        math::core_math_pow,
        math::core_math_sqrt,
        math::core_math_cbrt,
        math::core_math_hypot,
        math::core_math_floor,
        math::core_math_ceil,
        math::core_math_round,
        math::core_math_trunc,
        math::core_math_fract,
        math::core_math_abs,
        math::core_math_signum,
        math::core_math_copysign,
        math::core_math_min,
        math::core_math_max,
        math::core_math_clamp,
        math::core_math_zero,
        math::core_math_one,
        math::core_math_is_nan,
        math::core_math_is_finite,
        math::core_math_is_infinite,
        math::core_math_to_degrees,
        math::core_math_to_radians,
        opt::core_opt_is_some,
        opt::core_opt_is_none,
        opt::core_opt_or_default,
        opt::core_opt_or,
        opt::core_opt_and,
        opt::core_opt_xor,
        opt::core_opt_ok_or,
        opt::core_opt_zip,
        opt::core_opt_unzip,
    ],
}
