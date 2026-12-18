//! Node graphs under an image. Every node kind that can be imaged
//! writes a [`NodeTag`] and its compile-time data through
//! `Update::image_encode`, owned by the node's own file; the tag
//! dispatches to that kind's `image_decode`, which rebuilds the node
//! with pristine state and replays the runtime registrations its
//! compile performed. A kind without a codec fails the write with
//! [`NOT_IMAGED`]; nothing is skipped.

use crate::{ExecCtx, Node, image::ImageBuf, node};
use bytes::{Buf, BufMut};
use netidx_core::pack::{PackError, encode_varint};

// XCR claude for claude: [test-gap/low] CLAUDE.md "Session images" says a node kind
// without an image codec fails the write and the shell runs cold, never a partial
// image. No test names `NOT_IMAGED`, and none found makes a write fail for a kind with
// no codec and checks that nothing is saved; the image tests check reads and
// `NOT_QUIESCENT`. A test that images a root holding a call whose apply has no codec
// (`ApplyView::Opaque`) and asserts the save is refused would pin the rule.
// (runtime-44)
// 2026-12-17 gemini: Pinned NOT_IMAGED write refusal (direct write_registration and
// runtime program_image save with cold fallback) using an ApplyView::Opaque builtin in
// lang::image::unimaged_opaque_apply_refuses_save_with_not_imaged.
/// `PackError::Application` payload: a node kind with no image codec.
pub const NOT_IMAGED: u64 = 1;

macro_rules! node_tags {
    ($($tag:ident),+ $(,)?) => {
        #[derive(Debug, Clone, Copy, PartialEq, Eq)]
        #[repr(u8)]
        pub(crate) enum NodeTag { $($tag),+ }

        impl NodeTag {
            fn from_u8(b: u8) -> Option<Self> {
                const ALL: &[NodeTag] = &[$(NodeTag::$tag),+];
                ALL.get(b as usize).copied()
            }
        }
    };
}

node_tags! {
    Bind, Lambda, Block, Module, Constant, TypeDef, Impl, Trait, Nop, Never,
    Struct, Ref, Add, Sub, Mul, Div, Mod, CheckedAdd, CheckedSub, CheckedMul,
    CheckedDiv, CheckedMod, Eq, Ne, Lt, Gt, Lte, Gte, And, Or, Not, Neg, Array,
    ListLit, Tuple, Variant, ExplicitParens, StringInterpolate, Connect,
    ConnectDeref, TypeCast, Any, Sample, ArrayRef, ArraySlice, StructWith,
    StructRef, Construct, TupleRef, ByRef, Deref, Map, MapRef, Catch, Qop,
    SeqGuard, CallSite, Select, Collection, Fused, SeqAbort, SeqMachine,
    SeqCapture, ForkControl, Prune,
}

pub(crate) fn put_tag(tag: NodeTag, buf: &mut ImageBuf) {
    buf.put_u8(tag as u8)
}

pub fn encode_nodes(nodes: &[Node], buf: &mut ImageBuf) -> Result<(), PackError> {
    encode_varint(nodes.len() as u64, buf);
    for n in nodes {
        n.image_encode(buf)?;
    }
    Ok(())
}

pub(crate) fn opt_node_encode(
    node: Option<&Node>,
    buf: &mut ImageBuf,
) -> Result<(), PackError> {
    match node {
        Some(n) => {
            buf.put_u8(1);
            n.image_encode(buf)
        }
        None => {
            buf.put_u8(0);
            Ok(())
        }
    }
}

pub(crate) fn opt_node_decode(
    ctx: &mut ExecCtx<'_>,
    buf: &mut &[u8],
) -> Result<Option<Node>, PackError> {
    if !buf.has_remaining() {
        return Err(PackError::BufferShort);
    }
    match buf.get_u8() {
        0 => Ok(None),
        1 => Ok(Some(decode_node(ctx, buf)?)),
        _ => Err(PackError::UnknownTag),
    }
}

pub fn decode_nodes(
    ctx: &mut ExecCtx<'_>,
    buf: &mut &[u8],
) -> Result<Vec<Node>, PackError> {
    // every node is one tag byte at least
    let n = crate::image::count_decode(buf)?;
    let mut out = Vec::with_capacity(crate::image::prealloc(n));
    for _ in 0..n {
        out.push(decode_node(ctx, buf)?);
    }
    Ok(out)
}

/// Decode one node: its tag, then its kind's codec. Recurses once per
/// node level, under the stack guard like every other node walk.
pub fn decode_node(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Node, PackError> {
    graphix_types::image::with_decode_depth(|| {
        crate::stack::ensure_sufficient(|| decode_tagged(ctx, buf))
    })
}

fn decode_tagged(ctx: &mut ExecCtx<'_>, buf: &mut &[u8]) -> Result<Node, PackError> {
    use node::{
        array::{Array, ArrayRef, ArraySlice, ListLit},
        bind::{Bind, ByRef, Deref, Ref},
        callsite::CallSite,
        data::{Construct, Struct, StructRef, StructWith, Tuple, TupleRef, Variant},
        error::{Catch, Qop, SeqAbort, SeqGuard},
        lambda::Lambda,
        map::{Map, MapRef},
        module::Module,
        op::{
            Add, And, CheckedAdd, CheckedDiv, CheckedMod, CheckedMul, CheckedSub, Div,
            Eq, Gt, Gte, Lt, Lte, Mod, Mul, Ne, Or, Sub, Unary, UnaryOp,
        },
        select::Select,
        traits::{Impl, Trait},
        {
            Any, Block, Connect, ConnectDeref, Constant, ExplicitParens, Never, Nop,
            Sample, StringInterpolate, TypeCast, TypeDef,
        },
    };
    if !buf.has_remaining() {
        return Err(PackError::BufferShort);
    }
    let tag = NodeTag::from_u8(buf.get_u8()).ok_or(PackError::UnknownTag)?;
    match tag {
        NodeTag::Bind => Bind::image_decode(ctx, buf),
        NodeTag::Lambda => Lambda::image_decode(ctx, buf),
        NodeTag::Block => Block::image_decode(ctx, buf),
        NodeTag::Module => Module::image_decode(ctx, buf),
        NodeTag::Constant => Constant::image_decode(ctx, buf),
        NodeTag::TypeDef => TypeDef::image_decode(ctx, buf),
        NodeTag::Impl => Impl::image_decode(ctx, buf),
        NodeTag::Trait => Trait::image_decode(ctx, buf),
        NodeTag::Nop => Nop::image_decode(ctx, buf),
        NodeTag::Never => Never::image_decode(ctx, buf),
        NodeTag::Struct => Struct::image_decode(ctx, buf),
        NodeTag::Ref => Ref::image_decode(ctx, buf),
        NodeTag::Add => Add::image_decode(ctx, buf),
        NodeTag::Sub => Sub::image_decode(ctx, buf),
        NodeTag::Mul => Mul::image_decode(ctx, buf),
        NodeTag::Div => Div::image_decode(ctx, buf),
        NodeTag::Mod => Mod::image_decode(ctx, buf),
        NodeTag::CheckedAdd => CheckedAdd::image_decode(ctx, buf),
        NodeTag::CheckedSub => CheckedSub::image_decode(ctx, buf),
        NodeTag::CheckedMul => CheckedMul::image_decode(ctx, buf),
        NodeTag::CheckedDiv => CheckedDiv::image_decode(ctx, buf),
        NodeTag::CheckedMod => CheckedMod::image_decode(ctx, buf),
        NodeTag::Eq => Eq::image_decode(ctx, buf),
        NodeTag::Ne => Ne::image_decode(ctx, buf),
        NodeTag::Lt => Lt::image_decode(ctx, buf),
        NodeTag::Gt => Gt::image_decode(ctx, buf),
        NodeTag::Lte => Lte::image_decode(ctx, buf),
        NodeTag::Gte => Gte::image_decode(ctx, buf),
        NodeTag::And => And::image_decode(ctx, buf),
        NodeTag::Or => Or::image_decode(ctx, buf),
        NodeTag::Not => Unary::image_decode(ctx, buf, UnaryOp::Not),
        NodeTag::Neg => Unary::image_decode(ctx, buf, UnaryOp::Neg),
        NodeTag::Array => Array::image_decode(ctx, buf),
        NodeTag::ListLit => ListLit::image_decode(ctx, buf),
        NodeTag::Tuple => Tuple::image_decode(ctx, buf),
        NodeTag::Variant => Variant::image_decode(ctx, buf),
        NodeTag::ExplicitParens => ExplicitParens::image_decode(ctx, buf),
        NodeTag::ForkControl => {
            crate::node::fork_control::ForkControl::image_decode(ctx, buf)
        }
        NodeTag::Prune => crate::node::prune::Prune::image_decode(ctx, buf),
        NodeTag::StringInterpolate => StringInterpolate::image_decode(ctx, buf),
        NodeTag::Connect => Connect::image_decode(ctx, buf),
        NodeTag::ConnectDeref => ConnectDeref::image_decode(ctx, buf),
        NodeTag::TypeCast => TypeCast::image_decode(ctx, buf),
        NodeTag::Any => Any::image_decode(ctx, buf),
        NodeTag::Sample => Sample::image_decode(ctx, buf),
        NodeTag::ArrayRef => ArrayRef::image_decode(ctx, buf),
        NodeTag::ArraySlice => ArraySlice::image_decode(ctx, buf),
        NodeTag::StructWith => StructWith::image_decode(ctx, buf),
        NodeTag::StructRef => StructRef::image_decode(ctx, buf),
        NodeTag::Construct => Construct::image_decode(ctx, buf),
        NodeTag::TupleRef => TupleRef::image_decode(ctx, buf),
        NodeTag::ByRef => ByRef::image_decode(ctx, buf),
        NodeTag::Deref => Deref::image_decode(ctx, buf),
        NodeTag::Map => Map::image_decode(ctx, buf),
        NodeTag::MapRef => MapRef::image_decode(ctx, buf),
        NodeTag::Catch => Catch::image_decode(ctx, buf),
        NodeTag::Qop => Qop::image_decode(ctx, buf),
        NodeTag::SeqGuard => SeqGuard::image_decode(ctx, buf),
        NodeTag::SeqMachine => {
            crate::node::seq_machine::SeqMachine::image_decode(ctx, buf)
        }
        NodeTag::SeqCapture => {
            crate::node::seq_machine::SeqCapture::image_decode(ctx, buf)
        }
        NodeTag::SeqAbort => SeqAbort::image_decode(ctx, buf),
        NodeTag::CallSite => CallSite::image_decode(ctx, buf),
        NodeTag::Select => Select::image_decode(ctx, buf),
        NodeTag::Collection => {
            node::collection::CollectionIntrinsic::image_decode(ctx, buf)
        }
        NodeTag::Fused => crate::fusion::FusedKernel::image_decode(ctx, buf),
    }
}
