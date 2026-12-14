//! The image of what a scheme's cells keep ([`Known`]): a registration a
//! check by bounds made is restored with its schemes whole. Written
//! inside a cell's definition, so the cells these hold are references.

use super::{
    Asked, Known, Left, Use,
    select::{Arm, Pat, Template},
};
use crate::{
    Gc, GcSlice,
    expr::ModPath,
    image::{PREALLOC_CAP, decode_count, with_decode_depth},
    typ::{TVar, Type, tvar::Level},
};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, decode_varint, encode_varint};
use netidx_value::Value;
use smallvec::SmallVec;

const MAX_PAT_DECODE_DEPTH: u32 = 1024;

fn put_len(n: usize, buf: &mut impl BufMut) {
    encode_varint(n as u64, buf)
}

fn get_usize(buf: &mut impl Buf) -> Result<usize, PackError> {
    usize::try_from(decode_varint(buf)?).map_err(|_| PackError::InvalidFormat)
}

fn get_count(buf: &mut impl Buf) -> Result<usize, PackError> {
    decode_count(buf, 1)
}

fn put_all<T: Pack>(xs: &[T], buf: &mut impl BufMut) -> Result<(), PackError> {
    put_len(xs.len(), buf);
    xs.iter().try_for_each(|x| x.encode(buf))
}

fn get_all<T: Pack, A: smallvec::Array<Item = T>>(
    buf: &mut impl Buf,
) -> Result<SmallVec<A>, PackError> {
    let n = get_count(buf)?;
    let mut out = SmallVec::with_capacity(n.min(PREALLOC_CAP));
    for _ in 0..n {
        out.push(T::decode(buf)?);
    }
    Ok(out)
}

fn put_cell(v: &Option<TVar>, buf: &mut impl BufMut) -> Result<(), PackError> {
    match v {
        None => Ok(buf.put_u8(0)),
        Some(v) => {
            buf.put_u8(1);
            v.encode(buf)
        }
    }
}

fn get_cell(buf: &mut impl Buf) -> Result<Option<TVar>, PackError> {
    match u8::decode(buf)? {
        0 => Ok(None),
        1 => Ok(Some(TVar::decode(buf)?)),
        _ => Err(PackError::InvalidFormat),
    }
}

impl Pat {
    fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let all = |ps: &[Pat], buf: &mut _| -> Result<(), PackError> {
            put_len(ps.len(), buf);
            ps.iter().try_for_each(|p| p.image_encode(buf))
        };
        crate::stack::ensure_sufficient(|| match self {
            Pat::Any(v) => {
                buf.put_u8(0);
                put_cell(v, buf)
            }
            Pat::Test(t, p) => {
                buf.put_u8(1);
                t.encode(buf)?;
                p.image_encode(buf)
            }
            Pat::Lit(t, whole) => {
                buf.put_u8(2);
                t.encode(buf)?;
                whole.encode(buf)
            }
            Pat::Tuple(v, ps) => {
                buf.put_u8(3);
                put_cell(v, buf)?;
                all(ps, buf)
            }
            Pat::Variant(v, tag, ps) => {
                buf.put_u8(4);
                put_cell(v, buf)?;
                tag.encode(buf)?;
                all(ps, buf)
            }
            Pat::Struct(v, fields, exhaustive) => {
                buf.put_u8(5);
                put_cell(v, buf)?;
                put_len(fields.len(), buf);
                for (name, p) in fields.iter() {
                    name.encode(buf)?;
                    p.image_encode(buf)?
                }
                exhaustive.encode(buf)
            }
            Pat::Elems { all: v, list, elems, open } => {
                buf.put_u8(6);
                put_cell(v, buf)?;
                list.encode(buf)?;
                all(elems, buf)?;
                match open {
                    None => Ok(buf.put_u8(0)),
                    Some(run) => {
                        buf.put_u8(1);
                        put_cell(run, buf)
                    }
                }
            }
            Pat::Or(ps) => {
                buf.put_u8(7);
                all(ps, buf)
            }
            Pat::Abs(v, id, p) => {
                buf.put_u8(8);
                put_cell(v, buf)?;
                Type::Abstract { id: *id, params: GcSlice::from_iter([]) }.encode(buf)?;
                p.image_encode(buf)
            }
            Pat::Whole(v, p) => {
                buf.put_u8(9);
                v.encode(buf)?;
                p.image_encode(buf)
            }
            Pat::LitVal(t, v) => {
                buf.put_u8(10);
                t.encode(buf)?;
                v.encode(buf)
            }
            Pat::ElemsPrefix { all: v, list, elems, tail } => {
                buf.put_u8(11);
                put_cell(v, buf)?;
                list.encode(buf)?;
                all(elems, buf)?;
                put_cell(tail, buf)
            }
            Pat::ElemsSuffix { all: v, list, head, elems } => {
                buf.put_u8(12);
                put_cell(v, buf)?;
                list.encode(buf)?;
                put_cell(head, buf)?;
                all(elems, buf)
            }
        })
    }

    // XCR gemini for gemini: [bug/high] `Pat::image_decode` (called from `cell_decode`
    // via `Known::image_decode`) recurses through `stack::ensure_sufficient` with no
    // nesting depth cap, and `Pat` has no stack-guarded `Drop`. A ~601 KB crafted
    // registration image encoding 300,000 nested `Pat::Or` frames inside a single
    // `TVar` cell decodes to a 300,000-deep `Pat` tree and aborts `graphix-runtime`
    // with a native stack overflow (`SIGABRT`) as soon as it is dropped on rollback or
    // teardown. Add a nesting depth cap to `Pat::image_decode` (matching
    // `origin_decode` and `Expr::syntax_decode`), and bound
    // `ImageDecoder::defining.len()` in `decode_at` so distinct-ordinal `REF` chains in
    // other unguarded recursive decoders cannot overflow the stack on drop either.
    // probe: design/review-2026-12-12/repro/t-image-pat-stack-overflow.py (t-image-03)
    // 2026-12-13 gemini: Replaced derived Pack for StructurePattern with depth-capped,
    // prealloc-capped, non-empty-Or validating Pack + iterative Drop, and added
    // MAX_STRUCT_PATTERN_DEPTH + iterative Drop for StructPatternNode. Pin:
    // graphix-types
    // expr::pattern::tests::structure_pattern_drops_iteratively_and_rejects_corrupt_pack
    // and graphix-compiler
    // node::pattern::tests::struct_pattern_node_drops_iteratively_and_rejects_deep_decode.
    // 2026-12-13 gemini: Correction: fixed Pat::image_decode with
    // MAX_PAT_DECODE_DEPTH=1024 + with_decode_depth + get_count + iterative Drop for Pat
    // in graphix-types/src/typ/bounds/{image.rs,select.rs}. Pin: graphix-types
    // typ::bounds::image::test::deep_pat_drops_iteratively_and_rejects_decode_over_depth_limit.
    fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Self::image_decode_depth(buf, 0)
    }

    fn image_decode_depth(buf: &mut impl Buf, depth: u32) -> Result<Self, PackError> {
        if depth >= MAX_PAT_DECODE_DEPTH {
            return Err(PackError::InvalidFormat);
        }
        let next = depth + 1;
        let mut decode_body = || -> Result<Self, PackError> {
            let all = |buf: &mut _| -> Result<Vec<Pat>, PackError> {
                let n = get_count(buf)?;
                let mut out = Vec::with_capacity(n.min(PREALLOC_CAP));
                for _ in 0..n {
                    out.push(Pat::image_decode_depth(buf, next)?);
                }
                Ok(out)
            };
            Ok(match u8::decode(buf)? {
                0 => Pat::Any(get_cell(buf)?),
                1 => Pat::Test(
                    Type::decode(buf)?,
                    Box::new(Pat::image_decode_depth(buf, next)?),
                ),
                2 => Pat::Lit(Type::decode(buf)?, bool::decode(buf)?),
                3 => Pat::Tuple(get_cell(buf)?, all(buf)?),
                4 => Pat::Variant(get_cell(buf)?, ArcStr::decode(buf)?, all(buf)?),
                5 => {
                    let v = get_cell(buf)?;
                    let n = get_count(buf)?;
                    let mut fields = Vec::with_capacity(n.min(PREALLOC_CAP));
                    for _ in 0..n {
                        fields.push((
                            ArcStr::decode(buf)?,
                            Pat::image_decode_depth(buf, next)?,
                        ));
                    }
                    Pat::Struct(v, fields, bool::decode(buf)?)
                }
                6 => {
                    let (v, list, elems) =
                        (get_cell(buf)?, bool::decode(buf)?, all(buf)?);
                    let open = match u8::decode(buf)? {
                        0 => None,
                        1 => Some(get_cell(buf)?),
                        _ => return Err(PackError::InvalidFormat),
                    };
                    Pat::Elems { all: v, list, elems, open }
                }
                7 => Pat::Or(all(buf)?),
                8 => {
                    let v = get_cell(buf)?;
                    let Type::Abstract { id, .. } = Type::decode(buf)? else {
                        return Err(PackError::InvalidFormat);
                    };
                    Pat::Abs(v, id, Box::new(Pat::image_decode_depth(buf, next)?))
                }
                9 => Pat::Whole(
                    TVar::decode(buf)?,
                    Box::new(Pat::image_decode_depth(buf, next)?),
                ),
                10 => Pat::LitVal(Type::decode(buf)?, Value::decode(buf)?),
                11 => Pat::ElemsPrefix {
                    all: get_cell(buf)?,
                    list: bool::decode(buf)?,
                    elems: all(buf)?,
                    tail: get_cell(buf)?,
                },
                12 => Pat::ElemsSuffix {
                    all: get_cell(buf)?,
                    list: bool::decode(buf)?,
                    head: get_cell(buf)?,
                    elems: all(buf)?,
                },
                _ => return Err(PackError::InvalidFormat),
            })
        };
        with_decode_depth(|| {
            if depth & 31 == 0 {
                crate::stack::ensure_sufficient(decode_body)
            } else {
                decode_body()
            }
        })
    }
}

impl Template {
    fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let (arms, at, let_pattern) = self.parts();
        put_len(arms.len(), buf);
        for arm in arms.iter() {
            arm.pat.image_encode(buf)?;
            arm.guarded.encode(buf)?
        }
        at.encode(buf)?;
        let_pattern.encode(buf)
    }

    fn image_decode(buf: &mut impl Buf) -> Result<Gc<Self>, PackError> {
        let n = get_count(buf)?;
        let mut arms = Vec::with_capacity(n.min(PREALLOC_CAP));
        for _ in 0..n {
            arms.push(Arm { pat: Pat::image_decode(buf)?, guarded: bool::decode(buf)? });
        }
        let at = ArcStr::decode(buf)?;
        let let_pattern = Option::<ArcStr>::decode(buf)?;
        Ok(Gc::new(Self::of_parts(arms, at, let_pattern)))
    }
}

fn put_args(
    args: &[(Option<ArcStr>, Type)],
    buf: &mut impl BufMut,
) -> Result<(), PackError> {
    put_len(args.len(), buf);
    for (label, t) in args.iter() {
        label.encode(buf)?;
        t.encode(buf)?
    }
    Ok(())
}

fn get_args(
    buf: &mut impl Buf,
) -> Result<SmallVec<[(Option<ArcStr>, Type); 4]>, PackError> {
    let n = get_count(buf)?;
    let mut out = SmallVec::with_capacity(n.min(PREALLOC_CAP));
    for _ in 0..n {
        out.push((Pack::decode(buf)?, Type::decode(buf)?));
    }
    Ok(out)
}

impl Use {
    fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            Use::Field { field, out, write } => {
                buf.put_u8(0);
                field.encode(buf)?;
                out.encode(buf)?;
                write.encode(buf)
            }
            Use::Index { i, out, write, from } => {
                buf.put_u8(1);
                put_len(*i, buf);
                out.encode(buf)?;
                write.encode(buf)?;
                from.encode(buf)
            }
            Use::Element { out } => {
                buf.put_u8(2);
                out.encode(buf)
            }
            Use::Call { args, out, throws } => {
                buf.put_u8(3);
                put_args(args, buf)?;
                out.encode(buf)?;
                throws.encode(buf)
            }
            Use::With { fields, out } => {
                buf.put_u8(4);
                put_len(fields.len(), buf);
                for (name, t) in fields.iter() {
                    name.encode(buf)?;
                    t.encode(buf)?
                }
                out.encode(buf)
            }
            Use::Write { value } => {
                buf.put_u8(7);
                value.encode(buf)
            }
            Use::Defaults { method, name, labels, level } => {
                buf.put_u8(8);
                method.encode(buf)?;
                name.encode(buf)?;
                put_len(labels.len(), buf);
                for (label, t) in labels.iter() {
                    label.encode(buf)?;
                    t.encode(buf)?
                }
                level.encode(buf)
            }
            // a cell keeps a select as its template: the select itself is
            // its check's
            Use::Select(_) => Err(PackError::InvalidFormat),
            Use::Routed(_, of) => {
                buf.put_u8(5);
                of.image_encode(buf)
            }
            Use::Method {
                method,
                name,
                typings,
                receiver,
                at,
                args,
                out,
                throws,
                level,
            } => {
                buf.put_u8(6);
                method.encode(buf)?;
                name.encode(buf)?;
                put_all(typings, buf)?;
                put_len(*receiver, buf);
                put_len(*at, buf);
                put_args(args, buf)?;
                out.encode(buf)?;
                throws.encode(buf)?;
                level.encode(buf)
            }
        }
    }

    fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(match u8::decode(buf)? {
            0 => Use::Field {
                field: ArcStr::decode(buf)?,
                out: Type::decode(buf)?,
                write: bool::decode(buf)?,
            },
            1 => Use::Index {
                i: get_usize(buf)?,
                out: Type::decode(buf)?,
                write: bool::decode(buf)?,
                from: ModPath::decode(buf)?,
            },
            2 => Use::Element { out: Type::decode(buf)? },
            3 => Use::Call {
                args: get_args(buf)?,
                out: Type::decode(buf)?,
                throws: Type::decode(buf)?,
            },
            4 => {
                let n = get_count(buf)?;
                let mut fields = SmallVec::with_capacity(n.min(PREALLOC_CAP));
                for _ in 0..n {
                    fields.push((ArcStr::decode(buf)?, Type::decode(buf)?));
                }
                Use::With { fields, out: Type::decode(buf)? }
            }
            // the select a restored template names is made by the check
            // that copies its cell
            5 => Use::Routed(usize::MAX, Template::image_decode(buf)?),
            6 => {
                let method = crate::env::TraitMethodRef::decode(buf)?;
                let name = ArcStr::decode(buf)?;
                let typings: SmallVec<[Type; 4]> = get_all(buf)?;
                Use::Method {
                    method,
                    name,
                    typings: GcSlice::from_iter(typings),
                    receiver: get_usize(buf)?,
                    at: get_usize(buf)?,
                    args: get_args(buf)?,
                    out: Type::decode(buf)?,
                    throws: Type::decode(buf)?,
                    level: Level::decode(buf)?,
                }
            }
            7 => Use::Write { value: Type::decode(buf)? },
            8 => {
                let method = crate::env::TraitMethodRef::decode(buf)?;
                let name = ArcStr::decode(buf)?;
                let n = get_count(buf)?;
                let mut labels = SmallVec::with_capacity(n.min(PREALLOC_CAP));
                for _ in 0..n {
                    labels.push((ArcStr::decode(buf)?, Type::decode(buf)?));
                }
                Use::Defaults { method, name, labels, level: Level::decode(buf)? }
            }
            _ => return Err(PackError::InvalidFormat),
        })
    }
}

impl Left {
    fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        match self {
            Left::Held(pair) => {
                buf.put_u8(0);
                pair.0.encode(buf)?;
                pair.1.encode(buf)
            }
            Left::Single(v) => {
                buf.put_u8(1);
                v.encode(buf)
            }
            Left::Waiting(of, t) => {
                buf.put_u8(2);
                of.image_encode(buf)?;
                t.encode(buf)
            }
            Left::Compared(pair) => {
                buf.put_u8(3);
                pair.0.encode(buf)?;
                pair.1.encode(buf)?;
                pair.2.encode(buf)
            }
            Left::Asked(asked) => {
                buf.put_u8(4);
                asked.0.encode(buf)?;
                put_all(&asked.1, buf)?;
                asked.2.encode(buf)
            }
        }
    }

    fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Ok(match u8::decode(buf)? {
            0 => Left::Held(Gc::new((Type::decode(buf)?, Type::decode(buf)?))),
            1 => Left::Single(TVar::decode(buf)?),
            2 => Left::Waiting(Template::image_decode(buf)?, Type::decode(buf)?),
            3 => Left::Compared(Gc::new((
                Type::decode(buf)?,
                Type::decode(buf)?,
                bool::decode(buf)?,
            ))),
            4 => Left::Asked(Gc::new(Asked(
                Type::decode(buf)?,
                get_all(buf)?,
                ArcStr::decode(buf)?,
            ))),
            _ => return Err(PackError::InvalidFormat),
        })
    }
}

impl Known {
    /// What a restored cell needs of this: everything but its place in
    /// the list of the check that made it.
    pub(crate) fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let Known {
            feeders,
            sinks,
            from,
            from_addrs: _,
            quantified,
            demanded,
            made,
            copied,
            copied_formal,
            listed: _,
            uses,
            left,
        } = self;
        put_all(feeders, buf)?;
        put_all(sinks, buf)?;
        put_all(from, buf)?;
        quantified.encode(buf)?;
        demanded.encode(buf)?;
        made.encode(buf)?;
        copied.encode(buf)?;
        copied_formal.encode(buf)?;
        put_len(uses.len(), buf);
        for (u, met, _) in uses.iter() {
            u.image_encode(buf)?;
            met.encode(buf)?
        }
        put_len(left.len(), buf);
        left.iter().try_for_each(|l| l.image_encode(buf))
    }

    pub(crate) fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        let (feeders, sinks, from) = (get_all(buf)?, get_all(buf)?, get_all(buf)?);
        let (quantified, demanded, made, copied, copied_formal) = (
            bool::decode(buf)?,
            bool::decode(buf)?,
            bool::decode(buf)?,
            bool::decode(buf)?,
            bool::decode(buf)?,
        );
        let n_uses = get_count(buf)?;
        let mut uses = SmallVec::with_capacity(n_uses.min(PREALLOC_CAP));
        for _ in 0..n_uses {
            uses.push((Use::image_decode(buf)?, bool::decode(buf)?, None));
        }
        let n_left = get_count(buf)?;
        let mut left = SmallVec::with_capacity(n_left.min(PREALLOC_CAP));
        for _ in 0..n_left {
            left.push(Left::image_decode(buf)?);
        }
        Ok(Known {
            feeders,
            sinks,
            from,
            from_addrs: None,
            quantified,
            demanded,
            made,
            copied,
            copied_formal,
            listed: false,
            uses,
            left,
        })
    }
}

#[cfg(test)]
mod test {
    use super::*;
    use bytes::BytesMut;
    use netidx_value::Typ;

    #[test]
    fn pat_litval_and_directed_slices_round_trip() {
        let cell = TVar::default();
        let i64_ty = Type::Primitive(Typ::I64.into());
        let pats = [
            Pat::LitVal(i64_ty.clone(), Value::I64(42)),
            Pat::ElemsPrefix {
                all: Some(cell.clone()),
                list: true,
                elems: vec![Pat::LitVal(i64_ty.clone(), Value::I64(7))],
                tail: Some(cell.clone()),
            },
            Pat::ElemsSuffix {
                all: None,
                list: false,
                head: Some(cell),
                elems: vec![Pat::Any(None), Pat::LitVal(i64_ty, Value::I64(9))],
            },
        ];
        let mut buf = BytesMut::new();
        for pat in &pats {
            pat.image_encode(&mut buf).unwrap();
        }
        let mut cur = buf.freeze();
        assert!(matches!(
            Pat::image_decode(&mut cur).unwrap(),
            Pat::LitVal(_, Value::I64(42))
        ));
        assert!(matches!(
            Pat::image_decode(&mut cur).unwrap(),
            Pat::ElemsPrefix { all: Some(_), list: true, ref elems, tail: Some(_) }
                if elems.len() == 1
        ));
        assert!(matches!(
            Pat::image_decode(&mut cur).unwrap(),
            Pat::ElemsSuffix { all: None, list: false, head: Some(_), ref elems }
                if elems.len() == 2
        ));
        assert!(!cur.has_remaining());
    }

    #[test]
    fn deep_pat_drops_iteratively_and_rejects_decode_over_depth_limit() {
        // Iterative Drop handles deep nesting without stack overflow.
        let mut pat = Pat::Any(None);
        for _ in 0..5_000 {
            pat = Pat::Struct(None, vec![(arcstr::literal!("f"), pat)], true);
        }
        drop(pat);

        // Wire nesting past MAX_PAT_DECODE_DEPTH is rejected cleanly.
        let mut buf = BytesMut::new();
        for _ in 0..(MAX_PAT_DECODE_DEPTH + 4) {
            buf.put_u8(3); // Pat::Tuple
            buf.put_u8(0); // all: None
            encode_varint(1, &mut buf); // 1 elem
        }
        buf.put_u8(0); // Pat::Any
        buf.put_u8(0);
        let mut cur = buf.freeze();
        assert!(matches!(Pat::image_decode(&mut cur), Err(PackError::InvalidFormat)));
    }
}
