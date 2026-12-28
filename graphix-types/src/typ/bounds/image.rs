//! Image encoding for select patterns and templates stored in [`SchemeGraph`].

use super::select::{Arm, Pat, Template};
use crate::{
    TypSlice,
    image::{PREALLOC_CAP, decode_count, with_decode_depth},
    typ::Type,
};
use arcstr::ArcStr;
use bytes::{Buf, BufMut};
use netidx_core::pack::{Pack, PackError, encode_varint};
use netidx_value::Value;

const MAX_PAT_DECODE_DEPTH: u32 = 1024;

fn put_len(n: usize, buf: &mut impl BufMut) {
    encode_varint(n as u64, buf)
}

fn get_count(buf: &mut impl Buf) -> Result<usize, PackError> {
    decode_count(buf, 1)
}

fn put_cell<V: Pack>(v: &Option<V>, buf: &mut impl BufMut) -> Result<(), PackError> {
    match v {
        None => Ok(buf.put_u8(0)),
        Some(v) => {
            buf.put_u8(1);
            v.encode(buf)
        }
    }
}

fn get_cell<V: Pack>(buf: &mut impl Buf) -> Result<Option<V>, PackError> {
    match u8::decode(buf)? {
        0 => Ok(None),
        1 => Ok(Some(V::decode(buf)?)),
        _ => Err(PackError::InvalidFormat),
    }
}

impl<V: Pack> Pat<V> {
    fn image_encode(&self, buf: &mut impl BufMut) -> Result<(), PackError> {
        let all = |ps: &[Pat<V>], buf: &mut _| -> Result<(), PackError> {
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
                Type::Abstract { id: *id, params: TypSlice::from_iter([]) }
                    .encode(buf)?;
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
            Pat::Bool(v, b) => {
                buf.put_u8(13);
                put_cell(v, buf)?;
                b.encode(buf)
            }
        })
    }

    fn image_decode(buf: &mut impl Buf) -> Result<Self, PackError> {
        Self::image_decode_depth(buf, 0)
    }

    fn image_decode_depth(buf: &mut impl Buf, depth: u32) -> Result<Self, PackError> {
        if depth >= MAX_PAT_DECODE_DEPTH {
            return Err(PackError::InvalidFormat);
        }
        let next = depth + 1;
        let mut decode_body = || -> Result<Self, PackError> {
            let all = |buf: &mut _| -> Result<Vec<Pat<V>>, PackError> {
                let n = get_count(buf)?;
                let mut out = Vec::with_capacity(n.min(PREALLOC_CAP));
                for _ in 0..n {
                    out.push(Pat::<V>::image_decode_depth(buf, next)?);
                }
                Ok(out)
            };
            Ok(match u8::decode(buf)? {
                0 => Pat::Any(get_cell(buf)?),
                1 => Pat::Test(
                    Type::decode(buf)?,
                    Box::new(Pat::<V>::image_decode_depth(buf, next)?),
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
                            Pat::<V>::image_decode_depth(buf, next)?,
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
                    Pat::Abs(v, id, Box::new(Pat::<V>::image_decode_depth(buf, next)?))
                }
                9 => Pat::Whole(
                    V::decode(buf)?,
                    Box::new(Pat::<V>::image_decode_depth(buf, next)?),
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
                13 => Pat::Bool(get_cell(buf)?, bool::decode(buf)?),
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

impl<V: Pack> Template<V> {
    pub(in crate::typ) fn image_encode(
        &self,
        buf: &mut impl BufMut,
    ) -> Result<(), PackError> {
        let (arms, at, let_pattern) = self.parts();
        put_len(arms.len(), buf);
        for arm in arms.iter() {
            arm.pat.image_encode(buf)?;
            arm.guarded.encode(buf)?
        }
        at.encode(buf)?;
        let_pattern.encode(buf)
    }

    pub(in crate::typ) fn image_decode_raw(
        buf: &mut impl Buf,
    ) -> Result<Self, PackError> {
        let n = get_count(buf)?;
        let mut arms = Vec::with_capacity(n.min(PREALLOC_CAP));
        for _ in 0..n {
            arms.push(Arm {
                pat: Pat::<V>::image_decode(buf)?,
                guarded: bool::decode(buf)?,
            });
        }
        let at = ArcStr::decode(buf)?;
        let let_pattern = Option::<(ArcStr, bool)>::decode(buf)?;
        Ok(Self::of_parts(arms, at, let_pattern))
    }
}

#[cfg(test)]
#[path = "image_test.rs"]
mod test;
