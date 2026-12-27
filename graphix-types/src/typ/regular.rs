//! A canonical key for types read as regular trees: every resolved
//! reference expanded, recursion included, so two types equal under
//! equi-recursive containment (`type R = [i64, Array<R>]` and `type S =
//! [i64, Array<R>]`) have one key, whatever form each was written in.

use crate::typ::{DefSlice, FnArgKind, FnArgType, PinnedNodeMap, Type, TypeDefId};
use ahash::AHashMap;
use compact_str::format_compact;
use netidx_core::pack::encode_varint;
use poolshark::local::LPooled;
use smallvec::SmallVec;
use triomphe::Arc;

/// A node of the expanded graph. `Forward` stands for a reference while
/// its expansion is built; the graph is read through it once built.
enum Node {
    Leaf(LPooled<Vec<u8>>),
    Ordered(LPooled<Vec<u8>>, SmallVec<[usize; 4]>),
    /// A union's members other than its primitives, in no order.
    Union(SmallVec<[usize; 4]>),
    Forward(Option<usize>),
}

struct Graph {
    nodes: LPooled<Vec<Node>>,
    /// Each reference by its definition and its arguments.
    refs: LPooled<AHashMap<(TypeDefId, DefSlice), usize>>,
    /// Memoized graph node ids for shared composite nodes and `TVar` cells.
    nodes_memo: PinnedNodeMap<usize>,
}

impl Graph {
    fn new() -> Self {
        Self {
            nodes: LPooled::take(),
            refs: LPooled::take(),
            nodes_memo: PinnedNodeMap::new(),
        }
    }
}

fn label(tag: u8, rest: &[u8]) -> LPooled<Vec<u8>> {
    let mut l: LPooled<Vec<u8>> = LPooled::take();
    l.push(tag);
    l.extend_from_slice(rest);
    l
}

impl Graph {
    fn push(&mut self, n: Node) -> usize {
        self.nodes.push(n);
        self.nodes.len() - 1
    }

    fn leaf(&mut self, tag: u8, rest: &[u8]) -> usize {
        self.push(Node::Leaf(label(tag, rest)))
    }

    fn ordered(&mut self, tag: u8, rest: &[u8], kids: &[Type]) -> usize {
        let kids = kids.iter().map(|k| self.node(k)).collect();
        self.push(Node::Ordered(label(tag, rest), kids))
    }

    /// The expansion of a resolved reference, else `None`.
    fn expand(t: &Type) -> Option<(TypeDefId, Type)> {
        let Type::Ref(tr) = t else { return None };
        Some((tr.def_key()?, tr.expand_cell()?))
    }

    fn node(&mut self, t: &Type) -> usize {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if let Some(&id) = self.nodes_memo.get_id(addr) {
                    return id;
                }
                let id = self.push(Node::Forward(None));
                self.nodes_memo.insert_id(addr, id);
                let target = match tv.binding() {
                    Some(b) => self.node(&b),
                    None => self.leaf(b'v', &[]),
                };
                self.nodes[id] = Node::Forward(Some(target));
                id
            }
            Type::App(c, a) if let Some(filled) = Type::app_filled(c, a) => {
                self.node(&filled)
            }
            Type::Ref(tr) => match Self::expand(t) {
                None => {
                    if let Some(&id) = self.nodes_memo.get_part(t) {
                        return id;
                    }
                    let name = format_compact!("{}", tr.name);
                    let id = self.ordered(b'r', name.as_bytes(), &tr.params);
                    self.nodes_memo.insert_part(t, id);
                    id
                }
                Some((def, body)) => {
                    let key = (def, DefSlice::from_filled(tr.params.clone()));
                    if let Some(id) = self.refs.get(&key) {
                        return *id;
                    }
                    let id = self.push(Node::Forward(None));
                    self.refs.insert(key, id);
                    let body = self.node(&body);
                    self.nodes[id] = Node::Forward(Some(body));
                    id
                }
            },
            t => {
                if let Some(&id) = self.nodes_memo.get_part(t) {
                    return id;
                }
                let id = match t {
                    Type::Set(_) | Type::Primitive(_) | Type::Bottom => {
                        let mut prims = enumflags2::BitFlags::empty();
                        let mut members: SmallVec<[usize; 4]> = SmallVec::new();
                        if self.members(t, &mut prims, &mut members, &mut SmallVec::new())
                        {
                            self.leaf(b'a', &[])
                        } else {
                            if !prims.is_empty() {
                                let p = self.leaf(b'p', &prims.bits().to_le_bytes());
                                members.push(p);
                            }
                            match &members[..] {
                                [] => self.leaf(b'_', &[]),
                                [m] => *m,
                                // CR claude for claude: [bug/high] The members are kept
                                // as they come, but `Type::merge` has already merged a
                                // union written with inline structs, tuples or variants
                                // that differ in one field, and it does not merge the
                                // same union written with named members. So `Box<[P,
                                // Q]>` and `Box<[{a: f64, b: bool}, {a: bool, b:
                                // bool}]>` get different keys, although the check
                                // assigns each to the other and a type test takes one
                                // for the other. In both engines two values declared
                                // `Box<[P, Q]>` with one payload can compare unequal,
                                // and a map keyed by one does not find the other. An
                                // inferred type against an annotation with named
                                // members is enough: `let x = Box(v)` against `let y:
                                // Box<[Click, Key]> = Box(v)`, where `Click` is ``
                                // `Ev(i64) `` and `Key` is `` `Ev(string) ``. Merging
                                // the expanded members here by the same rule fixes
                                // these cases but is not a canonical form, since merges
                                // are not confluent (normalize.rs,
                                // `flatten_set_tracked`): `[{a: i64, b: [i64, string]},
                                // {a: string, b: i64}]` and `[{a: [i64, string], b:
                                // i64}, {a: i64, b: string}]` are also assignable each
                                // way and also compare unequal today. The key needs one
                                // form for every spelling the check holds equal, chosen
                                // by what the fields mean and not how they are spelled,
                                // and it must end on a recursive union. Pin named
                                // against written, inferred against named, and the two
                                // merges above. probe:
                                // design/review-2026-12-26/repro/t-typ-mod-regular-key-unmerged-union.gx
                                // If the parameters leave the key (D93 in
                                // cr-discuss.md), this is fixed with it. (t-typ-mod-02)
                                _ => self.push(Node::Union(members)),
                            }
                        }
                    }
                    Type::Any => self.leaf(b'a', &[]),
                    Type::Hole => self.leaf(b'h', &[]),
                    Type::Error(t) => self.ordered(b'e', &[], std::slice::from_ref(&**t)),
                    Type::Array(t) => self.ordered(b'A', &[], std::slice::from_ref(&**t)),
                    Type::List(t) => self.ordered(b'L', &[], std::slice::from_ref(&**t)),
                    Type::ByRef(m, t) => {
                        let m = format_compact!("{m:?}");
                        self.ordered(b'&', m.as_bytes(), std::slice::from_ref(&**t))
                    }
                    Type::Tuple(ts) => self.ordered(b't', &[], ts),
                    Type::Struct(fs) => {
                        let mut names: LPooled<Vec<u8>> = LPooled::take();
                        for (n, _, _) in fs.iter() {
                            encode_varint(n.len() as u64, &mut *names);
                            names.extend_from_slice(n.as_bytes());
                        }
                        let kids: LPooled<Vec<Type>> =
                            fs.iter().map(|(_, t, _)| t.clone()).collect();
                        self.ordered(b's', &names, &kids)
                    }
                    Type::Variant(tag, ts, _) => self.ordered(b'V', tag.as_bytes(), ts),
                    Type::Map(m) => {
                        self.ordered(b'm', &[], &[m.key.clone(), m.value.clone()])
                    }
                    Type::Abstract { id, params } => {
                        let id = format_compact!("{id:?}");
                        self.ordered(b'b', id.as_bytes(), params)
                    }
                    Type::Fn(ft) => {
                        let mut meta: LPooled<Vec<u8>> = LPooled::take();
                        let mut kids: LPooled<Vec<Type>> = LPooled::take();
                        let split = ft.first_positional();
                        let mut labeled: SmallVec<[&FnArgType; 4]> =
                            ft.args[..split].iter().collect();
                        labeled.sort_by(|a, b| a.label().cmp(&b.label()));
                        encode_varint(labeled.len() as u64, &mut *meta);
                        for a in labeled {
                            let FnArgKind::Labeled { name, default } = &a.kind else {
                                unreachable!()
                            };
                            encode_varint(name.len() as u64, &mut *meta);
                            meta.extend_from_slice(name.as_bytes());
                            kids.push(a.typ.clone());
                            match default {
                                None => meta.push(0),
                                Some(d) => {
                                    meta.push(1);
                                    kids.push(d.of(&a.typ).clone());
                                }
                            }
                        }
                        let pos = &ft.args[split..];
                        encode_varint(pos.len() as u64, &mut *meta);
                        for a in pos {
                            kids.push(a.typ.clone());
                        }
                        meta.push(ft.vargs.is_some() as u8);
                        if let Some(v) = &ft.vargs {
                            kids.push(v.clone());
                        }
                        kids.push(ft.rtype.clone());
                        kids.push(ft.throws.clone());
                        self.ordered(b'F', &meta, &kids)
                    }
                    // an application and a bound are compared as they print
                    Type::App(..) | Type::Bound(_) => {
                        let s = format_compact!("{t}");
                        self.leaf(b'f', s.as_bytes())
                    }
                    Type::Param(name) => self.leaf(b'\'', name.as_bytes()),
                    Type::Rigid(r) => {
                        let s = format_compact!("R{:?}", r.id());
                        self.leaf(b'R', s.as_bytes())
                    }
                    Type::Scheme(sr) => {
                        let s = format_compact!("S{:?}", sr.id());
                        self.leaf(b'S', s.as_bytes())
                    }
                    Type::Local(slot) => self.leaf(b'L', &slot.to_le_bytes()),
                    Type::Settled(s) => return self.node(&s.typ),
                    Type::TVar(_) | Type::Ref(_) => unreachable!(),
                };
                self.nodes_memo.insert_part(t, id);
                id
            }
        })
    }

    /// A union's members, nested unions flattened through bindings and
    /// references (a typedef is contractive, so a union never reaches
    /// itself without a constructor between), its primitives merged.
    fn members(
        &mut self,
        t: &Type,
        prims: &mut enumflags2::BitFlags<crate::typ::Typ>,
        out: &mut SmallVec<[usize; 4]>,
        active: &mut SmallVec<[TypeDefId; 4]>,
    ) -> bool {
        crate::stack::ensure_sufficient(|| match t {
            Type::Any => true,
            Type::Bottom => false,
            Type::Primitive(p) => {
                *prims |= *p;
                false
            }
            Type::Set(ts) => ts.iter().any(|m| self.members(m, prims, out, active)),
            Type::TVar(tv) => match tv.binding() {
                Some(b) => self.members(&b, prims, out, active),
                None => {
                    out.push(self.node(t));
                    false
                }
            },
            Type::App(c, a) if let Some(filled) = Type::app_filled(c, a) => {
                self.members(&filled, prims, out, active)
            }
            Type::Ref(_) => match Self::expand(t) {
                Some((def, body))
                    // CR claude for claude: [bug/medium] This guard compares the
                    // definition alone, so an alias applied to another application of
                    // itself is not flattened. `Opt<Opt<Opt<i64>>>`, or `Opt<Opt<i64>>`
                    // inside a union, keeps a nested union, and its key differs from
                    // the key of `[i64, null]`, though the check holds the two types
                    // equal. `GxAbstract`'s `Eq`, `Ord` and `Hash` start from this key,
                    // so in both engines two values of one abstract type compare
                    // unequal and a map keyed by one does not find the other. A typedef
                    // is contractive, so a union never reaches itself without a
                    // constructor between and the walk ends without a guard: drop
                    // `active`, or key it by definition and arguments as `refs` is.
                    // probe:
                    // design/review-2026-12-26/repro/t-typ-mod-regular-key-nested-alias.gx
                    // If the parameters leave the key (D93 in cr-discuss.md), this is
                    // fixed with it. (t-typ-mod-01)
                    if !active.contains(&def)
                        && matches!(
                            body,
                            Type::Ref(_)
                                | Type::Set(_)
                                | Type::Primitive(_)
                                | Type::Bottom
                                | Type::Any
                                | Type::TVar(_)
                                | Type::App(..)
                        ) =>
                {
                    active.push(def);
                    let is_any = self.members(&body, prims, out, active);
                    active.pop();
                    is_any
                }
                _ => {
                    out.push(self.node(t));
                    false
                }
            },
            t => {
                out.push(self.node(t));
                false
            }
        })
    }

    /// The node `n` stands for once every forward is followed.
    fn target(&self, mut n: usize) -> usize {
        while let Node::Forward(Some(t)) = self.nodes[n] {
            n = t
        }
        n
    }

    fn kids_of(&self, i: usize) -> (&[u8], bool, SmallVec<[usize; 4]>) {
        match &self.nodes[i] {
            Node::Leaf(l) => (&l[..], false, SmallVec::new()),
            Node::Ordered(l, ks) => {
                (&l[..], false, ks.iter().map(|k| self.target(*k)).collect())
            }
            Node::Union(ks) => (&[], true, ks.iter().map(|k| self.target(*k)).collect()),
            Node::Forward(_) => (&[], false, SmallVec::new()),
        }
    }
}

/// One node's signature in a refinement round: its label and its
/// children's ranks, a union's sorted and deduplicated.
#[derive(PartialEq, Eq, PartialOrd, Ord, Clone)]
struct Sig<'a> {
    label: &'a [u8],
    union: bool,
    kids: SmallVec<[usize; 4]>,
}

/// The key of `roots` read as regular trees: equal exactly when each
/// root is the same regular tree as its counterpart.
// CR claude for eric: [bug/medium] This key and the check disagree on when two abstract
// parameters are one type. The check takes them as equal when each holds the other, so
// `(i64, [Array<i64>, null])` and `Sum = [(i64, Array<i64>), (i64, null)]` are one
// parameter. The key compares trees and gives the two different keys, so two values of
// one declared type `Box<Sum>` with equal payloads compare unequal and one misses as a
// map key for the other, while a select's type test, which follows the check, says both
// are `Box<Sum>`. No second written `Box` type is needed: with `type Box<'a> =
// Abstract<'a>`, `let g: Box<Sum> = Box(p); let h: Box<Sum> = Box(q)` over equal p and
// q of the two forms gives `g == h` false, since each value keeps the form its payload
// settled the parameter to. A variant with one slot does the same. One rule has to
// serve both. If the check judges an abstract's parameters by this tree equality, a
// cell bounded by both forms must also settle to the one asked for, not to the
// payload's. If the key is made canonical, merging products that differ in one slot is
// not enough: [(`A, [`C, `D]), (`B, `C)] and [([`A, `B], `C), (`A, `D)] are one type to
// the check and neither merges. probe:
// design/review-2026-12-26/repro/x-rerun-1-abstract-param-union-of-products.gx The
// choice is D93 in cr-discuss.md. (x-rerun-1-02)
pub(crate) fn key(roots: &[Type]) -> Arc<[u8]> {
    let mut g = Graph::new();
    let roots: SmallVec<[usize; 4]> = roots.iter().map(|t| g.node(t)).collect();
    let n = g.nodes.len();
    // ranks by sorted signature, so they depend on the trees alone, never
    // on the order the graph was built in
    let mut live: LPooled<Vec<usize>> = LPooled::take();
    let mut rank: LPooled<Vec<usize>> = LPooled::take();
    loop {
        live.clear();
        live.extend((0..n).filter(|i| !matches!(g.nodes[*i], Node::Forward(_))));
        rank.clear();
        rank.resize(n, 0);
        let mut classes = 0;
        loop {
            let sigs: LPooled<Vec<(usize, Sig)>> = live
                .iter()
                .map(|i| {
                    let (label, union, ks) = g.kids_of(*i);
                    let mut kids: SmallVec<[usize; 4]> =
                        ks.iter().map(|k| rank[*k]).collect();
                    if union {
                        kids.sort_unstable();
                        kids.dedup();
                    }
                    (*i, Sig { label, union, kids })
                })
                .collect();
            let mut distinct: LPooled<Vec<&Sig>> = sigs.iter().map(|(_, s)| s).collect();
            distinct.sort();
            distinct.dedup();
            let next: LPooled<Vec<usize>> = sigs
                .iter()
                .map(|(_, s)| distinct.binary_search(&s).expect("present"))
                .collect();
            let count = distinct.len();
            drop(distinct);
            for ((i, _), r) in sigs.iter().zip(next.iter()) {
                rank[*i] = *r
            }
            if count == classes {
                break;
            }
            classes = count;
        }
        let mut collapsed = false;
        for &i in live.iter() {
            let single = match &g.nodes[i] {
                Node::Union(ks) if !ks.is_empty() => {
                    let first = g.target(ks[0]);
                    let r = rank[first];
                    (first != i && ks[1..].iter().all(|k| rank[g.target(*k)] == r))
                        .then_some(first)
                }
                _ => None,
            };
            if let Some(target) = single {
                g.nodes[i] = Node::Forward(Some(target));
                collapsed = true;
            }
        }
        if !collapsed {
            break;
        }
    }
    // a representative per class, and the class's children by rank
    let mut rep: LPooled<AHashMap<usize, usize>> = LPooled::take();
    for i in live.iter() {
        rep.entry(rank[*i]).or_insert(*i);
    }
    let mut out: LPooled<Vec<u8>> = LPooled::take();
    let mut seen: LPooled<AHashMap<usize, u64>> = LPooled::take();
    let mut stack: LPooled<Vec<usize>> = LPooled::take();
    for r in roots.iter() {
        stack.push(rank[g.target(*r)]);
        while let Some(c) = stack.pop() {
            if let Some(k) = seen.get(&c) {
                out.push(0);
                encode_varint(*k, &mut *out);
                continue;
            }
            let visit = seen.len() as u64;
            seen.insert(c, visit);
            let (label, union, ks) = g.kids_of(rep[&c]);
            let mut kids: SmallVec<[usize; 4]> = ks.iter().map(|k| rank[*k]).collect();
            if union {
                kids.sort_unstable();
                kids.dedup();
            }
            out.push(if union { 2 } else { 1 });
            encode_varint(label.len() as u64, &mut *out);
            out.extend_from_slice(label);
            encode_varint(kids.len() as u64, &mut *out);
            stack.extend(kids.iter().rev());
        }
    }
    Arc::from_iter(out.drain(..))
}

#[cfg(test)]
#[path = "regular_test.rs"]
mod test;
