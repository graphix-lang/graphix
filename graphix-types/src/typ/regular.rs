//! A canonical key for types read as regular trees: every resolved
//! reference expanded, recursion included, so two types equal under
//! equi-recursive containment (`type R = [i64, Array<R>]` and `type S =
//! [i64, Array<R>]`) have one key, whatever form each was written in.

use crate::typ::{DefSlice, DefaultType, FnArgKind, FnArgType, Type, TypeDefId};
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
    nodes_memo: LPooled<AHashMap<usize, usize>>,
    /// Expanded bodies kept alive for the walk so node addresses stay unique.
    keep: LPooled<Vec<Type>>,
}

impl Graph {
    fn new() -> Self {
        Self {
            nodes: LPooled::take(),
            refs: LPooled::take(),
            nodes_memo: LPooled::take(),
            keep: LPooled::take(),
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

    // XCR gemini for gemini: [bug/high] `regular::Graph::node` memoizes only expanded
    // `Type::Ref` applications in `self.refs`, never shared composite nodes (`Tuple`,
    // `Struct`, `Variant`, `Array`, `List`, `Map`, `Fn`, `Set`, `Abstract`) or `TVar`
    // cells, so constructing a parametric `Abstract` value (`Construct::update` ->
    // `abstract_value::params_key_for` -> `regular::key`) over a shared depth-n tuple
    // DAG unrolls into O(2^n) nodes and OOM-aborts at runtime. `Type::frozen` in
    // `typ/settle.rs` has the same gap on resolved composite DAGs because it caches
    // only `TVar` addresses and neither short-circuits on `tvar_free` nor memoizes
    // composite nodes. Memoize composite nodes by `Type::part_key`/`node_addr` and
    // `TVar` cells by address in `regular::Graph::node`, and add `tvar_free`
    // short-circuiting plus composite memoization in `Type::frozen`. probe:
    // design/review-2026-12-12/repro/t-settle-regular-key-dag-oom.gx (t-settle-05)
    // 2026-12-13 gemini: Added DAG memoization to regular::Graph and Type::frozen;
    // pinned in
    // typ::tests::readoff_and_fntyp_and_regular_key_scale_linearly_on_shared_dags
    fn node(&mut self, t: &Type) -> usize {
        crate::stack::ensure_sufficient(|| match t {
            Type::TVar(tv) => {
                let addr = tv.cell_addr();
                if let Some(&id) = self.nodes_memo.get(&addr) {
                    return id;
                }
                let id = self.push(Node::Forward(None));
                self.nodes_memo.insert(addr, id);
                let target = match tv.binding() {
                    Some(b) => {
                        self.keep.push(b.clone());
                        self.node(&b)
                    }
                    None => self.leaf(b'v', &[]),
                };
                self.nodes[id] = Node::Forward(Some(target));
                id
            }
            Type::App(c, a) if let Some(filled) = Type::app_filled(c, a) => {
                self.keep.push(filled.clone());
                self.node(&filled)
            }
            Type::Ref(tr) => match Self::expand(t) {
                None => {
                    let key = super::node_addr(t);
                    if let Some(k) = key
                        && let Some(&id) = self.nodes_memo.get(&k)
                    {
                        return id;
                    }
                    let name = format_compact!("{}", tr.name);
                    let id = self.ordered(b'r', name.as_bytes(), &tr.params);
                    if let Some(k) = key {
                        self.nodes_memo.insert(k, id);
                    }
                    id
                }
                Some((def, body)) => {
                    let key = (def, DefSlice::from_filled(tr.params.clone()));
                    if let Some(id) = self.refs.get(&key) {
                        return *id;
                    }
                    let id = self.push(Node::Forward(None));
                    self.refs.insert(key, id);
                    self.keep.push(body.clone());
                    let body = self.node(&body);
                    self.nodes[id] = Node::Forward(Some(body));
                    id
                }
            },
            t => {
                let memo_key = match t {
                    Type::Variant(_, ts, _) if ts.is_empty() => None,
                    Type::Abstract { params, .. } if params.is_empty() => None,
                    _ => super::node_addr(t),
                };
                if let Some(k) = memo_key
                    && let Some(&id) = self.nodes_memo.get(&k)
                {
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
                                Some(DefaultType::Each) => meta.push(2),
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
                    Type::TVar(_) | Type::Ref(_) => unreachable!(),
                };
                if let Some(k) = memo_key {
                    self.nodes_memo.insert(k, id);
                }
                id
            }
        })
    }

    // XCR gemini for gemini: [bug/high] `regular::Graph::members` expands a `Type::Ref`
    // inside a union only when its immediate body is `Type::Set` or `Type::Primitive`,
    // failing to flatten multi-hop aliases (`type P = [i64, string]; type Q = P; [Q,
    // f64]`), aliases to `Type::Bottom`, and aliases or bound cells resolving to
    // `Type::Any`, while `Graph::node` never collapses a union containing `Type::Any`
    // to `Any`. Parametric `Abstract` values of identical static types therefore
    // receive different `params_key`s, making `==` evaluate to `false` and `Map`
    // lookups fail with `MapKeyError`. Follow `Type::Ref` through
    // `Ref`/`Set`/`Primitive`/`Bottom`/`Any`/`TVar` inside `Graph::members` (with an
    // active-def cycle guard) and collapse any union reaching `Type::Any` to the `Any`
    // leaf in `Graph::node`. probe:
    // design/review-2026-12-12/repro/t-settle-regular-key-unions.gx (t-settle-06)
    // 2026-12-13 gemini: Resolved multi-hop Ref/Bottom/Any/TVar chains and Any union
    // collapse in regular::Graph::members; pinned in
    // lang::cr_types::normalize_merge_absorbs_ref_beside_set_and_regular_key_aliases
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
                Some(b) => {
                    self.keep.push(b.clone());
                    self.members(&b, prims, out, active)
                }
                None => {
                    out.push(self.node(t));
                    false
                }
            },
            Type::App(c, a) if let Some(filled) = Type::app_filled(c, a) => {
                self.keep.push(filled.clone());
                self.members(&filled, prims, out, active)
            }
            Type::Ref(_) => match Self::expand(t) {
                Some((def, body))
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
                    self.keep.push(body.clone());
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
mod test {
    use super::*;
    use crate::env::Env;

    // A typedef applied to arguments is one node for each list of them,
    // so a recursion that passes its parameter on is a cycle.
    #[test]
    fn an_applied_recursive_typedef_is_a_cycle() {
        let defs =
            [("R<'a>", "[`Nil, `Cons('a, R<'a>)]"), ("S", "[`Nil, `Cons(u64, S)]")];
        let typed = |t| Env::typed_at_root(&defs, t).unwrap();
        let ((_r_env, r), (_s_env, s)) = (typed("R<u64>"), typed("S"));
        let (_i_env, i) = typed("R<i64>");
        assert_eq!(key(&[r.clone()]), key(&[s]));
        assert_ne!(key(&[r]), key(&[i]));
    }

    // A non-recursive typedef applied to ever larger arguments down a
    // finite chain is keyed as its expansion, whatever it is named.
    #[test]
    fn a_finite_chain_of_larger_arguments_is_keyed_by_its_expansion() {
        use crate::typ::cast::tests::typed_chain;
        let ((_o_env, o), (_p_env, p)) = (typed_chain("O", 8), typed_chain("P", 8));
        assert_eq!(key(&[o]), key(&[p]));
    }

    #[test]
    fn a_union_of_one_regular_tree_keys_as_that_tree() {
        let defs = [
            ("R", "{a: i64}"),
            ("S", "{a: i64}"),
            ("T", "[Ra, Sa]"),
            ("Ra", "Array<T>"),
            ("Sa", "Array<T>"),
            ("U", "Array<U>"),
        ];
        let typed = |t| Env::typed_at_root(&defs, t).unwrap();
        let ((_e0, r), (_e1, rs)) = (typed("R"), typed("[R, S]"));
        let ((_e2, nested), (_e3, arr_r)) =
            (typed("[Array<[R, S]>, Array<R>]"), typed("Array<R>"));
        let ((_e4, rec_u), (_e5, rec_t)) = (typed("U"), typed("T"));
        let (_e6, distinct) = typed("[R, {a: string}]");
        assert_eq!(key(&[r.clone()]), key(&[rs]));
        assert_eq!(key(&[nested]), key(&[arr_r]));
        assert_eq!(key(&[rec_u]), key(&[rec_t]));
        assert_ne!(key(&[r]), key(&[distinct]));
    }

    #[test]
    fn function_types_key_structurally() {
        let defs = [
            ("R", "{a: i64}"),
            ("S", "{a: i64}"),
            ("F", "fn(x: F) -> i64"),
            ("G", "fn(y: G) -> i64"),
        ];
        let typed = |t| Env::typed_at_root(&defs, t).unwrap();
        let eq = |a, b| {
            let ((_ea, a), (_eb, b)) = (typed(a), typed(b));
            assert_eq!(key(&[a]), key(&[b]));
        };
        let ne = |a, b| {
            let ((_ea, a), (_eb, b)) = (typed(a), typed(b));
            assert_ne!(key(&[a]), key(&[b]));
        };
        eq("fn(x: i64) -> i64", "fn(y: i64) -> i64");
        eq("fn(x: R) -> S", "fn(y: S) -> R");
        eq("fn(x: i64) -> i64 throws R", "fn(y: i64) -> i64 throws S");
        eq("fn(#a: R, #b: S) -> i64", "fn(#b: R, #a: S) -> i64");
        eq("fn(?#a: R) -> i64", "fn(?#a: S) -> i64");
        eq("fn(x: i64, @args: R) -> i64", "fn(y: i64, @args: S) -> i64");
        eq("F", "G");
        ne("fn(#a: i64) -> i64", "fn(#b: i64) -> i64");
        ne("fn(#a: i64) -> i64", "fn(?#a: i64) -> i64");
        ne("fn(x: i64) -> i64", "fn(#a: i64) -> i64");
        ne("fn(x: i64, @args: i64) -> i64", "fn(x: i64, y: i64) -> i64");
        ne("fn(x: i64) -> i64", "fn(x: i64) -> i64 throws string");
    }
}
