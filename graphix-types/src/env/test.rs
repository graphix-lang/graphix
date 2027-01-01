use super::*;
use crate::{
    TypArc, TypSlice,
    expr::{TypeDefBody, parser::parse_type},
    is_block_component,
    reference::Lives,
    typ::{FnType, TVar, TypeRef, Unguarded},
};
use enumflags2::BitFlags;
use std::sync::{
    OnceLock,
    atomic::{AtomicBool, Ordering},
};

#[test]
fn seed_typedef_refs_chain_is_linear_and_tracks_incomplete_cycles() {
    let root = ModPath::root();
    let mut env = Env::default();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    const N: usize = 5000;
    for i in 0..N {
        let name = format_compact!("T{i}");
        let body = if i == 0 {
            parse_type("i64").unwrap()
        } else {
            parse_type(&format_compact!("[T{}, i64]", i - 1)).unwrap()
        };
        env.deftype(
            &root,
            &name,
            Arc::from_iter([]),
            &TypeDefBody::Alias(body),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    }
    // A two-node cycle where one side reaches an unresolved name: neither
    // typedef in the cycle may be marked seeded until Missing is defined.
    for (name, ty) in [("CycA", "`A(CycB)"), ("CycB", "`B(CycA, Missing)")] {
        env.deftype(
            &root,
            name,
            Arc::from_iter([]),
            &TypeDefBody::Alias(parse_type(ty).unwrap()),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    }
    let st = std::time::Instant::now();
    env.seed_typedef_refs();
    assert!(
        st.elapsed().as_secs() < 5,
        "seeding 5000-typedef chain took {:?}",
        st.elapsed()
    );
    let defs = env.lexical.typedefs.get(&root).unwrap();
    assert!(defs.get("T0").unwrap().seeded.load(Ordering::Relaxed));
    assert!(
        defs.get(&format_compact!("T{}", N - 1)).unwrap().seeded.load(Ordering::Relaxed)
    );
    assert!(!defs.get("CycA").unwrap().seeded.load(Ordering::Relaxed));
    assert!(!defs.get("CycB").unwrap().seeded.load(Ordering::Relaxed));
    env.deftype(
        &root,
        "Missing",
        Arc::from_iter([]),
        &TypeDefBody::Alias(parse_type("string").unwrap()),
        true,
        None,
        pos,
        pos,
        ori,
    )
    .unwrap();
    env.seed_typedef_refs();
    let defs = env.lexical.typedefs.get(&root).unwrap();
    assert!(defs.get("CycA").unwrap().seeded.load(Ordering::Relaxed));
    assert!(defs.get("CycB").unwrap().seeded.load(Ordering::Relaxed));
}

#[test]
fn sweep_names_drops_dead_block_registrations() {
    let mut env = Env::default();
    let pos = SourcePosition::default();
    let mut dead_ids = Vec::new();
    for i in 0..64u32 {
        let outer = env.enter_input();
        let block = ModPath::from([format_compact!("#do{i}")]);
        let mod_scope =
            ModPath::from([format_compact!("#do{i}"), CompactString::const_new("d")]);
        let ori = Arc::new(Origin::new(
            None,
            Source::Program,
            ArcStr::from(format!("{{ type C = Abstract<i64>; C({i}).0 }}").as_str()),
        ));
        env.open_block(&block, ["C"]);
        env.deftype_in_block(
            &block,
            "C",
            Arc::from_iter([]),
            &TypeDefBody::Abstract(Some(Type::Any)),
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
        let id = match env
            .lexical
            .typedefs
            .get(&block)
            .and_then(|m| m.get("C"))
            .unwrap()
            .typ()
        {
            Type::Abstract { id, .. } => *id,
            _ => unreachable!(),
        };
        dead_ids.push(id);
        env.declare_module_site(&mod_scope, &ori, pos);
        let _ = env.load_key(&mod_scope, &ori, pos);
        env.undeftype(&block, "C");
        env.close_block(&block);
        env.leave_input(outer);
    }
    // Keep one live input with a saved lexical snapshot and typedef definition.
    let outer = env.enter_input();
    let live_block = ModPath::from(["#do_live"]);
    let live_mod = ModPath::from(["#do_live", "d"]);
    let live_ori = Arc::new(Origin::new(
        None,
        Source::Program,
        arcstr::literal!("{ type LiveC = Abstract<i64>; LiveC(0).0 }"),
    ));
    env.open_block(&live_block, ["LiveC"]);
    env.deftype_in_block(
        &live_block,
        "LiveC",
        Arc::from_iter([]),
        &TypeDefBody::Abstract(Some(Type::Any)),
        pos,
        pos,
        live_ori.clone(),
    )
    .unwrap();
    let live_id = match env
        .lexical
        .typedefs
        .get(&live_block)
        .and_then(|m| m.get("LiveC"))
        .unwrap()
        .typ()
    {
        Type::Abstract { id, .. } => *id,
        _ => unreachable!(),
    };
    let live_def = env.typedef_definition(&live_block, "LiveC").unwrap();
    env.declare_module_site(&live_mod, &live_ori, pos);
    let _ = env.load_key(&live_mod, &live_ori, pos);
    let held_lexical = env.lexical();
    env.undeftype(&live_block, "LiveC");
    env.close_block(&live_block);
    env.leave_input(outer);

    env.sweep_names();
    assert_eq!(env.lexical.block_names.len(), 1);
    assert!(env.lexical.block_names.get(&live_block).is_some());
    assert_eq!(env.abstract_reps.len(), 1);
    assert!(env.abstract_minted(live_id));
    assert_eq!(live_id.name().as_deref(), Some("LiveC"));
    assert_eq!(env.block_types.0.read().module_loads.len(), 1);
    for id in &dead_ids {
        assert!(!env.abstract_minted(*id));
        assert!(id.name().is_none());
    }

    drop(live_def);
    drop(held_lexical);
    env.sweep_names();
    assert_eq!(env.lexical.block_names.len(), 0);
    assert_eq!(env.abstract_reps.len(), 0);
    assert!(live_id.name().is_none());
    assert_eq!(env.block_types.0.read().module_loads.len(), 0);
}

#[test]
fn sweep_names_rollback_and_escaped_binding_pin() {
    let mut env = Env::default();
    let pos = SourcePosition::default();
    let outer = env.enter_input();
    let block = ModPath::from(["#do_rb"]);
    let ori = Arc::new(Origin::new(
        None,
        Source::Program,
        arcstr::literal!("{ type Esc = Abstract<i64>; Esc(42) }"),
    ));
    env.open_block(&block, ["Esc"]);
    env.deftype_in_block(
        &block,
        "Esc",
        Arc::from_iter([]),
        &TypeDefBody::Abstract(Some(Type::Any)),
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    let id = match env
        .lexical
        .typedefs
        .get(&block)
        .and_then(|m| m.get("Esc"))
        .unwrap()
        .typ()
    {
        Type::Abstract { id, .. } => *id,
        _ => unreachable!(),
    };
    env.undeftype(&block, "Esc");
    env.close_block(&block);
    env.leave_input(outer);

    // Sweeping a cloned Env (as GXRt::check or a rolled-back compile does)
    // must neither lose the original's name nor leave its entries unsweepable.
    let mut check_clone = env.clone();
    check_clone.sweep_names();
    assert_eq!(check_clone.lexical.block_names.len(), 0);
    assert_eq!(check_clone.abstract_reps.len(), 0);
    assert_eq!(env.lexical.block_names.len(), 1);
    assert!(env.abstract_minted(id));
    assert_eq!(id.name().as_deref(), Some("Esc"));

    // An escaped live binding referencing `id` keeps its rep and name alive
    // across sweeps even after the declaring input and typedef drop.
    let root = ModPath::root();
    let escaped_bind = env
        .bind_variable(
            &root,
            "b",
            Type::Abstract { id, params: TypSlice::from_iter([]) },
            pos,
            ori,
        )
        .id;
    env.sweep_names();
    assert_eq!(env.lexical.block_names.len(), 0);
    assert!(env.abstract_minted(id));
    assert_eq!(id.name().as_deref(), Some("Esc"));

    // Once the surviving binding is unbound, the next sweep drops both.
    env.unbind_variable(escaped_bind);
    env.sweep_names();
    assert!(!env.abstract_minted(id));
    assert!(id.name().is_none());

    // A rolled-back compile whose error retains the input's EphemeralKeep
    // keeps the ephemeral abstract name alive until it drops, then releases it.
    let keep = EphemeralKeep::new();
    let rolled_id = {
        let _in_abstracts = InAbstracts::enter(keep.clone());
        let mut rolled = Env::default();
        let outer = rolled.enter_input();
        let block = ModPath::from(["#do_rb_err"]);
        let ori = Arc::new(Origin::new(
            None,
            Source::Program,
            arcstr::literal!(
                "{ type ErrAbs = Abstract<i64>; let x: string = ErrAbs(1) }"
            ),
        ));
        rolled.open_block(&block, ["ErrAbs"]);
        rolled
            .deftype_in_block(
                &block,
                "ErrAbs",
                Arc::from_iter([]),
                &TypeDefBody::Abstract(Some(Type::Any)),
                pos,
                pos,
                ori,
            )
            .unwrap();
        let id = match rolled
            .lexical
            .typedefs
            .get(&block)
            .and_then(|m| m.get("ErrAbs"))
            .unwrap()
            .typ()
        {
            Type::Abstract { id, .. } => *id,
            _ => unreachable!(),
        };
        rolled.leave_input(outer);
        // Dropping `rolled` simulates Saved::restore dropping Env's AbstractRep.
        id
    };
    assert_eq!(rolled_id.name().as_deref(), Some("ErrAbs"));
    drop(keep);
    assert!(rolled_id.name().is_none());
}

#[test]
fn two_forks_registering_one_glob_join() {
    let mut env = Env::default();
    let scope = ModPath::from(["blk"]);
    let str = || Glob::Module(ModPath::from(["str"]));
    env.import_glob(&scope, str());
    let (mut a, mut b) = (env.fork(), env.fork());
    a.import_glob(&scope, str());
    b.import_glob(&scope, str());
    env.join(a);
    env.join(b);
}

#[test]
fn mod_root_strips_marked() {
    assert_eq!(mod_root("/m/tui/#do1/#fn7"), "/m/tui");
    assert_eq!(mod_root("/#do1"), "/");
    assert_eq!(mod_root("/#do1/foo"), "/#do1/foo");
    assert_eq!(mod_root("/"), "/");
    assert_eq!(mod_root("/a/b"), "/a/b");
    assert!(is_block_component("#do1"));
    assert!(!is_block_component("do1"));
}

#[test]
fn chain_stops_at_module_root() {
    let levels: Vec<&str> = chain_levels("/m/tui/#do1/#fn7").collect();
    assert_eq!(levels, vec!["/m/tui/#do1/#fn7", "/m/tui/#do1", "/m/tui"]);
    let levels: Vec<&str> = chain_levels("/#do1").collect();
    assert_eq!(levels, vec!["/#do1", "/"]);
    let levels: Vec<&str> = chain_levels("/").collect();
    assert_eq!(levels, vec!["/"]);
}

#[test]
fn package_root_is_a_package_or_the_root() {
    let mut env = Env::default();
    assert_eq!(env.package_root("/"), "/");
    assert_eq!(env.package_root("/a/b"), "/");
    assert_eq!(env.package_root("/#do1"), "/");
    assert_eq!(env.package_root("/#do1/#block3/test"), "/");
    assert_eq!(env.package_root("/#fn7/m"), "/");
    env.package_roots.insert(ArcStr::from("pkg"));
    assert_eq!(env.package_root("/pkg/#do1/sub"), "/pkg");
}

/// A recursive typedef's body reaches its own resolution cell once
/// seeded; the cell is weak, so the definition goes with the env.
#[test]
fn recursive_typedefs_free_with_their_env() {
    let mut env = Env::default();
    let scope = ModPath::root();
    for src in [
        "type L = [`Nil, `Cons(i64, L)]",
        "type A = [`End, `A(B)]",
        "type B = [`End, `B(A)]",
    ] {
        let expr = crate::expr::parser::parse_one(src).unwrap();
        let crate::expr::ExprKind::TypeDef(td) = &expr.kind else { unreachable!() };
        env.deftype(
            &scope,
            &td.name,
            td.params.clone(),
            &td.body,
            true,
            None,
            expr.pos,
            expr.pos,
            expr.ori.clone(),
        )
        .unwrap();
    }
    env.seed_typedef_refs();
    let defs = env.lexical.typedefs.get(&scope).unwrap();
    fn names_itself(t: &Type, def: &std::sync::Arc<ResolvedRef>) -> bool {
        let mut found = matches!(t, Type::Ref(tr)
            if tr.resolved().is_some_and(|r| std::sync::Arc::ptr_eq(&r, def)));
        t.for_each_child(&mut |c| found |= names_itself(c, def));
        found
    }
    let l = defs.get("L").unwrap();
    assert!(names_itself(l.typ(), &l.def), "the seeded body must reach its own cell");
    let held: LPooled<Vec<std::sync::Weak<ResolvedRef>>> = ["L", "A", "B"]
        .iter()
        .map(|n| std::sync::Arc::downgrade(&defs.get(*n).unwrap().def))
        .collect();
    drop(env);
    for w in held.iter() {
        assert!(w.upgrade().is_none(), "a definition outlived its env");
    }
}

/// Removing a scope drops the abstract representation its typedef
/// minted, so a type re-registered at that path is a new one.
#[test]
fn unbind_scope_drops_abstract_reps() {
    let mut env = Env::default();
    let scope = ModPath::from(["pkg"]);
    let ori = Arc::new(Origin::default());
    let register = |env: &mut Env, body: &TypeDefBody| {
        env.deftype(
            &scope,
            "Key",
            Arc::from_iter([]),
            body,
            true,
            None,
            SourcePosition::default(),
            SourcePosition::default(),
            ori.clone(),
        )
        .unwrap()
    };
    register(&mut env, &TypeDefBody::Abstract(Some(Type::Any)));
    let id = AbstractId::of(&scope, "Key");
    assert!(env.abstract_minted(id));
    assert!(env.unbind_scope_subtree(&scope) > 0);
    assert!(!env.abstract_minted(id));
    register(&mut env, &TypeDefBody::Abstract(None));
    assert!(!env.abstract_minted(id));
}

/// Unbinding a package from a clone of the env (a check, rolled back
/// by restoring the original) leaves the original's block types.
#[test]
fn unbinding_a_clone_keeps_the_block_types() {
    let mut env = Env::default();
    let pkg = ModPath::from(["pkg"]);
    let block = ModPath(pkg.0.append("#do1.1~0"));
    let i64 = Type::Primitive(netidx_value::Typ::I64.into());
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    env.deftype_in_block(
        &block,
        "L",
        Arc::from_iter([]),
        &TypeDefBody::Alias(i64),
        pos,
        pos,
        ori,
    )
    .unwrap();
    let live = |env: &Env| {
        matches!(env.block_types.find(&block.0, "L"), Some(BlockHit::Live(_)))
    };
    assert!(live(&env));
    let mut check = env.clone();
    check.unbind_scope_subtree(&pkg);
    assert!(live(&env));
}

fn at(env: &mut Env, scope: &ModPath, name: &str) -> BindId {
    let ori = Arc::new(Origin::default());
    env.bind_variable(scope, name, Type::Any, SourcePosition::default(), ori).id
}

fn import(env: &mut Env, scope: &ModPath, from: &ModPath, name: &str) {
    let entry = ImportEntry {
        scope: from.clone(),
        name: name.into(),
        keyword_anchored: false,
        pos: SourcePosition::default(),
        ori: Arc::new(Origin::default()),
        name_at: SourcePosition::default(),
        used: Default::default(),
    };
    env.import(scope, name, entry, false).unwrap()
}

/// A module that imports nothing sees nothing, and an imported name
/// brings itself alone.
#[test]
fn an_imported_view_holds_what_is_imported() {
    let mut env = Env::default();
    let (sys, net) = (ModPath::from(["sys"]), ModPath::from(["sys", "net"]));
    let m = ModPath::from(["m"]);
    for p in [&sys, &net, &m] {
        env.lexical.modules.insert_cow(p.clone());
    }
    at(&mut env, &net, "publish");
    at(&mut env, &net, "subscribe");
    let t = env.imported_view(&m, env.names.get(&m), []);
    assert!(t.lexical.binds.get(&net).is_none());
    assert!(!t.lexical.modules.contains(&net));
    import(&mut env, &m, &net, "publish");
    let t = env.imported_view(&m, env.names.get(&m), []);
    let names = t.lexical.binds.get(&net).unwrap();
    assert!(names.get("publish").is_some() && names.get("subscribe").is_none());
    assert!(t.lexical.modules.contains(&net) && t.lexical.modules.contains(&sys));
    assert!(env.lexical.binds.get(&net).unwrap().get("subscribe").is_some());
}

/// An imported module brings what is under it; a glob of the root
/// brings its own names and no package.
#[test]
fn an_imported_view_holds_a_module_whole_and_a_globs_level() {
    let mut env = Env::default();
    let (sys, net) = (ModPath::from(["sys"]), ModPath::from(["sys", "net"]));
    let (m, root) = (ModPath::from(["m"]), ModPath::root());
    for p in [&sys, &net, &m] {
        env.lexical.modules.insert_cow(p.clone());
    }
    env.package_roots.insert(ArcStr::from("sys"));
    at(&mut env, &net, "publish");
    at(&mut env, &root, "top");
    import(&mut env, &m, &root, "sys");
    let t = env.imported_view(&m, env.names.get(&m), []);
    assert!(t.lexical.binds.get(&net).unwrap().get("publish").is_some());
    assert!(t.lexical.binds.get(&root).is_none_or(|v| v.get("top").is_none()));
    let mut env = env.clone();
    env.clear_names_under(&m, None);
    env.import_glob(&m, Glob::Module(root.clone()));
    let t = env.imported_view(&m, env.names.get(&m), []);
    assert!(t.lexical.binds.get(&root).unwrap().get("top").is_some());
    assert!(t.lexical.binds.get(&net).is_none());
}

/// A keyword-anchored import (`use super::sys`) keeps a binding named
/// `sys` at its chain levels and never grants the root package `sys`.
#[test]
fn an_imported_view_keyword_anchored_import_never_grants_a_package() {
    let mut env = Env::default();
    let (sys, net) = (ModPath::from(["sys"]), ModPath::from(["sys", "net"]));
    let blk = ModPath::from(["#do0"]);
    let m = ModPath::from(["#do0", "m"]);
    let root = ModPath::root();
    for p in [&sys, &net, &m] {
        env.lexical.modules.insert_cow(p.clone());
    }
    env.package_roots.insert(ArcStr::from("sys"));
    at(&mut env, &net, "publish");
    let entry = ImportEntry {
        scope: blk.clone(),
        name: "sys".into(),
        keyword_anchored: true,
        pos: SourcePosition::default(),
        ori: Arc::new(Origin::default()),
        name_at: SourcePosition::default(),
        used: Default::default(),
    };
    // With no binding named `sys` above, `use super::sys` targets nothing.
    assert!(!env.import_target_exists(&entry));
    assert!(!env.import_target_declared(&entry));
    // With a local binding `let sys = ..`, it targets the binding alone.
    at(&mut env, &blk, "sys");
    assert!(env.import_target_exists(&entry));
    env.import(&m, "handle", entry, false).unwrap();
    let t = env.imported_view(&m, env.names.get(&m), []);
    assert!(t.lexical.binds.get(&blk).unwrap().get("sys").is_some());
    assert!(!t.lexical.modules.contains(&sys));
    assert!(!t.lexical.modules.contains(&net));
    assert!(t.lexical.binds.get(&net).is_none());
    // A top-level binding named `sys` works the same way and grants no package.
    let m_root = ModPath::from(["m_root"]);
    let root_entry = ImportEntry {
        scope: root.clone(),
        name: "sys".into(),
        keyword_anchored: true,
        pos: SourcePosition::default(),
        ori: Arc::new(Origin::default()),
        name_at: SourcePosition::default(),
        used: Default::default(),
    };
    assert!(!env.import_target_exists(&root_entry));
    at(&mut env, &root, "sys");
    assert!(env.import_target_exists(&root_entry));
    env.import(&m_root, "sys", root_entry, false).unwrap();
    let t = env.imported_view(&m_root, env.names.get(&m_root), []);
    assert!(t.lexical.binds.get(&root).unwrap().get("sys").is_some());
    assert!(!t.lexical.modules.contains(&sys));
    assert!(!t.lexical.modules.contains(&net));
}

/// Everything bound under a package goes, including a shadowed
/// binding and one the lexical maps no longer name.
#[test]
fn unbind_scope_drops_what_the_lexical_maps_lost() {
    let mut env = Env::default();
    let pkg = ModPath::from(["pkg"]);
    let shadowed = at(&mut env, &pkg, "x");
    let live = at(&mut env, &pkg, "x");
    let body = ModPath::from(["pkg", "#fn7"]);
    let local = at(&mut env, &body, "y");
    env.lexical.binds.remove_cow(&body);
    env.poly_binds.insert(local);
    env.static_fns.insert(local);
    let other = at(&mut env, &ModPath::from(["other"]), "z");
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    // a trait of the package, an impl of a trait outside it, an import
    // and a by-ref chain
    let own = env
        .deftrait(
            &pkg,
            &arcstr::literal!("Own"),
            &[],
            false,
            std::iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let outside = env
        .deftrait(
            &ModPath::from(["other"]),
            &arcstr::literal!("Out"),
            &[],
            false,
            std::iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let im = Arc::new(ImplDef {
        trait_id: outside.id,
        trait_anchor: outside.anchor,
        target: Type::Primitive(netidx_value::Typ::I64.into()),
        params: Arc::from_iter([]),
        scope: pkg.clone(),
        methods: Map::default(),
        declared: false,
        load: None,
        pos,
        ori: ori.clone(),
    });
    env.register_impl(im).unwrap();
    env.import_glob(&pkg, Glob::Module(ModPath::from(["other"])));
    env.byref_chain.insert(live, other);
    env.unbind_scope_subtree(&pkg);
    for id in [shadowed, live, local] {
        assert!(env.by_id.get(&id).is_none(), "{id:?}");
    }
    assert!(!env.poly_binds.contains(&local));
    assert!(!env.static_fns.contains(&local));
    assert!(env.by_id.get(&other).is_some());
    assert!(env.trait_defs.get(&own.id).is_none());
    assert!(env.trait_defs.get(&outside.id).is_some());
    assert!(env.impls.get(&outside.id).is_none_or(|l| l.is_empty()));
    assert!(env.names.get(&pkg).is_none());
    assert!(env.byref_chain.get(&live).is_none());
}

/// Deleting a shadowed binding leaves the name to the one that
/// shadowed it.
#[test]
fn unbinding_a_shadowed_binding_keeps_the_name() {
    let mut env = Env::default();
    let m = ModPath::from(["m"]);
    let old = at(&mut env, &m, "x");
    let new = at(&mut env, &m, "x");
    env.unbind_variable(old);
    assert_eq!(env.lexical.binds.get(&m).and_then(|b| b.get("x")), Some(&new));
}

/// Module completion offers an import only when it names a module.
#[test]
fn module_completion_skips_value_imports() {
    let mut env = Env::default();
    let (m, sub) = (ModPath::from(["m"]), ModPath::from(["m", "sub"]));
    env.lexical.modules.insert_cow(m.clone());
    env.lexical.modules.insert_cow(sub);
    at(&mut env, &m, "val");
    let import = |name: &str| ImportEntry {
        scope: m.clone(),
        name: name.into(),
        keyword_anchored: false,
        pos: SourcePosition::default(),
        ori: Arc::new(Origin::default()),
        name_at: SourcePosition::default(),
        used: Default::default(),
    };
    let root = ModPath::root();
    env.import(&root, "mval", import("val"), false).unwrap();
    env.import(&root, "msub", import("sub"), false).unwrap();
    let found = env.lookup_matching_modules(&root, &ModPath::from(["m"]));
    let found: Vec<String> = found.iter().map(|m| m.to_string()).collect();
    assert!(found.contains(&"msub".to_string()), "{found:?}");
    assert!(!found.contains(&"mval".to_string()), "{found:?}");
    assert!(found.contains(&"m".to_string()), "{found:?}");
}

#[test]
fn super_anchor_walks() {
    let mut env = Env::default();
    assert_eq!(env.super_anchor("/a/b/c", 1).unwrap(), "/a/b");
    assert_eq!(env.super_anchor("/a/b/c", 2).unwrap(), "/a");
    assert_eq!(env.super_anchor("/a", 1).unwrap(), "/");
    assert!(env.super_anchor("/a", 2).is_err());
    assert_eq!(env.super_anchor("/#do1/foo", 1).unwrap(), "/#do1");
    assert!(env.super_anchor("/#do1", 1).is_err());
    env.package_roots.insert(ArcStr::from("pkg"));
    assert!(env.super_anchor("/pkg", 1).is_err());
    assert_eq!(env.super_anchor("/pkg/sub", 1).unwrap(), "/pkg");
}

#[test]
fn scope_under() {
    assert!(scope_is_under("/a/b", "/a"));
    assert!(scope_is_under("/a", "/a"));
    assert!(!scope_is_under("/ab", "/a"));
    assert!(scope_is_under("/anything", "/"));
}

#[test]
fn warning_record_follows_join_order() {
    let mut env = Env::default();
    env.record_warnings();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let (first, second) = (env.fork(), env.fork());
    second.warn_at(BitFlags::empty(), &ori, pos, pos, "second").unwrap();
    first.warn_at(BitFlags::empty(), &ori, pos, pos, "first").unwrap();
    env.join(first);
    env.join(second);
    let recorded = env.recorded_warnings();
    let messages: Vec<_> =
        recorded.iter().map(|w| w.rsplit(": ").next().unwrap()).collect();
    assert_eq!(messages, ["first", "second"]);
}

#[test]
fn declaration_place_distinguishes_loads_for_program_and_unspecified() {
    let pos = SourcePosition { line: 1, column: 5 };
    let text = ArcStr::from("{ type C = Abstract<i64>; C(1) }");
    let u1 = Origin::new(None, Source::Unspecified, text.clone()).loaded(1);
    let u2 = Origin::new(None, Source::Unspecified, text.clone()).loaded(2);
    assert_ne!(
        crate::typ::declaration_place(&u1, pos),
        crate::typ::declaration_place(&u2, pos)
    );
    let p1 = Origin::new(None, Source::Program, text.clone()).loaded(1);
    let p2 = Origin::new(None, Source::Program, text.clone()).loaded(2);
    assert_ne!(
        crate::typ::declaration_place(&p1, pos),
        crate::typ::declaration_place(&p2, pos)
    );
    let f1 =
        Origin::new(None, Source::File(PathBuf::from("/a.gx")), text.clone()).loaded(1);
    let f2 = Origin::new(None, Source::File(PathBuf::from("/a.gx")), text).loaded(2);
    assert_eq!(
        crate::typ::declaration_place(&f1, pos),
        crate::typ::declaration_place(&f2, pos)
    );
}

#[test]
fn import_replace_shadows_earlier_declared_bind_and_typedef() {
    let mut env = Env::default();
    let m = ModPath::from(["m"]);
    env.lexical.modules.insert_cow(m.clone());
    let m_bind_id = at(&mut env, &m, "f");
    let root = ModPath::root();
    let root_bind_id = at(&mut env, &root, "f");
    assert_ne!(root_bind_id, m_bind_id);
    let entry = ImportEntry {
        scope: m.clone(),
        name: "f".into(),
        keyword_anchored: false,
        pos: SourcePosition::default(),
        ori: Arc::new(Origin::default()),
        name_at: SourcePosition::default(),
        used: Default::default(),
    };
    assert!(env.import(&root, "f", entry.clone(), false).is_err());
    env.import(&root, "f", entry, true).unwrap();
    let (_, found) = env.lookup_bind(&root, &ModPath::from(["f"])).unwrap().unwrap();
    assert_eq!(found.id, m_bind_id);
}

#[test]
fn imported_view_resolves_synthetic_errchain_without_core_import() {
    let mut env = Env::default();
    let core = ModPath::from(["core"]);
    env.lexical.modules.insert_cow(core.clone());
    let param = TVar::empty_named(ArcStr::from("a"));
    let body = Type::Struct(TypSlice::from_iter([(
        ArcStr::from("error"),
        Type::TVar(param.clone()),
        crate::expr::WrittenAt::default(),
    )]));
    env.deftype(
        &core,
        "ErrChain",
        Arc::from_iter([(ArcStr::from("a"), None)]),
        &TypeDefBody::Alias(body),
        true,
        None,
        SourcePosition::default(),
        SourcePosition::default(),
        Arc::new(Origin::default()),
    )
    .unwrap();
    let m = ModPath::from(["m"]);
    let view = env.imported_view(&m, None, []);
    let chain = Type::err_chain(Type::Primitive(netidx_value::Typ::I64.into()));
    let expanded = chain.lookup_ref(&view).unwrap();
    assert!(matches!(expanded, Type::Struct(_)), "expected struct, got {expanded}");
    let Type::Ref(tr) = &chain else { unreachable!() };
    assert!(view.is_core_errchain(&tr.resolve_peek(&view).unwrap()));
}

#[test]
fn reaches_unguarded_follows_filled_cells_in_imported_view() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let a = TVar::empty_named(ArcStr::from("a"));
    let _ = env
        .deftype(
            &root,
            "Hidden",
            Arc::from_iter([(a.name.clone(), None)]),
            &TypeDefBody::Alias(Type::TVar(a.clone())),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    let hidden_ref = Type::Ref(TypArc::new(TypeRef::new(
        root.clone(),
        ModPath::from(["Hidden"]),
        TypSlice::from_iter([Type::TVar(a.clone())]),
        Some(pos),
        Some(ori.clone()),
    )));
    let _ = env
        .deftype(
            &root,
            "Alias",
            Arc::from_iter([(a.name.clone(), None)]),
            &TypeDefBody::Alias(hidden_ref),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    env.seed_typedef_refs();

    let m = ModPath::from(["m"]);
    env.lexical.modules.insert_cow(m.clone());
    let imp = ImportEntry {
        scope: root.clone(),
        name: "Alias".into(),
        keyword_anchored: false,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: Default::default(),
    };
    env.import(&m, "Alias", imp, false).unwrap();
    let mut view = env.imported_view(&m, env.names.get(&m), []);
    view.lexical.modules.insert_cow(m.clone());
    let bad_ref = Type::Ref(TypArc::new(TypeRef::new(
        m.clone(),
        ModPath::from(["Alias"]),
        TypSlice::from_iter([Type::Ref(TypArc::new(TypeRef::new(
            m.clone(),
            ModPath::from(["Bad"]),
            TypSlice::from_iter([]),
            Some(pos),
            Some(ori.clone()),
        )))]),
        Some(pos),
        Some(ori.clone()),
    )));
    let err = view
        .deftype(
            &m,
            "Bad",
            Arc::from_iter([]),
            &TypeDefBody::Alias(bad_ref),
            false,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap_err();
    assert!(err.to_string().contains("refers back to itself"), "{err}");
}

#[test]
fn chain_error_type_recognizes_filled_user_errchain_without_core() {
    let mut env = Env::default();
    let core = ModPath::from(["core"]);
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    env.lexical.modules.insert_cow(core.clone());
    let param = TVar::empty_named(ArcStr::from("a"));
    let body = Type::Struct(TypSlice::from_iter([(
        ArcStr::from("error"),
        Type::TVar(param.clone()),
        crate::expr::WrittenAt::default(),
    )]));
    let _ = env
        .deftype(
            &core,
            "ErrChain",
            Arc::from_iter([(param.name.clone(), None)]),
            &TypeDefBody::Alias(body),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
    let user_tr = TypeRef::new(
        core.clone(),
        ModPath::from(["ErrChain"]),
        TypSlice::from_iter([i64_ty.clone()]),
        Some(pos),
        Some(ori),
    );
    assert!(user_tr.resolve_in(&env).is_some());
    let m = ModPath::from(["m"]);
    let view = env.imported_view(&m, None, []);
    let got = Type::Ref(TypArc::new(user_tr)).chain_error_type(&view).unwrap();
    assert_eq!(got, Some(i64_ty));
}

#[test]
fn typeref_resolution_distinguishes_traits_and_dead_defs() {
    use crate::typ::NameMeans;

    let mut env = Env::default();
    let root = ModPath::root();
    let a = ModPath::from(["a"]);
    let b = ModPath::from(["b"]);
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    env.lexical.modules.insert_cow(a.clone());
    env.lexical.modules.insert_cow(b.clone());

    let ta = env
        .deftrait(
            &a,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let tb = env
        .deftrait(
            &b,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_ne!(ta.id, tb.id);

    // Two distinct traits resolved at the same (scope, name) via import shadowing.
    let mk_imp = |scope: &ModPath| ImportEntry {
        scope: scope.clone(),
        name: "T".into(),
        keyword_anchored: false,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: Default::default(),
    };
    env.import(&root, "T", mk_imp(&a), true).unwrap();
    let r1 =
        TypeRef::synthetic(root.clone(), ModPath::from(["T"]), TypSlice::from_iter([]));
    assert_eq!(r1.resolve_trait_in(&env), Some(ta.id));

    env.import(&root, "T", mk_imp(&b), true).unwrap();
    let r2 =
        TypeRef::synthetic(root.clone(), ModPath::from(["T"]), TypSlice::from_iter([]));
    assert_eq!(r2.resolve_trait_in(&env), Some(tb.id));

    assert!(!r1.same_definition(&r2, &env));
    assert!(!r1.same_filled_definition(&r2));
    assert_eq!(r1.same_settled_definition(&r2), Some(false));

    // Same TraitId resolved from different scopes compares equal.
    let r1_direct =
        TypeRef::synthetic(a.clone(), ModPath::from(["T"]), TypSlice::from_iter([]));
    assert_eq!(r1_direct.resolve_trait_in(&env), Some(ta.id));
    assert!(r1.same_definition(&r1_direct, &env));
    assert!(r1.same_filled_definition(&r1_direct));
    assert_eq!(r1.same_settled_definition(&r1_direct), Some(true));

    // Filled Trait(id) reports NameMeans::Trait even after a typedef shadows the name.
    let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
    let _ = env
        .deftype(
            &root,
            "T",
            Arc::from_iter([]),
            &TypeDefBody::Alias(i64_ty.clone()),
            false,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_eq!(r1.means(&env), Some(NameMeans::Trait));

    // Dead Resolution::Def must never compare equal to Trait or re-resolve as a trait.
    let dead_ref =
        TypeRef::synthetic(root.clone(), ModPath::from(["T"]), TypSlice::from_iter([]));
    assert!(dead_ref.resolve_in(&env).is_some());
    env.undeftype(&root, "T");
    assert!(dead_ref.resolved().is_none());
    assert!(!dead_ref.is_open());
    env.import(&root, "T", mk_imp(&b), true).unwrap();
    assert_eq!(env.trait_of_ref(&dead_ref), None);
    assert_eq!(env.settled_trait_of_ref(&dead_ref).unwrap(), None);
    assert_eq!(dead_ref.means(&env), None);
    assert!(!dead_ref.same_definition(&r2, &env));
    assert!(!dead_ref.same_filled_definition(&r2));
    assert_eq!(dead_ref.same_settled_definition(&r2), Some(false));
}

#[test]
fn impls_all_isolates_kept_trait_and_dedups_non_abstract_kept_impls() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let lives = Lives::default();
    let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
    let str_ty = Type::Primitive(netidx_value::Typ::String.into());

    // Part 1: Deleted KeptTrait T1 must never see redeclared T2's impls.
    let t1 = env
        .deftrait(
            &root,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let view_t1_lexical = env.lexical();
    let disp1: Vec<BindId> = t1.dispatchers().collect();
    env.keep_trait(&lives, &t1, &disp1);
    env.undeftrait(&t1);

    let t2 = env
        .deftrait(
            &root,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_ne!(t1.id, t2.id);
    let mk_impl = |env: &mut Env, scope_name: &str, target: Type| {
        let s = ModPath::from([scope_name]);
        let b = env.bind_variable(&s, "m", i64_ty.clone(), pos, ori.clone()).id;
        let mut methods = Map::new();
        methods.insert_cow("m".into(), b);
        (
            Arc::new(ImplDef {
                trait_id: t2.id,
                trait_anchor: t2.anchor,
                target,
                params: Arc::from_iter([]),
                scope: s,
                methods,
                declared: false,
                load: None,
                pos,
                ori: ori.clone(),
            }),
            b,
        )
    };
    let (im_i64_a, b_a) = mk_impl(&mut env, "#impl1", i64_ty.clone());
    let (im_str, _) = mk_impl(&mut env, "#impl2", str_ty.clone());
    env.register_impl(im_i64_a.clone()).unwrap();
    env.register_impl(im_str.clone()).unwrap();

    let mut view_t1 = env.clone();
    view_t1.lexical = view_t1_lexical;
    let t1_impls = view_t1.impls_all(t1.id).unwrap();
    assert!(t1_impls.is_empty(), "KeptTrait T1 leaked redeclared T2 impls: {t1_impls:?}");

    // Part 2: On live trait T2, kept non-abstract impl suppresses overlapping registered impl.
    let view_old_lexical = env.lexical();
    env.keep_impl(&im_i64_a, &[b_a]);
    env.unregister_impl(&im_i64_a);
    let (im_i64_b, _) = mk_impl(&mut env, "#impl3", i64_ty.clone());
    env.register_impl(im_i64_b.clone()).unwrap();

    let mut view_old = env.clone();
    view_old.lexical = view_old_lexical;
    let merged = view_old.impls_all(t2.id).unwrap();
    assert_eq!(merged.len(), 2, "expected [im_i64_a, im_str], got {merged:?}");
    assert!(Arc::ptr_eq(&merged[0], &im_i64_a));
    assert!(Arc::ptr_eq(&merged[1], &im_str));
}

#[test]
fn parallel_replace_imports_join_without_conflict_panic() {
    let mut env = Env::default();
    let scope = ModPath::from(["#do1"]);
    let ori = Arc::new(Origin::default());
    let p1 = SourcePosition { line: 1, column: 1 };
    let p2 = SourcePosition { line: 1, column: 20 };
    let mk = |from: &str, pos: SourcePosition| ImportEntry {
        scope: ModPath::from([from]),
        name: "len".into(),
        keyword_anchored: false,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: Default::default(),
    };
    let mut f1 = env.fork();
    let mut f2 = env.fork();
    f1.import(&scope, "len", mk("array", p1), true).unwrap();
    f1.import(&scope, "len", mk("list", p2), true).unwrap();
    f2.import(&scope, "len", mk("array", p1), true).unwrap();
    f2.import(&scope, "len", mk("list", p2), true).unwrap();
    env.join(f1);
    env.join(f2);
    let got = env.names.get(&scope).unwrap().imports.get("len").unwrap();
    assert_eq!(got.scope, ModPath::from(["list"]));
}

#[test]
#[should_panic(expected = "would replace a write made since the fork")]
fn parallel_conflicting_replace_imports_still_panic_on_join() {
    let mut env = Env::default();
    let scope = ModPath::from(["#do1"]);
    let ori = Arc::new(Origin::default());
    let p1 = SourcePosition { line: 1, column: 1 };
    let p2 = SourcePosition { line: 1, column: 20 };
    let mk = |from: &str, pos: SourcePosition| ImportEntry {
        scope: ModPath::from([from]),
        name: "len".into(),
        keyword_anchored: false,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: Default::default(),
    };
    let mut f1 = env.fork();
    let mut f2 = env.fork();
    f1.import(&scope, "len", mk("array", p1), true).unwrap();
    f2.import(&scope, "len", mk("list", p2), true).unwrap();
    env.join(f1);
    env.join(f2);
}

#[test]
fn reaches_unguarded_parameterized_union_alias_dag_is_linear() {
    const N: usize = 25;
    let mut defs: Vec<(String, String)> = vec![
        ("A0<'a>".into(), "['a, i64]".into()),
        ("B0<'a>".into(), "['a, i64]".into()),
    ];
    for k in 1..=N {
        defs.push((
            format!("A{k}<'a>"),
            format!("[A{}<Array<'a>>, A{}<List<'a>>]", k - 1, k - 1),
        ));
        defs.push((
            format!("B{k}<'a>"),
            format!("[B{}<['a, i64]>, B{}<['a, string]>]", k - 1, k - 1),
        ));
    }
    let pairs: Vec<(&str, &str)> =
        defs.iter().map(|(n, b)| (n.as_str(), b.as_str())).collect();
    let start = std::time::Instant::now();
    let (env, _) = Env::typed_at_root(&pairs, "i64").expect("all regular");
    let elapsed = start.elapsed();
    assert!(
        elapsed < std::time::Duration::from_millis(500),
        "N={N} parameterized union alias DAG took {elapsed:?}"
    );

    let a_n = env
        .lexical
        .typedefs
        .get(&ModPath::root())
        .unwrap()
        .get(format_compact!("A{N}").as_str())
        .unwrap();
    let t0 = std::time::Instant::now();
    let verdict = a_n.def.typ().reaches_unguarded(&env, a_n.def.def_key());
    let dt = t0.elapsed();
    assert_eq!(verdict, Unguarded::Guarded);
    assert!(
        dt < std::time::Duration::from_millis(5),
        "single reaches_unguarded(A{N}) took {dt:?}"
    );

    // An unguarded self-reference through B25<'a> is still rejected in sub-millisecond time.
    let mut bad_defs = pairs.clone();
    let bad_body = format!("B{N}<Bad>");
    bad_defs.push(("Bad", &bad_body));
    let t1 = std::time::Instant::now();
    let err = Env::typed_at_root(&bad_defs, "i64").unwrap_err();
    let dt_bad = t1.elapsed();
    assert!(err.to_string().contains("refers back to itself"), "{err}");
    assert!(
        dt_bad < std::time::Duration::from_millis(500),
        "non-contractive check through B{N} took {dt_bad:?}"
    );
}

#[test]
fn rewrite_trait_args_disambiguates_colliding_synthesized_names() {
    let mut env = Env::default();
    let root = ModPath::root();
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    let ta = env
        .deftrait(
            &root,
            &arcstr::literal!("A"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let tb = env
        .deftrait(
            &root,
            &arcstr::literal!("B"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori,
        )
        .unwrap();
    let a_ref = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["A"]),
        TypSlice::from_iter([]),
    )));
    let b_ref = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["B"]),
        TypSlice::from_iter([]),
    )));
    let i64_ty = Type::Primitive(netidx_value::Typ::I64.into());
    // `fn(arg1: A, B) -> i64` and `fn(A, arg0: B) -> i64` both collide on `#arg1` / `#arg0`.
    for args in [
        vec![
            crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional {
                    name: Some(arcstr::literal!("arg1")),
                },
                typ: a_ref.clone(),
            },
            crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional { name: None },
                typ: b_ref.clone(),
            },
        ],
        vec![
            crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional { name: None },
                typ: a_ref.clone(),
            },
            crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional {
                    name: Some(arcstr::literal!("arg0")),
                },
                typ: b_ref.clone(),
            },
        ],
    ] {
        let ft = Type::Fn(TypArc::new(FnType {
            args: TypSlice::from_iter(args),
            vargs: None,
            rtype: i64_ty.clone(),
            throws: Type::Bottom,
            explicit_throws: false,
            quantifiers: Arc::from_iter([]),
            bounds: TypSlice::from_iter([]),
            lambda_ids: Default::default(),
        }));
        let rewritten_ty = ft.rewrite_declared_args(&env).unwrap();
        let Type::Fn(ref rewritten) = rewritten_ty else {
            panic!("expected fn type");
        };
        assert_eq!(rewritten.quantifiers.len(), 2, "{:?}", rewritten.quantifiers);
        assert_ne!(rewritten.quantifiers[0], rewritten.quantifiers[1]);
        let Type::TVar(tv0) = &rewritten.args[0].typ else { panic!("expected tvar 0") };
        let Type::TVar(tv1) = &rewritten.args[1].typ else { panic!("expected tvar 1") };
        assert_ne!(tv0.name, tv1.name);
        assert!(!tv0.same_cell(tv1));
        let c0 = tv0.cell_above();
        let c1 = tv1.cell_above();
        assert_eq!(c0.len(), 1);
        assert_eq!(c1.len(), 1);
        let Type::Ref(tr0) = &c0[0] else { panic!("expected trait ref 0") };
        let Type::Ref(tr1) = &c1[0] else { panic!("expected trait ref 1") };
        assert_eq!(env.trait_of_ref(tr0), Some(ta.id));
        assert_eq!(env.trait_of_ref(tr1), Some(tb.id));
    }
}

#[test]
fn root_imports_snapshot_per_input_isolates_earlier_views() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let root = ModPath::root();
    let a = ModPath::from(["a"]);
    let b = ModPath::from(["b"]);
    let g = ModPath::from(["g"]);
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let bind_a =
        env.bind_variable(&a, "x", Type::Primitive(Typ::I64.into()), pos, ori.clone()).id;
    let bind_b = env
        .bind_variable(&b, "x", Type::Primitive(Typ::String.into()), pos, ori.clone())
        .id;
    let _bind_g = env
        .bind_variable(&g, "y", Type::Primitive(Typ::Bool.into()), pos, ori.clone())
        .id;
    let mk_imp = |scope: &ModPath| ImportEntry {
        scope: scope.clone(),
        name: "x".into(),
        keyword_anchored: false,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: Arc::new(AtomicBool::new(false)),
    };

    let o1 = env.enter_input();
    env.import(&root, "x", mk_imp(&a), true).unwrap();
    let view1 = env.lexical.clone();
    env.leave_input(o1);

    let o2 = env.enter_input();
    env.import(&root, "x", mk_imp(&b), true).unwrap();
    env.import_glob(&root, Glob::Module(g.clone()));
    assert_eq!(
        env.lookup_bind(&root, &ModPath::from(["x"])).unwrap().unwrap().1.id,
        bind_b
    );
    assert!(env.lookup_bind(&root, &ModPath::from(["y"])).unwrap().is_some());

    let mut old = env.clone();
    old.lexical = view1;
    assert_eq!(
        old.lookup_bind(&root, &ModPath::from(["x"])).unwrap().unwrap().1.id,
        bind_a
    );
    assert!(old.lookup_bind(&root, &ModPath::from(["y"])).unwrap().is_none());
    env.leave_input(o2);
}

#[test]
fn unrecord_trait_clears_impls_for_redeclared_trait() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let scope = ModPath::from(["m"]);
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let t1 = env
        .deftrait(
            &scope,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let im = Arc::new(ImplDef {
        trait_id: t1.id,
        trait_anchor: t1.anchor,
        scope: ModPath::root(),
        params: Arc::from_iter([]),
        target: Type::Primitive(Typ::I64.into()),
        methods: Map::default(),
        pos,
        ori: ori.clone(),
        declared: false,
        load: None,
    });
    env.register_impl(im).unwrap();
    assert!(env.find_impl(t1.id, &Type::Primitive(Typ::I64.into())).unwrap().is_some());

    env.unrecord_trait(&t1);
    env.lexical.traits.get_mut_cow(&scope).map(|m| m.remove_cow("T"));
    env.lexical.modules.remove_cow(&t1.path);
    assert!(env.impls.get(&t1.id).is_none());

    let t2 = env
        .deftrait(
            &scope,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_ne!(t1.id, t2.id);
    assert_ne!(t1.anchor, t2.anchor);
    assert!(env.find_impl(t2.id, &Type::Primitive(Typ::I64.into())).unwrap().is_none());
}

#[test]
fn kept_impls_isolated_by_trait_anchor_across_redeclaration() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let scope = ModPath::from(["m"]);
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let t1 = env
        .deftrait(
            &scope,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let m1_bind =
        env.bind_variable(&ModPath::from(["i1"]), "m", Type::Bottom, pos, ori.clone()).id;
    let im1 = Arc::new(ImplDef {
        trait_id: t1.id,
        trait_anchor: t1.anchor,
        scope: ModPath::from(["i1"]),
        params: Arc::from_iter([]),
        target: Type::Primitive(Typ::I64.into()),
        methods: Map::from_iter([(CompactString::from("m"), m1_bind)]),
        pos,
        ori: ori.clone(),
        declared: false,
        load: None,
    });
    env.register_impl(im1.clone()).unwrap();
    env.keep_impl(&im1, &[m1_bind]);
    env.unrecord_trait(&t1);
    env.lexical.traits.get_mut_cow(&scope).map(|m| m.remove_cow("T"));
    env.lexical.modules.remove_cow(&t1.path);

    let t2 = env
        .deftrait(
            &scope,
            &arcstr::literal!("T"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let m2_bind =
        env.bind_variable(&ModPath::from(["i2"]), "m", Type::Bottom, pos, ori.clone()).id;
    let im2 = Arc::new(ImplDef {
        trait_id: t2.id,
        trait_anchor: t2.anchor,
        scope: ModPath::from(["i2"]),
        params: Arc::from_iter([]),
        target: Type::Primitive(Typ::I64.into()),
        methods: Map::from_iter([(CompactString::from("m"), m2_bind)]),
        pos,
        ori: ori.clone(),
        declared: false,
        load: None,
    });
    env.register_impl(im2.clone()).unwrap();

    env.lexical.kept = Some(Arc::new(Set::from_iter([m1_bind])));
    let found = env.find_impl(t2.id, &Type::Primitive(Typ::I64.into())).unwrap().unwrap();
    assert_eq!(found.trait_anchor, t2.anchor);
    assert_eq!(found.methods.get("m"), Some(&m2_bind));
}

#[test]
fn bound_dispatchers_and_trait_of_binding_handle_spliced_anchors() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let scope = ModPath::from(["m"]);
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let iface = env
        .deftrait(
            &scope,
            &arcstr::literal!("Mk"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_eq!(env.trait_of_binding(iface.anchor, TraitDef::ANCHOR), Some(iface.id));

    // Simulate splicing the trait into the module body: a fresh anchor binding.
    env.lexical.traits.get_mut_cow(&scope).map(|m| m.remove_cow("Mk"));
    env.lexical.modules.remove_cow(&iface.path);
    let spliced = env
        .deftrait(
            &scope,
            &arcstr::literal!("Mk"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_ne!(iface.anchor, spliced.anchor);
    assert_eq!(env.trait_of_binding(spliced.anchor, TraitDef::ANCHOR), Some(iface.id));

    let tv = TVar::empty_named(arcstr::literal!("a"));
    let tr = Type::Ref(TypArc::new(TypeRef::synthetic(
        scope.clone(),
        ModPath::from(["Mk"]),
        TypSlice::from_iter([]),
    )));
    tr.seed_refs(&env);
    tv.add_cell_constraint(tr);
    let ft = FnType {
        args: TypSlice::from_iter([crate::typ::FnArgType {
            kind: crate::typ::FnArgKind::Positional { name: Some(arcstr::literal!("v")) },
            typ: Type::TVar(tv),
        }]),
        rtype: Type::Primitive(Typ::I64.into()),
        ..FnType::default()
    };
    let mut emitted = Vec::new();
    env.bound_dispatchers(&ft, &mut |id| emitted.push(id));
    assert!(emitted.contains(&spliced.anchor), "expected spliced anchor in {emitted:?}");
}

#[test]
fn heads_overlap_unifies_shared_vars_outside_bounds_solver() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let p_a = TVar::empty_named(arcstr::literal!("a"));
    let p_b = TVar::empty_named(arcstr::literal!("b"));
    let rep = Type::Tuple(TypSlice::from_iter([
        Type::TVar(p_a.clone()),
        Type::TVar(p_b.clone()),
    ]));
    let _ = env
        .deftype(
            &root,
            "Pair",
            Arc::from_iter([(p_a.name.clone(), None), (p_b.name.clone(), None)]),
            &TypeDefBody::Abstract(Some(rep)),
            true,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap();
    let shared_a = TVar::empty_named(arcstr::literal!("x"));
    let pair_same = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Pair"]),
        TypSlice::from_iter([Type::TVar(shared_a.clone()), Type::TVar(shared_a)]),
    )));
    let pair_diff = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Pair"]),
        TypSlice::from_iter([
            Type::Primitive(Typ::I64.into()),
            Type::Primitive(Typ::String.into()),
        ]),
    )));
    pair_same.seed_refs(&env);
    pair_diff.seed_refs(&env);
    assert!(!env.heads_overlap(&pair_same, &pair_diff).unwrap());
    let pair_eq = Type::Ref(TypArc::new(TypeRef::synthetic(
        root,
        ModPath::from(["Pair"]),
        TypSlice::from_iter([
            Type::Primitive(Typ::I64.into()),
            Type::Primitive(Typ::I64.into()),
        ]),
    )));
    pair_eq.seed_refs(&env);
    assert!(env.heads_overlap(&pair_same, &pair_eq).unwrap());
}

#[test]
fn ephemeral_abstract_prunes_dead_defs_and_dedups_inputs() {
    use netidx_value::Typ;
    let input = InputHold::default();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let mk_def = || {
        std::sync::Arc::new(ResolvedRef::new(
            ModPath::from(["#b0"]),
            pos,
            ori.clone(),
            Arc::from_iter([]),
            Type::Primitive(Typ::I64.into()),
        ))
    };
    let d0 = mk_def();
    let eph = EphemeralAbstract::new(
        AbstractId::from_inner(0x5a71_0000_0000_0099),
        "W",
        std::sync::Arc::downgrade(&d0),
        input.downgrade(),
    );
    drop(d0);
    for _ in 0..500 {
        let d = mk_def();
        eph.add_owner(std::sync::Arc::downgrade(&d), input.downgrade());
    }
    let live = mk_def();
    eph.add_owner(std::sync::Arc::downgrade(&live), input.downgrade());
    let owners = eph.owners.read();
    assert_eq!(owners.defs.len(), 1);
    assert_eq!(owners.inputs.len(), 1);
    drop(owners);
    assert!(eph.alive());
    drop(live);
    drop(input);
    assert!(!eph.alive());
}

#[test]
fn load_token_retire_reclaims_nested_module_load_places() {
    let mut env = Env::default();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let outer = LoadToken::new(
        None,
        ModPath::from(["m"]),
        arcstr::literal!("/m#1"),
        iter::empty(),
        BindId::new(),
    );
    env.lexical.load = env.lexical.load.with_own(outer.clone());
    let nested_top = ModPath::from(["m", "a"]);
    let nested_body = ModPath::from(["m", "#do0", "b"]);
    env.declare_module_site(&nested_body, &ori, pos);
    let k1 = env.load_key(&nested_top, &ori, pos);
    let k2 = env.load_key(&nested_body, &ori, pos);
    assert!(k1.contains("@/m#1"));
    assert!(k2.contains("@/m#1"));
    assert_eq!(env.block_types.0.read().module_loads.len(), 2);

    let (_, places) = outer.retire();
    assert_eq!(places.len(), 2);
    env.block_types.remove_module_loads(&places);
    assert!(env.block_types.0.read().module_loads.is_empty());
    assert!(env.block_types.0.read().module_load_owners.is_empty());
}

#[test]
fn abstract_rep_widest_respects_variance_and_predicate_bounds() {
    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let _sh = env
        .deftrait(
            &root,
            &arcstr::literal!("Sh"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();

    let a = TVar::empty_named(arcstr::literal!("a"));
    let b = TVar::empty_named(arcstr::literal!("b"));
    let rep_mut = AbstractRep {
        scope: root.clone(),
        name: arcstr::literal!("W"),
        params: Arc::from_iter([
            (a.name.clone(), None),
            (
                b.name.clone(),
                Some(Type::ByRef(
                    crate::typ::Mutability::Mut,
                    TypArc::new(Type::TVar(a)),
                )),
            ),
        ]),
        rep: Type::TVar(b),
        public: true,
        named: Arc::new(OnceLock::new()),
        ephemeral: None,
    };
    let w = rep_mut.widest(&env);
    assert_eq!(w[0], Type::Any);
    assert_eq!(w[1], Type::ByRef(crate::typ::Mutability::Shared, TypArc::new(Type::Any)));
    assert!(!rep_mut.widest_holds_each(&env));

    let c = TVar::empty_named(arcstr::literal!("c"));
    let sh_ref = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Sh"]),
        TypSlice::from_iter([]),
    )));
    sh_ref.seed_refs(&env);
    let rep_trait = AbstractRep {
        scope: root,
        name: arcstr::literal!("S"),
        params: Arc::from_iter([(c.name.clone(), Some(sh_ref))]),
        rep: Type::TVar(c),
        public: true,
        named: Arc::new(OnceLock::new()),
        ephemeral: None,
    };
    assert_eq!(rep_trait.widest(&env)[0], Type::Any);
    assert!(!rep_trait.widest_holds_each(&env));
}

#[test]
fn deftrait_rejects_supertrait_cycle_and_trait_extends_handles_diamond() {
    let mut env = Env::default();
    let d = ModPath::from(["d"]);
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let a = env
        .deftrait(
            &d,
            &arcstr::literal!("A"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    let b = env
        .deftrait(
            &root,
            &arcstr::literal!("B"),
            &[a.id],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    env.unrecord_trait(&a);
    env.lexical.traits.get_mut_cow(&d).map(|m| m.remove_cow("A"));
    env.lexical.modules.remove_cow(&a.path);

    let a2 = env
        .deftrait(
            &d,
            &arcstr::literal!("A"),
            &[b.id],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap();
    assert_ne!(a.id, a2.id);
    assert!(env.trait_extends(a2.id, b.id));
    assert!(env.trait_extends(a2.id, a.id));
    assert!(!env.trait_extends(b.id, a2.id));

    let self_id = TraitId::of(&d, "SelfCycle");
    let err = env
        .deftrait(
            &d,
            &arcstr::literal!("SelfCycle"),
            &[self_id],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap_err();
    assert!(format!("{err:#}").contains("supertrait cycle"), "{err:#}");

    // Deep diamond DAG resolves linearly without exponential blowup.
    let mut prev = vec![
        env.deftrait(
            &root,
            &arcstr::literal!("L0"),
            &[],
            false,
            iter::empty(),
            None,
            pos,
            ori.clone(),
        )
        .unwrap()
        .id,
    ];
    for i in 1..=32 {
        let n1: ArcStr = format!("L{i}_a").into();
        let n2: ArcStr = format!("L{i}_b").into();
        let t1 = env
            .deftrait(&root, &n1, &prev, false, iter::empty(), None, pos, ori.clone())
            .unwrap()
            .id;
        let t2 = env
            .deftrait(&root, &n2, &prev, false, iter::empty(), None, pos, ori.clone())
            .unwrap()
            .id;
        prev = vec![t1, t2];
    }
    let missing = TraitId::of(&root, "Missing");
    assert!(!env.trait_extends(prev[0], missing));
    assert!(env.trait_extends(prev[0], TraitId::of(&root, "L0")));
}

#[test]
fn rep_unchanged_rejects_changed_parameter_bounds() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let a = TVar::empty_named(arcstr::literal!("a"));
    let _ = env
        .deftype(
            &root,
            "Box",
            Arc::from_iter([(a.name.clone(), None)]),
            &TypeDefBody::Abstract(Some(Type::TVar(a))),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    env.lexical.typedefs.get_mut_cow(&root).map(|m| m.remove_cow("Box"));
    let b = TVar::empty_named(arcstr::literal!("b"));
    let res = env.deftype(
        &root,
        "Box",
        Arc::from_iter([(b.name.clone(), Some(Type::Primitive(Typ::I64.into())))]),
        &TypeDefBody::Abstract(Some(Type::TVar(b))),
        true,
        None,
        pos,
        pos,
        ori,
    );
    assert!(res.is_err(), "changing abstract parameter bound must be refused");
}

#[test]
fn self_beyond_receiver_checks_throws() {
    use netidx_value::Typ;
    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let self_tv = TVar::empty_named(arcstr::literal!("self"));
    let throws_fn = Type::Error(TypArc::new(Type::Fn(TypArc::new(FnType {
        args: TypSlice::from_iter([crate::typ::FnArgType {
            kind: crate::typ::FnArgKind::Positional { name: None },
            typ: Type::TVar(self_tv.clone()),
        }]),
        rtype: Type::Primitive(Typ::I64.into()),
        ..FnType::default()
    }))));
    let sig = TraitMethodSig {
        name: arcstr::literal!("m"),
        pos,
        typ: TypArc::new(FnType {
            args: TypSlice::from_iter([crate::typ::FnArgType {
                kind: crate::typ::FnArgKind::Positional {
                    name: Some(arcstr::literal!("self")),
                },
                typ: Type::TVar(self_tv),
            }]),
            rtype: Type::Primitive(Typ::I64.into()),
            throws: throws_fn,
            explicit_throws: true,
            ..FnType::default()
        }),
        self_index: Some(0),
        requires: Arc::from_iter([]),
    };
    let def = env
        .deftrait(
            &root,
            &arcstr::literal!("T"),
            &[],
            false,
            [sig].into_iter(),
            None,
            pos,
            ori,
        )
        .unwrap();
    assert!(def.self_beyond_receiver(&env).is_some());
}

#[test]
fn resolved_and_head_abstract_follow_alias_chains_with_cycle_guard() {
    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());
    let a = TVar::empty_named(arcstr::literal!("a"));
    let _ = env
        .deftype(
            &root,
            "Box",
            Arc::from_iter([(a.name.clone(), None)]),
            &TypeDefBody::Abstract(Some(Type::TVar(a))),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    let box_id = match env.lexical.typedefs.get(&root).unwrap().get("Box").unwrap().typ()
    {
        Type::Abstract { id, .. } => *id,
        _ => unreachable!(),
    };
    let id_p = TVar::empty_named(arcstr::literal!("x"));
    let _ = env
        .deftype(
            &root,
            "Id",
            Arc::from_iter([(id_p.name.clone(), None)]),
            &TypeDefBody::Alias(Type::TVar(id_p)),
            true,
            None,
            pos,
            pos,
            ori.clone(),
        )
        .unwrap();
    let al_p = TVar::empty_named(arcstr::literal!("y"));
    let box_ref = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Box"]),
        TypSlice::from_iter([Type::TVar(al_p.clone())]),
    )));
    let id_inner = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Id"]),
        TypSlice::from_iter([box_ref]),
    )));
    let id_outer = Type::Ref(TypArc::new(TypeRef::synthetic(
        root.clone(),
        ModPath::from(["Id"]),
        TypSlice::from_iter([id_inner]),
    )));
    let _ = env
        .deftype(
            &root,
            "Alias",
            Arc::from_iter([(al_p.name.clone(), None)]),
            &TypeDefBody::Alias(id_outer),
            true,
            None,
            pos,
            pos,
            ori,
        )
        .unwrap();
    let head = Type::Ref(TypArc::new(TypeRef::synthetic(
        root,
        ModPath::from(["Alias"]),
        TypSlice::from_iter([Type::TVar(TVar::empty_named(arcstr::literal!("q")))]),
    )));
    assert_eq!(env.head_abstract(&head), Some(box_id));
    head.seed_refs(&env);
    assert_eq!(head.resolved_abstract(), Some(box_id));
}

#[test]
fn missing_explicit_import_does_not_fall_through_to_outer_or_core() {
    let mut env = Env::default();
    let ori = Arc::new(Origin::unspecified(""));
    let pos = SourcePosition::NOWHERE;
    let root = ModPath::root();
    let core = ModPath::from(["core"]);
    let outer_blk = ModPath(root.append("#do1"));
    let inner_blk = ModPath(outer_blk.append("#do2"));
    let sub = ModPath::from(["sub"]);
    let m = ModPath::from(["m"]);
    env.lexical.modules.insert_cow(root.clone());
    env.lexical.modules.insert_cow(core.clone());
    env.lexical.modules.insert_cow(sub.clone());
    env.lexical.modules.insert_cow(m.clone());
    let core_max = env.bind_variable(&core, "max", Type::Bottom, pos, ori.clone()).id;
    let outer_v = env.bind_variable(&outer_blk, "v", Type::Bottom, pos, ori.clone()).id;
    let m_mod = env.bind_variable(&m, "sub", Type::Bottom, pos, ori.clone()).id;

    let entry = |scope: ModPath, name: &str, keyword_anchored: bool| ImportEntry {
        scope,
        name: name.into(),
        keyword_anchored,
        pos,
        ori: ori.clone(),
        name_at: pos,
        used: Default::default(),
    };
    // `use self::max` in inner_blk when `/` has no `max`: must NOT fall through to `/core::max`
    env.import(&inner_blk, "max", entry(root.clone(), "max", true), false).unwrap();
    // `use self::v` in inner_blk when `/` has no `v`: must NOT fall through to `outer_blk::v`
    env.import(&inner_blk, "v", entry(root.clone(), "v", true), false).unwrap();
    // `use super::sub` + `use m::*` in inner_blk where `/sub` IS a module (kind-miss in Value):
    // MUST still fall through to `use m::*` and find `m::sub`!
    env.import(&inner_blk, "sub", entry(root.clone(), "sub", true), false).unwrap();
    env.import_glob(&inner_blk, Glob::Module(m.clone()));

    assert_eq!(
        env.lookup_bind(&outer_blk, &ModPath::from(["max"])).unwrap().map(|(_, b)| b.id),
        Some(core_max)
    );
    assert_eq!(
        env.lookup_bind(&outer_blk, &ModPath::from(["v"])).unwrap().map(|(_, b)| b.id),
        Some(outer_v)
    );
    assert!(env.lookup_bind(&inner_blk, &ModPath::from(["max"])).unwrap().is_none());
    assert!(env.lookup_bind(&inner_blk, &ModPath::from(["v"])).unwrap().is_none());
    assert_eq!(
        env.lookup_bind(&inner_blk, &ModPath::from(["sub"])).unwrap().map(|(_, b)| b.id),
        Some(m_mod)
    );
}

#[test]
fn an_imported_view_ignores_scope_internal_imports_and_never_fabricates_modules() {
    let mut outside = Env::default();
    let blk = ModPath::from(["#do0"]);
    let kd = ModPath::from(["#do0", "kd"]);
    let kd_disp = ModPath::from(["#do0", "kd", "Disp"]);
    at(&mut outside, &blk, "x");
    let mut with_sig = outside.clone();
    with_sig.lexical.modules.insert_cow(kd.clone());
    with_sig.lexical.modules.insert_cow(kd_disp.clone());
    at(&mut with_sig, &kd_disp, "show");
    let ori = Arc::new(Origin::default());
    let pos = SourcePosition::default();
    with_sig
        .import(
            &kd,
            "show",
            ImportEntry {
                scope: kd_disp.clone(),
                name: "show".into(),
                keyword_anchored: false,
                pos,
                ori: ori.clone(),
                name_at: pos,
                used: Default::default(),
            },
            false,
        )
        .unwrap();
    with_sig.import_glob(&kd, Glob::Module(kd_disp.clone()));
    with_sig
        .import(
            &kd,
            "x",
            ImportEntry {
                scope: blk.clone(),
                name: "x".into(),
                keyword_anchored: true,
                pos,
                ori,
                name_at: pos,
                used: Default::default(),
            },
            false,
        )
        .unwrap();
    let view = outside.imported_view(&kd, with_sig.names.get(&kd), []);
    assert!(!view.lexical.modules.contains(&kd_disp));
    assert!(!view.lexical.modules.contains(&blk));
    assert!(view.lexical.binds.get(&blk).is_some_and(|v| v.get("x").is_some()));
}

#[test]
fn root_uses_do_not_pin_globs_or_installed_vecs_during_active_input() {
    let mut env = Env::default();
    let root = ModPath::root();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());

    let o1 = env.enter_input();
    for i in 0..256usize {
        let m = ModPath::from([format_compact!("m{i}")]);
        env.lexical.modules.insert_cow(m.clone());
        env.import_glob(&root, Glob::Module(m));
        env.record_use(
            &root,
            UseSite {
                pos: SourcePosition { line: (i + 1) as i32, column: 1 },
                ori: ori.clone(),
            },
        );
        let sn = env.names.get(&root).expect("root scope names");
        assert_eq!(
            Arc::strong_count(&sn.globs),
            1,
            "active input must not pin root globs at strong_count > 1 (i={i})"
        );
        assert_eq!(
            Arc::strong_count(&sn.installed),
            1,
            "active input must not pin root installed at strong_count > 1 (i={i})"
        );
    }
    let view1 = env.lexical.clone();
    env.leave_input(o1);

    let o2 = env.enter_input();
    let extra = ModPath::from(["extra"]);
    env.lexical.modules.insert_cow(extra.clone());
    at(&mut env, &extra, "only_in_input2");
    env.import_glob(&root, Glob::Module(extra));
    env.record_use(&root, UseSite { pos, ori });
    let sn = env.names.get(&root).expect("root scope names");
    assert_eq!(Arc::strong_count(&sn.globs), 1);
    assert_eq!(Arc::strong_count(&sn.installed), 1);
    assert!(
        env.lookup_bind(&root, &ModPath::from(["only_in_input2"])).unwrap().is_some()
    );

    let mut old = env.clone();
    old.lexical = view1;
    assert!(
        old.lookup_bind(&root, &ModPath::from(["only_in_input2"])).unwrap().is_none()
    );
    env.leave_input(o2);
}

#[test]
fn seed_typedef_refs_dirty_flag_and_clone_isolation() {
    let root = ModPath::root();
    let mut env = Env::default();
    let pos = SourcePosition::default();
    let ori = Arc::new(Origin::default());

    env.deftype(
        &root,
        "A",
        Arc::from_iter([]),
        &TypeDefBody::Alias(parse_type("i64").unwrap()),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    assert!(!env.lexical.typedefs_seeded.load(Ordering::Relaxed));
    env.seed_typedef_refs();
    assert!(env.lexical.typedefs_seeded.load(Ordering::Relaxed));

    // Defining a new typedef on a clone must dirty only that clone, leaving
    // the original's seeded flag intact.
    let mut fork = env.clone();
    fork.deftype(
        &root,
        "B",
        Arc::from_iter([]),
        &TypeDefBody::Alias(parse_type("A").unwrap()),
        true,
        None,
        pos,
        pos,
        ori.clone(),
    )
    .unwrap();
    assert!(env.lexical.typedefs_seeded.load(Ordering::Relaxed));
    assert!(!fork.lexical.typedefs_seeded.load(Ordering::Relaxed));
    fork.seed_typedef_refs();
    assert!(fork.lexical.typedefs_seeded.load(Ordering::Relaxed));
    assert!(
        fork.lexical
            .typedefs
            .get(&root)
            .unwrap()
            .get("B")
            .unwrap()
            .seeded
            .load(Ordering::Relaxed)
    );

    // Block-scoped typedef marks BlockTypes dirty until seeded.
    let block = ModPath::from([CompactString::const_new("#do1")]);
    let _ = env
        .deftype_in_block(
            &block,
            "Blk",
            Arc::from_iter([]),
            &TypeDefBody::Alias(parse_type("A").unwrap()),
            pos,
            pos,
            ori,
        )
        .unwrap();
    assert!(!env.lexical.typedefs_seeded.load(Ordering::Relaxed));
    env.seed_typedef_refs();
    assert!(env.lexical.typedefs_seeded.load(Ordering::Relaxed));
    assert!(
        env.lexical
            .typedefs
            .get(&block)
            .unwrap()
            .get("Blk")
            .unwrap()
            .seeded
            .load(Ordering::Relaxed)
    );

    // Removing an unseeded typedef from a clone and seeding the clone must not
    // mark the original env seeded while its copy still holds that typedef.
    let mut base = Env::default();
    let ori2 = Arc::new(Origin::default());
    base.deftype(
        &root,
        "Unseeded",
        Arc::from_iter([]),
        &TypeDefBody::Alias(parse_type("Missing").unwrap()),
        true,
        None,
        pos,
        pos,
        ori2,
    )
    .unwrap();
    assert!(!base.lexical.typedefs_seeded.load(Ordering::Relaxed));
    let mut trimmed = base.clone();
    trimmed.undeftype(&root, "Unseeded");
    trimmed.seed_typedef_refs();
    assert!(trimmed.lexical.typedefs_seeded.load(Ordering::Relaxed));
    assert!(!base.lexical.typedefs_seeded.load(Ordering::Relaxed));
    let iface = base.interface_view(&root, |_| true, |_| true, |_| false, |_| true);
    iface.seed_typedef_refs();
    assert!(iface.lexical.typedefs_seeded.load(Ordering::Relaxed));
    assert!(!base.lexical.typedefs_seeded.load(Ordering::Relaxed));
}
