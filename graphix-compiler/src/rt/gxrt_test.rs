use super::*;

fn reader() -> Reader {
    Reader { root: ExprId::new(), boundary: None, late: true, read: None }
}

fn joined(pairs: &[(BindId, BindId)], read_at: u64) -> VarAliases {
    VarAliases::new(pairs.iter().copied().collect(), read_at)
}

fn reads(rt: &GXRt, id: BindId) -> Vec<(Reader, u32)> {
    rt.by_ref
        .get(&id)
        .into_iter()
        .flat_map(Readers::iter)
        .map(|(r, n)| (r.clone(), n))
        .collect()
}

#[test]
fn readers_follow_a_binding_out_of_its_variable() {
    let mut rt = GXRt::new();
    let (inner, outer) = (BindId::new(), BindId::new());
    let (through, direct) = (reader(), reader());
    rt.set_var_aliases(joined(&[(inner, outer)], 1));
    rt.ref_var(inner, through.clone());
    rt.ref_var(inner, through.clone());
    rt.ref_var(outer, direct.clone());
    assert_eq!(reads(&rt, inner), []);
    let var = rt.var_of(outer);
    for r in [&through, &direct] {
        rt.late(var, TagValue::fired(Value::I64(1)), r.clone())
    }
    rt.set_var(inner, Value::I64(2));
    rt.set_var(outer, Value::I64(3));
    // a table read before the runtime's own names nothing anew
    rt.set_var_aliases(joined(&[], 0));
    assert_eq!(rt.var_of(inner), var);
    assert_eq!(rt.waiting_writes(&outer), 2);
    rt.set_var_aliases(joined(&[], 2));
    assert_eq!(rt.var_of(inner).id(), inner);
    assert_eq!((rt.waiting_writes(&outer), rt.waiting_writes(&inner)), (1, 1));
    rt.forget_writes(inner);
    assert_eq!((rt.waiting_writes(&outer), rt.waiting_writes(&inner)), (1, 0));
    assert_eq!(reads(&rt, inner), [(through.clone(), 2)]);
    assert_eq!(reads(&rt, outer), [(direct.clone(), 1)]);
    assert!(rt.alias_reads.is_empty());
    let owed: Vec<_> = rt.late.iter().map(|(id, _, r)| (*id, r.clone())).collect();
    assert_eq!(owed, [(inner, through.clone()), (outer, direct.clone())]);
    rt.unref_var(inner, through.clone());
    rt.unref_var(inner, through);
    rt.unref_var(outer, direct);
    assert!(rt.by_ref.is_empty());
}

#[test]
fn waiting_seq_tracks_barriers_across_levels_and_moves() {
    let mut w = Waiting::<i64>::default();
    let (a, b, alias) = (BindId::new(), BindId::new(), BindId::new());
    assert!(!w.has_at_or_before(0));
    w.push(a, 1, Via::Write);
    w.push(a, 2, Via::Write);
    w.push_level(b, b, 10, |_| true);
    let barrier = w.seq();
    assert!(w.has_at_or_before(barrier));
    // replacing a level keeps its sequence number under the barrier
    w.push_level(b, b, 20, |_| true);
    let mut out = Vec::new();
    w.take(&mut out);
    // second write to `a` is still waiting under `barrier`
    assert!(w.has_at_or_before(barrier));
    // a later write after the barrier does not block it once `a`'s second write lands
    w.push_from(a, alias, 3, Via::Write);
    let later = w.seq();
    assert!(later > barrier);
    w.take(&mut out);
    assert!(!w.has_at_or_before(barrier));
    assert!(w.has_at_or_before(later));
    // moving a write out of an alias keeps its sequence number
    w.move_from(&a, &alias);
    assert!(!w.has_at_or_before(barrier));
    assert!(w.has_at_or_before(later));
    w.take(&mut out);
    assert!(!w.has_at_or_before(later));
}

#[test]
fn notify_set_marks_boundary_and_parks_outside_program_cycle() {
    let mut rt = GXRt::new();
    rt.cycle = 7;
    let id = BindId::new();
    let root = ExprId::new();
    let boundary = BoundaryRef::new(None);
    let reader =
        Reader { root, boundary: Some(boundary.clone()), read: None, late: true };
    rt.ref_var(id, reader);
    assert!(!boundary.marked(7));

    // Outside a program cycle (`in_program_cycle == false`): marks immediately AND parks.
    rt.notify_set(rt.var_of(id));
    assert!(boundary.marked(7));
    assert!(rt.updated.contains_key(&root));
    assert_eq!(rt.parked_boundaries.len(), 1);
    assert_eq!(rt.parked_boundaries[0].0, root);

    // Inside a program cycle (`in_program_cycle == true`): marks without parking.
    rt.parked_boundaries.clear();
    rt.cycle = 8;
    rt.in_program_cycle = true;
    rt.notify_set(rt.var_of(id));
    assert!(boundary.marked(8));
    assert!(rt.parked_boundaries.is_empty());
}
