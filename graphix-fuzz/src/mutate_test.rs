use super::*;

const PROG: &str =
    "{let a = i64:1; let b = {let c = i64:2; c + a}; let d = [a, b]; a + b}";

/// `sizes[i]` must be the extent of node `i` in the same preorder
/// `replace` and `statements` index by.
#[test]
fn sizes_are_preorder_extents() {
    let e = parse(PROG).unwrap();
    let nodes = preorder(&e);
    let sz = sizes(&e);
    assert_eq!(sz.len(), nodes.len());
    for (i, n) in nodes.iter().enumerate() {
        let sub = preorder(n);
        assert_eq!(sz[i], sub.len(), "size at {i}");
        for (k, s) in sub.iter().enumerate() {
            assert_eq!(s.to_string(), nodes[i + k].to_string(), "extent {i}+{k}");
        }
    }
}

#[test]
fn statement_targets_agree_with_drops() {
    let e = parse(PROG).unwrap();
    let nodes = preorder(&e);
    let stmts = statements(&e);
    assert_eq!(stmts.len(), 4 + 2); // outer block, inner block
    for (block, pos, stmt) in stmts {
        let ExprKind::Block { exprs } = &nodes[block].kind else {
            panic!("statement {stmt}'s block {block} is not a block")
        };
        assert_eq!(exprs[pos].to_string(), nodes[stmt].to_string());
        let mut want: Vec<String> = exprs.iter().map(|e| e.to_string()).collect();
        want.remove(pos);
        let after = preorder(&drop_statement(&e, block, pos));
        let ExprKind::Block { exprs } = &after[block].kind else { panic!() };
        let got: Vec<String> = exprs.iter().map(|e| e.to_string()).collect();
        assert_eq!(got, want);
    }
}

#[test]
fn items_round_trip() {
    let src = "let a: i64 = i64:1;\nlet b = |x: i64| -> i64 x + a;\nb(a)";
    let e = parse_items(src).unwrap();
    assert!(matches!(&e.kind, ExprKind::Block { exprs } if exprs.len() == 3));
    assert!(parse_items(&render_items(&e)).is_some());
    // a section renders bare: no block braces
    assert!(!render_items(&e).starts_with('{'));
    let dropped = render_items(&drop_statement(&e, 0, 1));
    assert!(!dropped.contains("|x: i64|"));
    assert!(parse_items(&dropped).is_some());
}

#[test]
fn reductions_cover_every_node() {
    let e = parse(PROG).unwrap();
    assert_eq!(reductions_all(&e).len(), preorder(&e).len());
}

#[test]
fn wrap_position_produces_parseable_definition_wrappers() {
    let e = parse(PROG).unwrap();
    let mut rng = Rng::new(7);
    let mut seen = [false; 3];
    for _ in 0..64 {
        let kind = try_wrap_position(&e, &mut rng).expect("value expr wraps");
        let text = Expr::new(kind, e.pos).to_string();
        assert!(parse(&text).is_some(), "wrapper failed to reparse: {text}");
        if text.contains("#tm_d") {
            seen[0] = true;
        } else if text.contains("tm_b") {
            seen[2] = true;
        } else if text.contains("tm_x") {
            seen[1] = true;
        }
    }
    assert!(seen.iter().all(|&s| s), "missing wrapper kind: {seen:?}");
    let bind = parse_items("let x = i64:1; x").unwrap();
    let ExprKind::Block { exprs } = &bind.kind else { panic!() };
    assert!(try_wrap_position(&exprs[0], &mut rng).is_none());
}
