use super::*;

#[test]
fn both_refusing_answers_the_checks_refusal() {
    let built = anyhow::anyhow!("the build's reason");
    let checked = verdicts_agree(Err(anyhow::anyhow!("the check's reason")), Err(&built));
    let refusal = checked.unwrap().expect("both refuse");
    assert!(refused("the check's reason")(Err(refusal)));
    assert!(verdicts_agree(Ok(()), Ok(())).unwrap().is_none());
}

#[test]
fn fixtures_prune_for_real_and_audited_in_each_engine() {
    if std::env::var_os("GRAPHIX_PRUNE").is_some() {
        return;
    }
    for prune in [PruneMode::On, PruneMode::Audit] {
        for node_walk in [true, false] {
            assert!(
                Mode::ALL
                    .iter()
                    .any(|m| m.node_walk() == node_walk && m.fixture_prune() == prune),
                "no {} mode runs fixtures under {prune:?}",
                if node_walk { "node-walk" } else { "jit" }
            )
        }
    }
}
