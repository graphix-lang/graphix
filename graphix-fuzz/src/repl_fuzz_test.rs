use super::*;

#[test]
fn repl_session_render_round_trips() {
    for sess in curated_sessions() {
        let text = sess.render();
        let back = ReplSession::parse(&text).expect("parse rendered session");
        assert_eq!(back, sess, "{text}");
    }
}

#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn curated_and_seeded_repl_sessions_agree() {
    let budget = Duration::from_secs(30);
    for sess in curated_sessions() {
        let finding = check_repl_session(&sess, budget)
            .await
            .unwrap_or_else(|e| panic!("harness error on {}: {e}", sess.name));
        assert!(
            finding.is_none(),
            "curated REPL finding on {}: {:?}\n{}",
            sess.name,
            finding,
            sess.render()
        );
    }
    let mut rng = mutate::Rng::new(1);
    for _ in 0..15 {
        let sess = gen_repl_session(&mut rng);
        let finding = check_repl_session(&sess, budget)
            .await
            .unwrap_or_else(|e| panic!("harness error on {}: {e}", sess.name));
        assert!(
            finding.is_none(),
            "seeded REPL finding on {}: {:?}\n{}",
            sess.name,
            finding,
            sess.render()
        );
    }
}
