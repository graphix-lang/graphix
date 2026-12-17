use super::*;
use graphix_compiler::ExecState;
use graphix_compiler::rt::GXRt;

#[test]
fn error_values_have_stable_context_text() {
    let error = anyhow!("inner").context("outer");
    assert_eq!(error_value(error), Value::error(literal!("outer: inner")));
}

#[tokio::test]
async fn publish_timeout_defaults_to_finite_duration() {
    let mut unseeded = GXRt::new_state().unwrap();
    let st = NetState::get(&mut unseeded.view());
    assert_eq!(st.0.publish_timeout, DEFAULT_PUBLISH_TIMEOUT);
    assert!(st.0.publish_timeout > Duration::ZERO);

    let mut seeded_none = GXRt::new_state().unwrap();
    seeded_none.view().libstate.set(NetTimeouts { publish: None });
    let st = NetState::get(&mut seeded_none.view());
    assert_eq!(st.0.publish_timeout, DEFAULT_PUBLISH_TIMEOUT);

    let mut seeded_some = GXRt::new_state().unwrap();
    let custom = Duration::from_secs(7);
    seeded_some.view().libstate.set(NetTimeouts { publish: Some(custom) });
    let st = NetState::get(&mut seeded_some.view());
    assert_eq!(st.0.publish_timeout, custom);
}

#[tokio::test]
async fn dropping_state_stops_idle_flusher() {
    let mut ctx = GXRt::new_state().unwrap();
    let state = NetState::get(&mut ctx.view());
    let pending = Arc::downgrade(&state.0.pending_publish_batch);
    drop(state);
    drop(ctx);
    time::timeout(Duration::from_secs(1), async {
        while pending.upgrade().is_some() {
            task::yield_now().await;
        }
    })
    .await
    .expect("the flusher outlived its NetState");
}

/// A reply settles its call only while that call is in flight under
/// its id: one replaced or aborted after its reply was sent answers
/// aborted, an abort of an id not in flight does nothing, and a site
/// abandons only its own calls.
#[tokio::test]
async fn an_answer_settles_only_its_own_call() {
    let mut ctx = GXRt::new_state().unwrap();
    let state = NetState::get(&mut ctx.view());
    let (site, other) = (BindId::new(), BindId::new());
    let id = RpcId::new();
    let call = |ctx: &mut ExecState, site, id| {
        state.start_call(&mut ctx.view(), site, id, std::future::pending());
        state.0.rpc_calls.lock().by_id[&id].call.serial
    };
    let answer = |id, serial, v| RpcAnswer { id, serial, reply: Some(Value::I64(v)) };
    let replaced = call(&mut ctx, site, id);
    let current = call(&mut ctx, site, id);
    assert_eq!(state.settle_call(answer(id, replaced, 1)), None);
    assert_eq!(state.settle_call(answer(id, current, 2)), Some(Value::I64(2)));
    assert_eq!(state.settle_call(answer(id, current, 2)), None);
    let aborted = call(&mut ctx, site, id);
    state.abort_call(id);
    state.abort_call(id);
    assert_eq!(state.settle_call(answer(id, aborted, 3)), None);
    let kept = RpcId::new();
    let mine = call(&mut ctx, site, id);
    let theirs = call(&mut ctx, other, kept);
    state.abandon_calls(site);
    assert_eq!(state.settle_call(answer(id, mine, 4)), None);
    assert_eq!(state.settle_call(answer(kept, theirs, 5)), Some(Value::I64(5)));
}

/// A site's sleep or delete visits its own calls in flight, not every
/// call the runtime has.
#[tokio::test]
async fn abandoning_visits_only_the_sites_calls() {
    let mut ctx = GXRt::new_state().unwrap();
    let state = NetState::get(&mut ctx.view());
    let site = BindId::new();
    for _ in 0..100 {
        let (other, id) = (BindId::new(), RpcId::new());
        state.start_call(&mut ctx.view(), other, id, std::future::pending());
    }
    let shared = RpcId::new();
    state.start_call(&mut ctx.view(), BindId::new(), shared, std::future::pending());
    state.start_call(&mut ctx.view(), site, shared, std::future::pending());
    state.start_call(&mut ctx.view(), site, RpcId::new(), std::future::pending());
    assert_eq!(state.abandon_calls(site), 2);
    assert_eq!(state.abandon_calls(site), 0);
    let calls = state.0.rpc_calls.lock();
    assert_eq!(calls.visited, 2);
    assert_eq!(calls.by_id.len(), 100);
}

/// Settling or aborting a site's calls in any order keeps each call's
/// slot in its site's list, so the site's abandon visits exactly the
/// calls still in flight.
#[tokio::test]
async fn a_sites_list_follows_its_calls_out_of_order() {
    let mut ctx = GXRt::new_state().unwrap();
    let state = NetState::get(&mut ctx.view());
    let site = BindId::new();
    let ids: [RpcId; 5] = std::array::from_fn(|_| RpcId::new());
    for id in ids {
        state.start_call(&mut ctx.view(), site, id, std::future::pending());
    }
    let settle = |id| {
        let serial = state.0.rpc_calls.lock().by_id[&id].call.serial;
        state.settle_call(RpcAnswer { id, serial, reply: Some(Value::I64(0)) })
    };
    assert_eq!(settle(ids[0]), Some(Value::I64(0)));
    state.abort_call(ids[3]);
    assert_eq!(settle(ids[4]), Some(Value::I64(0)));
    {
        let calls = state.0.rpc_calls.lock();
        for (id, held) in calls.by_id.iter() {
            assert_eq!(calls.by_site[&held.call.site][held.slot], *id);
        }
    }
    assert_eq!(state.abandon_calls(site), 2);
    let calls = state.0.rpc_calls.lock();
    assert_eq!(calls.visited, 2);
    assert!(calls.by_id.is_empty());
}

#[tokio::test]
async fn obsolete_requests_release_their_futures() {
    for replace in [false, true] {
        let mut ctx = GXRt::new_state().unwrap();
        let state = NetState::get(&mut ctx.view());
        let id = BindId::new();
        let resource = Arc::new(());
        let held = Arc::downgrade(&resource);
        state.spawn_request(&mut ctx.view(), id, async move {
            let _resource = resource;
            std::future::pending::<Value>().await
        });
        if replace {
            state.spawn_request(&mut ctx.view(), id, std::future::ready(Value::Null));
        } else {
            state.stop_request(id);
        }
        time::timeout(Duration::from_secs(1), async {
            while held.upgrade().is_some() {
                task::yield_now().await;
            }
        })
        .await
        .expect("obsolete request retained its resource");
    }
}
