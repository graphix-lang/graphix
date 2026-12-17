use super::*;
use futures::FutureExt;

#[tokio::test]
async fn permit_pool_preserves_inflight_across_restart_and_resize() {
    let pool = PermitPool::new(1);
    let p1 = pool.acquire().await.unwrap();
    // Same-limit restart keeps the in-flight permit counted.
    pool.resize(1);
    assert!(pool.acquire().now_or_never().is_none());
    // Grow by 2: two more permits immediately available.
    pool.resize(3);
    let p2 = pool.acquire().await.unwrap();
    let p3 = pool.acquire().await.unwrap();
    assert!(pool.acquire().now_or_never().is_none());
    // Shrink to 1 while 3 are active: dropping 2 forgets them; only the 3rd frees one.
    pool.resize(1);
    drop(p1);
    assert!(pool.acquire().now_or_never().is_none());
    drop(p2);
    assert!(pool.acquire().now_or_never().is_none());
    drop(p3);
    let p4 = pool.acquire().now_or_never().flatten().expect("one permit available");
    assert!(pool.acquire().now_or_never().is_none());
    // Shrink to 1 -> 0? Test grow cancelling debt while active.
    pool.resize(2);
    let p5 = pool.acquire().now_or_never().flatten().expect("second permit");
    pool.resize(1);
    pool.resize(2);
    drop(p4);
    let p6 =
        pool.acquire().now_or_never().flatten().expect("cancelled debt returns permit");
    drop((p5, p6));
    assert_eq!(pool.sem.available_permits(), 2);
}
