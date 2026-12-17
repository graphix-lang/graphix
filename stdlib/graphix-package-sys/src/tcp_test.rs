use super::*;
use graphix_package_core::EvalCachedAsync;

#[test]
fn tcp_connect_is_cancel_safe() {
    assert!(<__sys_tcp_connect_ev as EvalCachedAsync>::CANCEL_SAFE);
}
