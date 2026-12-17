use super::*;

#[test]
fn owner_sddl_restricts_to_user_sid() {
    let sid: Vec<u16> = "S-1-5-21-100-200-300-1001".encode_utf16().collect();
    let wide = owner_sddl_wide(&sid);
    assert_eq!(wide.last(), Some(&0));
    let text = String::from_utf16(&wide[..wide.len() - 1]).unwrap();
    assert_eq!(text, "D:P(A;;GA;;;S-1-5-21-100-200-300-1001)");
}

#[test]
fn pipe_marker_naming() {
    let name = pipe_marker_name(4242);
    assert_eq!(name.as_str(), "debug-4242.pipe");
    assert!(is_pipe_marker(&name));
    assert!(!is_pipe_marker("debug-4242.sock"));
    assert!(!is_pipe_marker("other.pipe"));
}
