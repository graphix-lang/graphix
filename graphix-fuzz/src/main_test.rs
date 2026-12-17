use super::*;

#[tokio::test]
async fn all_leak_witnesses_compile() {
    for (name, prog) in LEAK_WITNESSES {
        if let Some(err) = graphix_fuzz::compile_program(prog, Mode::Interp).await {
            panic!("leak witness {name} refused: {err}");
        }
    }
}

#[test]
fn parse_mix_accepts_four_or_five_shares() {
    let four = parse_mix("50:25:25:10").unwrap();
    assert_eq!(four, [50.0, 25.0, 25.0, 10.0, 0.0]);
    let five = parse_mix(DEFAULT_MIX).unwrap();
    assert_eq!(five, [50.0, 25.0, 25.0, 10.0, 5.0]);
    assert!(parse_mix("50:25:25").is_err());
    assert!(parse_mix("50:25:25:10:5:1").is_err());
}
