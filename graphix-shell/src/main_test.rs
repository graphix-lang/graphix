use super::*;
use clap::CommandFactory;

#[test]
fn check_and_expand_help_describe_check_only_vs_build() {
    let help = Params::command().render_long_help().to_string();
    assert!(!help.contains("veryify"), "{help}");
    assert!(help.contains("check-only") && help.contains("--expand"), "{help}");
    assert!(help.contains("#[native]"), "{help}");
}

#[test]
fn fmt_subcommand_rejects_interface_with_files() {
    assert!(Params::try_parse_from(["graphix", "fmt", "--interface"]).is_ok());
    assert!(Params::try_parse_from(["graphix", "fmt", "--interface", "a.gx"]).is_err());
}

#[test]
fn local_resolver_flag_conflicts() {
    let parsed = Params::try_parse_from(["graphix", "--local-resolver"]).unwrap();
    assert!(parsed.netidx.local_resolver);
    assert!(
        Params::try_parse_from(["graphix", "--local-resolver", "--no-netidx"]).is_err()
    );
    assert!(
        Params::try_parse_from([
            "graphix",
            "--local-resolver",
            "--config",
            "/tmp/netidx.json",
        ])
        .is_err()
    );
}
