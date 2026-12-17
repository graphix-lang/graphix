use super::*;
use clap::Parser;

#[derive(Parser)]
struct Wrapper {
    #[command(flatten)]
    fmt: Args,
}

#[test]
fn interface_flag_conflicts_with_files() {
    assert!(Wrapper::try_parse_from(["fmt", "--interface"]).is_ok());
    assert!(Wrapper::try_parse_from(["fmt", "a.gx"]).is_ok());
    assert!(Wrapper::try_parse_from(["fmt", "--interface", "a.gx"]).is_err());
    assert!(Wrapper::try_parse_from(["fmt", "--interface", "--stdout", "a.gx"]).is_err());
}

fn run_args(files: Vec<PathBuf>) -> Args {
    Args {
        files,
        check: false,
        stdout: false,
        interface: false,
        width: None,
        indent: None,
    }
}

#[test]
fn refuses_readonly_file() {
    let dir = tempfile::tempdir().unwrap();
    let path = dir.path().join("ro.gx");
    let original = "let  x=1;\nx\n";
    fs::write(&path, original).unwrap();
    let mut perms = fs::metadata(&path).unwrap().permissions();
    perms.set_readonly(true);
    fs::set_permissions(&path, perms).unwrap();
    let err = run(run_args(vec![path.clone()])).unwrap_err();
    assert!(err.to_string().contains("could not be formatted"), "{err:#}");
    assert_eq!(fs::read_to_string(&path).unwrap(), original);
    let mut perms = fs::metadata(&path).unwrap().permissions();
    #[cfg(unix)]
    {
        use std::os::unix::fs::PermissionsExt;
        perms.set_mode(0o644);
    }
    #[cfg(not(unix))]
    perms.set_readonly(false);
    let _ = fs::set_permissions(&path, perms);
}

#[cfg(unix)]
#[test]
fn hard_link_writes_in_place_keeping_inode() {
    use std::os::unix::fs::MetadataExt;
    let dir = tempfile::tempdir().unwrap();
    let a = dir.path().join("a.gx");
    let b = dir.path().join("hard.gx");
    fs::write(&a, "let  x=1;\nx\n").unwrap();
    fs::hard_link(&a, &b).unwrap();
    let ino = fs::metadata(&a).unwrap().ino();
    run(run_args(vec![a.clone()])).unwrap();
    assert_eq!(fs::metadata(&a).unwrap().ino(), ino);
    assert_eq!(fs::metadata(&b).unwrap().ino(), ino);
    assert_eq!(fs::read_to_string(&a).unwrap(), "let x = 1;\nx\n");
    assert_eq!(fs::read_to_string(&b).unwrap(), "let x = 1;\nx\n");
}

#[cfg(unix)]
#[test]
fn symlink_stays_a_symlink() {
    let dir = tempfile::tempdir().unwrap();
    let target = dir.path().join("target.gx");
    let link = dir.path().join("link.gx");
    fs::write(&target, "let  x=1;\nx\n").unwrap();
    std::os::unix::fs::symlink(&target, &link).unwrap();
    run(run_args(vec![link.clone()])).unwrap();
    assert!(fs::symlink_metadata(&link).unwrap().file_type().is_symlink());
    assert_eq!(fs::read_to_string(&target).unwrap(), "let x = 1;\nx\n");
}
