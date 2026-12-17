use crate::{files, generate::gen_program, mutate::Rng};

/// `name` as a whole name somewhere in `text`.
fn names(text: &str, name: &str) -> bool {
    let part = |c: char| c.is_alphanumeric() || c == '_' || c == ':';
    text.match_indices(name).any(|(i, _)| {
        !text[..i].ends_with(part) && !text[i + name.len()..].starts_with(part)
    })
}

/// Every main-scope item import is read after it, and a road-0
/// header names only the earlier modules its module reads.
#[test]
fn imports_are_read() {
    let mut rng = Rng::new(1234);
    let (mut imports, mut headers) = (0, 0);
    for _ in 0..300 {
        let prog = gen_program(&mut rng);
        let (main, sections) = files::split(&prog).unwrap();
        for (at, _) in main.match_indices("use m") {
            let end = main[at..].find(';').map_or(main.len(), |e| at + e);
            let stmt = &main[at..end];
            // a generated module is `m` and its index; `use map` is a
            // dynamic module's grant
            if !stmt["use m".len()..].starts_with(|c: char| c.is_ascii_digit()) {
                continue;
            }
            let name = match stmt.split_once(" as ") {
                Some((_, alias)) => alias,
                None => stmt.rsplit("::").next().unwrap(),
            };
            if name != "*" {
                imports += 1;
                assert!(names(&main[end..], name), "`{stmt}` is never read: {prog}");
            }
        }
        for (file, text) in &sections {
            let Some((list, _)) =
                text.strip_prefix("use super::{").and_then(|t| t.split_once("};"))
            else {
                continue;
            };
            let stem = file.split('.').next();
            let module: String = sections
                .iter()
                .filter(|(f, _)| f.split('.').next() == stem)
                .map(|(_, t)| t.as_str())
                .collect();
            for m in list.split(", ") {
                headers += 1;
                assert!(
                    module.contains(&format!("{m}::")),
                    "{file} imports {m} and never reads it: {prog}"
                );
            }
        }
    }
    assert!(imports >= 20 && headers >= 20, "{imports} imports, {headers} headers");
}

/// Wave 4 module and dynamic-module extensions (cross-module select,
/// parameterized `B<'a>` `Cast`/`Eq`/`Ord`, 2-hop alias trait targets,
/// constructor labeled traits, dynamic `sig` opaque/forward typedefs)
/// typecheck and agree across modes.
#[tokio::test(flavor = "multi_thread", worker_threads = 2)]
async fn wave4_module_and_dyn_templates_check_and_run() {
    use super::*;
    use crate::{check, check_only};
    use std::time::Duration;

    let timeout = Duration::from_secs(60);
    let mut rng = Rng::new(0x40d5);
    let mut cfg = GenCfg::default();
    cfg.p_abstract = 1.0;
    cfg.p_bare_module = 0.2;
    let (mut saw_xsel, mut saw_bcast, mut saw_alias, mut saw_ctr, mut saw_dyntd) =
        (0, 0, 0, 0, 0);
    for _ in 0..16 {
        let mut ctx = GenCtx::new();
        let mut stats = GenStats::default();
        let mut files = Vec::new();
        let mut stmts = Vec::new();
        for idx in 0..2 {
            let m = gen_module(&mut ctx, &mut rng, &cfg, &mut stats, idx);
            files.extend(m.files);
            stmts.extend(m.stmts);
        }
        stmts.extend(gen_dynamic_module(&mut ctx, &mut rng, &cfg, &mut stats, 0));
        saw_xsel += stats.cross_module_select as usize;
        saw_bcast += stats.param_abstract_cast as usize;
        saw_alias += stats.alias_trait_target as usize;
        saw_ctr += stats.ctor_labeled_trait as usize;
        saw_dyntd += stats.dyn_sig_typedef as usize;
        let body = format!("{{ {}; i64:0 }}", stmts.join("; "));
        let prog = files::render(&body, &files);
        if let Err(e) = check_only(&prog, timeout).await {
            panic!("module template check_only failed: {e}\n{prog}");
        }
        if let Some(d) = check(&prog, timeout).await {
            panic!("module template diverged: {d:?}\n{prog}");
        }
    }
    assert!(saw_xsel >= 4, "cross_module_select: {saw_xsel}");
    assert!(saw_bcast >= 4, "param_abstract_cast: {saw_bcast}");
    assert!(saw_alias >= 4, "alias_trait_target: {saw_alias}");
    assert!(saw_ctr >= 4, "ctor_labeled_trait: {saw_ctr}");
    assert!(saw_dyntd >= 2, "dyn_sig_typedef: {saw_dyntd}");
}
