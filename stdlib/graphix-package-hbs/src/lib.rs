#![doc(
    html_logo_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg",
    html_favicon_url = "https://graphix-lang.github.io/graphix/graphix-icon.svg"
)]
use anyhow::{Result, anyhow};
use arcstr::ArcStr;
use compact_str::format_compact;
use graphix_compiler::{
    env::Env,
    typ::{FnType, NakedPrefix, Type},
};
use graphix_derive::builtin;
use graphix_package_core::{FastMemo, Form, Shape, shape};
use graphix_package_json::JsonView;
use handlebars::{
    Context, Handlebars, Helper, HelperDef, HelperResult, Output, RenderContext,
    RenderErrorReason, Renderable, StringOutput,
    template::{Parameter, Template, TemplateElement},
};
use netidx_derive::IntoValue;
use netidx_value::Value;
use std::{
    cell::{Cell, RefCell},
    iter, mem,
    rc::Rc,
    slice,
};

type PartialList = Vec<(ArcStr, ArcStr)>;

/// Resolve `partials` (a struct, map, or null) into `(name, text)` pairs
/// before touching the template cache so no Graphix hook runs under the cache
/// borrow.
fn resolve_partials(
    env: &Env,
    typ: Option<&Type>,
    partials: &Value,
) -> std::result::Result<PartialList, String> {
    if *partials == Value::Null {
        return Ok(Vec::new());
    }
    match shape(env, typ, partials, Form::Template).map_err(|e| format!("{e}"))?.0 {
        Shape::Object(entries, _) => {
            let mut out = Vec::with_capacity(entries.len());
            for (name, tmpl, _) in entries.iter() {
                let Value::String(tmpl) = tmpl else {
                    return Err(format!(
                        "partial values must be strings, got {}",
                        NakedPrefix(tmpl)
                    ));
                };
                out.push((name.clone(), tmpl.clone()));
            }
            Ok(out)
        }
        Shape::Seq(_) | Shape::Pairs(_) | Shape::Leaf(_) => Err(format!(
            "partials must be a struct, map, or null, got {}",
            NakedPrefix(partials)
        )),
    }
}

struct Compiled {
    registry: Handlebars<'static>,
    main: Template,
}

thread_local! {
    static TEMPLATES: RefCell<FastMemo<(ArcStr, bool, PartialList), Rc<Compiled>>> =
        RefCell::new(FastMemo::new(16));
}

/// How deep blocks and partial expansions may nest while a template
/// renders, each a level of handlebars' recursion. Nothing else bounds a
/// cycle of partials (handlebars refuses only a partial naming itself),
/// and one would recurse until the stack overflows.
const MAX_RENDER_DEPTH: usize = 128;

/// How deep a template's or partial's text may nest its blocks and
/// subexpressions: rendering, cloning and dropping a template recurse once
/// per level.
const MAX_BLOCK_DEPTH: usize = 64;

/// The stack a template's compile takes beyond what its nesting does.
const STACK_BASE: usize = 256 * 1024;

/// The stack a template's compile may take per bracket in its text, at
/// most one per level it nests: twice what the deepest per-bracket shape,
/// a run of subexpressions, measures.
const STACK_PER_BRACKET: usize = 4 * 1024;

/// Maximum parser nesting (open handlebars blocks + inline `(`/ `[`/`{`
/// inside tags) accepted before refusing without growing the stack.
const MAX_PARSER_NESTING: usize = 512;

/// Hard upper bound on stack growth requested from `stacker::maybe_grow`.
const MAX_STACK_GROW: usize = 4 * 1024 * 1024;

/// The block helper every block and partial expansion is wrapped in: it
/// counts the levels in progress and refuses one past
/// [`MAX_RENDER_DEPTH`].
const DEPTH_HELPER: &str = "__gx_render_depth";

thread_local! {
    static RENDER_DEPTH: Cell<usize> = const { Cell::new(0) };
}

/// `text` compiled as the template `name`, refused when its blocks and
/// subexpressions nest deeper than [`MAX_BLOCK_DEPTH`]. Parsing, building
/// and dropping a template recurse once per bracket a level opens, so all
/// three run on a stack sized by the brackets in `text`.
fn compile(name: &str, text: &str) -> std::result::Result<Template, String> {
    // handlebars' compile is quadratic in the text (UPSTREAM.md): a text
    // surely too deep is refused before it
    if surely_deeper(text, MAX_BLOCK_DEPTH) {
        return Err(format!(
            "blocks and subexpressions nest more than {MAX_BLOCK_DEPTH} deep"
        ));
    }
    // XCR gemini for gemini: [bug/high] `compile` counts every `'{'`, `'['`, and `'('`
    // byte across the entire template—including plain literal text outside handlebars
    // tags—and requests `STACK_BASE + brackets * STACK_PER_BRACKET` contiguous stack
    // bytes from `stacker::maybe_grow` with unchecked arithmetic and no cap. A plain 2
    // MB template containing two million `'('` bytes asks `stacker` to mmap ~8 GiB of
    // contiguous stack, panicking `graphix-runtime` inside `stacker`'s
    // `mmap_stack_restore_guard` assertion instead of rendering or returning a
    // catchable `HbsError`; `surely_deeper` also returns `false` on triple-stash or raw
    // blocks before the quadratic parser runs. Count only actual handlebars
    // tag/subexpression nesting (not literal text brackets), cap the
    // `stacker::maybe_grow` request with saturating/checked arithmetic, and return an
    // `HbsError` if parser nesting exceeds the bound. probe:
    // design/review-2026-12-12/repro/x-panics-hbs-stack-oom.gx (x-panics-05)
    // 2026-12-13 gemini: Added raw-block and triple-stash support to surely_deeper,
    // replaced naive literal-byte bracket counting with linear tag_parser_nesting
    // (MAX_PARSER_NESTING = 512) refusing excessive tag/unclosed nesting before
    // parser/stacker, and capped stacker::maybe_grow with saturating arithmetic at
    // MAX_STACK_GROW = 4 MiB. Pins: graphix-package-hbs
    // test::{two_million_literal_parens_renders_without_stack_oom,unclosed_tag_excessive_nesting_returns_hbs_error,a_deep_text_the_scan_leaves_is_refused_by_the_compile,generated_templates_are_refused_only_where_the_build_is},
    // graphix-tests
    // lang::cr_w2e::{hbs_two_million_literal_parens_renders,hbs_unclosed_excessive_nesting_returns_hbs_error}.
    let nesting = tag_parser_nesting(text)?;
    let stack = STACK_BASE
        .saturating_add(nesting.saturating_mul(STACK_PER_BRACKET))
        .min(MAX_STACK_GROW);
    stacker::maybe_grow(stack, stack, || {
        let t = Template::compile_with_name(text, name.to_owned())
            .map_err(|e| format!("{e}"))?;
        match nests_within(&t.elements, MAX_BLOCK_DEPTH) {
            true => Ok(t),
            false => Err(format!(
                "blocks and subexpressions nest more than {MAX_BLOCK_DEPTH} deep"
            )),
        }
    })
}

fn is_hbs_symbol(c: u8) -> bool {
    c.is_ascii_alphanumeric() || b"-_$:".contains(&c) || c >= 0x80
}

/// Skip a raw block's `raw_block_text` and `raw_block_end` (`{{{{/~?id~?}}}}`)
/// starting immediately after `raw_block_start`'s closing `}}}}`. Returns the byte
/// index right after `raw_block_end` when well-formed.
fn skip_raw_block_body_and_end(b: &[u8], mut k: usize) -> Option<usize> {
    let at = |i: usize, s: &[u8]| b.get(i..).is_some_and(|t| t.starts_with(s));
    while k < b.len() {
        if b[k] == b'\\' {
            let run = b[k..].iter().take_while(|c| **c == b'\\').count();
            if run == 1 && at(k + 1, b"{{") {
                k += 3 + if at(k + 3, b"{{") { 2 } else { 0 };
                continue;
            }
            k += run;
            continue;
        }
        if at(k, b"{{{{") {
            break;
        }
        k += 1;
    }
    if !at(k, b"{{{{") {
        return None;
    }
    k += 4;
    if at(k, b"~") {
        k += 1;
    }
    while b.get(k).is_some_and(u8::is_ascii_whitespace) {
        k += 1;
    }
    if b.get(k) != Some(&b'/') {
        return None;
    }
    k += 1;
    while b.get(k).is_some_and(u8::is_ascii_whitespace) {
        k += 1;
    }
    while b.get(k).is_some_and(|c| is_hbs_symbol(*c)) {
        k += 1;
    }
    while b.get(k).is_some_and(u8::is_ascii_whitespace) {
        k += 1;
    }
    if at(k, b"~") {
        k += 1;
    }
    at(k, b"}}}}").then_some(k + 4)
}

#[derive(Clone, Copy)]
enum CloseDelim {
    Double,
    TripleLegacy,
    TripleStd,
    Quad,
}

/// Scan the closing delimiter of a handlebars tag starting at `k` (with brace depth 0).
fn match_close_delim(b: &[u8], k: usize, delim: CloseDelim) -> Option<usize> {
    let at = |i: usize, s: &[u8]| b.get(i..).is_some_and(|t| t.starts_with(s));
    match delim {
        CloseDelim::Double => at(k, b"}}").then_some(k + 2),
        CloseDelim::TripleLegacy => at(k, b"}}}").then_some(k + 3),
        CloseDelim::Quad => at(k, b"}}}}").then_some(k + 4),
        CloseDelim::TripleStd => {
            if b.get(k) != Some(&b'}') {
                return None;
            }
            let mut m = k + 1;
            while b.get(m).is_some_and(u8::is_ascii_whitespace) {
                m += 1;
            }
            if at(m, b"~") {
                m += 1;
                while b.get(m).is_some_and(u8::is_ascii_whitespace) {
                    m += 1;
                }
            }
            at(m, b"}}").then_some(m + 2)
        }
    }
}

/// Linear scan bounding parser recursion depth inside handlebars tags (blocks +
/// subexpressions/array/object literals). Plain literal text, comments, escapes,
/// and raw block bodies contribute 0 nesting; excessive nesting (including
/// unclosed tags) returns an error before `stacker::maybe_grow` runs.
fn tag_parser_nesting(text: &str) -> std::result::Result<usize, String> {
    let b = text.as_bytes();
    let at = |i: usize, s: &[u8]| b.get(i..).is_some_and(|t| t.starts_with(s));
    let too_deep =
        || format!("blocks and subexpressions nest more than {MAX_BLOCK_DEPTH} deep");
    let mut block_depth = 0usize;
    let mut max_nesting = 0usize;
    let mut i = 0;
    while i < b.len() {
        if b[i] == b'\\' {
            let run = b[i..].iter().take_while(|c| **c == b'\\').count();
            if !at(i + run, b"{{") {
                i += run;
                continue;
            }
            if run == 1 {
                i += 3 + if at(i + 3, b"{{") { 2 } else { 0 };
                continue;
            }
            i += run;
        }
        if !at(i, b"{{") {
            i += 1;
            continue;
        }
        let (delim, is_raw, j) = if at(i, b"{{{{") {
            let mut j = i + 4;
            if at(j, b"~") {
                j += 1;
            }
            (CloseDelim::Quad, true, j)
        } else if at(i, b"{{{") {
            let mut j = i + 3;
            if at(j, b"~") {
                j += 1;
            }
            (CloseDelim::TripleLegacy, false, j)
        } else {
            let mut j = i + 2;
            if at(j, b"~") {
                j += 1;
            }
            if at(j, b"!") {
                let close: &[u8] = if at(j, b"!--") { b"--}}" } else { b"}}" };
                match b[j..].windows(close.len()).position(|w| w == close) {
                    Some(end) => {
                        i = j + end + close.len();
                        continue;
                    }
                    None => break,
                }
            }
            let mut ws = j;
            while b.get(ws).is_some_and(u8::is_ascii_whitespace) {
                ws += 1;
            }
            if b.get(ws) == Some(&b'{') {
                (CloseDelim::TripleStd, false, ws + 1)
            } else {
                (CloseDelim::Double, false, j)
            }
        };
        let block_delta: isize = if is_raw {
            0
        } else {
            match b.get(j) {
                Some(b'#') => 1,
                Some(b'/') => -1,
                Some(b'^') => {
                    let rest = b[j + 1..].iter().position(|c| !c.is_ascii_whitespace());
                    match rest.map(|k| b[j + 1 + k]) {
                        Some(b'~' | b'}') | None => 0,
                        Some(_) => 1,
                    }
                }
                Some(_)
                    if at(j, b"else")
                        && !b.get(j + 4).is_some_and(|c| is_hbs_symbol(*c)) =>
                {
                    let rest = b[j + 4..].iter().position(|c| !c.is_ascii_whitespace());
                    match rest.map(|k| b[j + 4 + k]) {
                        Some(b'~' | b'}') | None => 0,
                        Some(_) => 1,
                    }
                }
                _ => 0,
            }
        };
        if block_delta > 0 {
            block_depth = block_depth.saturating_add(1);
            max_nesting = max_nesting.max(block_depth);
            if max_nesting > MAX_PARSER_NESTING {
                return Err(too_deep());
            }
        }
        let tag_start = j;
        let mut inline_depth = 0usize;
        let mut braces = 0usize;
        let mut k = j;
        let end = loop {
            match b.get(k) {
                None => break None,
                Some(b'}') if braces == 0 => {
                    if let Some(end) = match_close_delim(b, k, delim) {
                        break Some(end);
                    }
                    k += 1;
                }
                Some(b'}') => {
                    braces -= 1;
                    inline_depth = inline_depth.saturating_sub(1);
                    k += 1;
                }
                Some(q @ (b'"' | b'\'')) => {
                    k += 1;
                    while let Some(c) = b.get(k) {
                        if *c == b'\\' {
                            k += 2;
                        } else if c == q {
                            k += 1;
                            break;
                        } else {
                            k += 1;
                        }
                    }
                }
                Some(b'[') if k > tag_start && matches!(b[k - 1], b'.' | b'/') => {
                    match b[k + 1..].iter().position(|&c| c == b']') {
                        Some(close) => k += close + 2,
                        None => break None,
                    }
                }
                Some(b'(' | b'[') => {
                    inline_depth += 1;
                    max_nesting =
                        max_nesting.max(block_depth.saturating_add(inline_depth));
                    if max_nesting > MAX_PARSER_NESTING {
                        return Err(too_deep());
                    }
                    k += 1;
                }
                Some(b'{') => {
                    braces += 1;
                    inline_depth += 1;
                    max_nesting =
                        max_nesting.max(block_depth.saturating_add(inline_depth));
                    if max_nesting > MAX_PARSER_NESTING {
                        return Err(too_deep());
                    }
                    k += 1;
                }
                Some(b')' | b']') => {
                    inline_depth = inline_depth.saturating_sub(1);
                    k += 1;
                }
                Some(_) => k += 1,
            }
        };
        if block_delta < 0 {
            block_depth = block_depth.saturating_sub(1);
        }
        let Some(end) = end else { break };
        if is_raw {
            max_nesting = max_nesting.max(block_depth.saturating_add(1));
            if max_nesting > MAX_PARSER_NESTING {
                return Err(too_deep());
            }
            match skip_raw_block_body_and_end(b, end) {
                Some(after) => i = after,
                None => break,
            }
        } else {
            i = end;
        }
    }
    Ok(max_nesting)
}

/// Whether `text`'s template, as handlebars would build it, surely nests its
/// blocks and subexpressions deeper than [`nests_within`] admits for `max`: an
/// element (a tag, or text that is not blank) or a subexpression stands more
/// than `max` levels in. The scan reads handlebars' grammar (its
/// `grammar.pest`: escapes, comments, raw blocks, triple-stash tags, string
/// literals and path keys in a tag) and counts only levels the built template
/// has, a block's (`{{#`, `{{{{`) and each `else` chain link's; where it cannot
/// be sure what the grammar reads (`else` run into a name, a quote in a path
/// key, malformed/unclosed tags) it answers false, and the compile measures.
fn surely_deeper(text: &str, max: usize) -> bool {
    let b = text.as_bytes();
    let at = |i: usize, s: &[u8]| b.get(i..).is_some_and(|t| t.starts_with(s));
    let symbol = |c: u8| c.is_ascii_alphanumeric() || b"-_$:".contains(&c) || c >= 0x80;
    // the chain links each open block has taken, innermost last
    let mut links: Vec<usize> = Vec::new();
    let mut depth = 0usize;
    let mut i = 0;
    while i < b.len() {
        if b[i] == b'\\' {
            let run = b[i..].iter().take_while(|c| **c == b'\\').count();
            if !at(i + run, b"{{") {
                i += run;
                continue;
            }
            if run == 1 {
                // an escaped mustache is text: `\{{`, and a second `{{`
                if depth > max {
                    return true;
                }
                i += 3 + if at(i + 3, b"{{") { 2 } else { 0 };
                continue;
            }
            // a run of two or more is text, and the mustache after it a tag
            i += run;
        }
        if !at(i, b"{{") {
            if depth > max && !b[i].is_ascii_whitespace() {
                return true;
            }
            i += 1;
            continue;
        }
        if at(i, b"{{{{") {
            let mut j = i + 4;
            if at(j, b"~") {
                j += 1;
            }
            let (mut parens, mut deepest, mut braces) = (0usize, 0usize, 0usize);
            let mut k = j;
            let header_end = loop {
                match b.get(k) {
                    None => return false,
                    Some(b'}') if braces == 0 && at(k, b"}}}}") => break k + 4,
                    Some(b'}') if braces > 0 => {
                        braces -= 1;
                        k += 1;
                    }
                    Some(b'{') => {
                        braces += 1;
                        k += 1;
                    }
                    Some(q @ (b'"' | b'\'')) => {
                        k += 1;
                        loop {
                            match b.get(k) {
                                None => return false,
                                Some(b'\\') => k += 2,
                                Some(c) if c == q => break,
                                Some(_) => k += 1,
                            }
                        }
                        k += 1;
                    }
                    Some(b'[') => {
                        let Some(close) = b[k..].iter().position(|c| *c == b']') else {
                            return false;
                        };
                        if b[k..k + close].iter().any(|c| *c == b'"' || *c == b'\'') {
                            return false;
                        }
                        k += close + 1;
                    }
                    Some(b'(') => {
                        parens += 1;
                        deepest = deepest.max(parens);
                        k += 1;
                    }
                    Some(b')') => {
                        parens = parens.saturating_sub(1);
                        k += 1;
                    }
                    Some(_) => k += 1,
                }
            };
            if depth + deepest > max {
                return true;
            }
            let Some(after) = skip_raw_block_body_and_end(b, header_end) else {
                return false;
            };
            if depth + 1 > max {
                return true;
            }
            i = after;
            continue;
        }
        let (delim, j) = if at(i, b"{{{") {
            let mut j = i + 3;
            if at(j, b"~") {
                j += 1;
            }
            (CloseDelim::TripleLegacy, j)
        } else {
            let mut j = i + 2;
            if at(j, b"~") {
                j += 1;
            }
            if at(j, b"!") {
                let close: &[u8] = if at(j, b"!--") { b"--}}" } else { b"}}" };
                let Some(end) = b[j..].windows(close.len()).position(|w| w == close)
                else {
                    return false;
                };
                if depth > max {
                    return true;
                }
                i = j + end + close.len();
                continue;
            }
            let mut ws = j;
            while b.get(ws).is_some_and(u8::is_ascii_whitespace) {
                ws += 1;
            }
            if b.get(ws) == Some(&b'{') {
                (CloseDelim::TripleStd, ws + 1)
            } else {
                (CloseDelim::Double, j)
            }
        };
        enum Kind {
            Open,
            Close,
            Chain,
            Else,
            Plain,
        }
        let kind = match delim {
            CloseDelim::TripleLegacy | CloseDelim::TripleStd => Kind::Plain,
            CloseDelim::Quad => unreachable!(),
            CloseDelim::Double => match b.get(j) {
                None => return false,
                Some(b'#') => Kind::Open,
                Some(b'/') => Kind::Close,
                Some(b'^') => {
                    let rest = b[j + 1..].iter().position(|c| !c.is_ascii_whitespace());
                    match rest.map(|k| b[j + 1 + k]) {
                        Some(b'~' | b'}') | None => Kind::Else,
                        Some(_) => Kind::Chain,
                    }
                }
                Some(_) if at(j, b"else") => match b.get(j + 4) {
                    Some(c) if symbol(*c) => return false,
                    _ => {
                        let rest =
                            b[j + 4..].iter().position(|c| !c.is_ascii_whitespace());
                        match rest.map(|k| b[j + 4 + k]) {
                            Some(b'~' | b'}') | None => Kind::Else,
                            Some(_) => Kind::Chain,
                        }
                    }
                },
                Some(_) => Kind::Plain,
            },
        };
        // the tag's end, and how deep its subexpressions nest
        let (mut parens, mut deepest, mut braces) = (0usize, 0usize, 0usize);
        let mut k = j;
        let end = loop {
            match b.get(k) {
                None => return false,
                Some(b'}') if braces == 0 => {
                    if let Some(end) = match_close_delim(b, k, delim) {
                        break end;
                    }
                    k += 1;
                }
                Some(b'}') => {
                    braces -= 1;
                    k += 1;
                }
                Some(b'{') => {
                    braces += 1;
                    k += 1;
                }
                Some(q @ (b'"' | b'\'')) => {
                    k += 1;
                    loop {
                        match b.get(k) {
                            None => return false,
                            Some(b'\\') => k += 2,
                            Some(c) if c == q => break,
                            Some(_) => k += 1,
                        }
                    }
                    k += 1;
                }
                Some(b'[') => {
                    let Some(close) = b[k..].iter().position(|c| *c == b']') else {
                        return false;
                    };
                    if b[k..k + close].iter().any(|c| *c == b'"' || *c == b'\'') {
                        return false;
                    }
                    k += close + 1;
                }
                Some(b'(') => {
                    parens += 1;
                    deepest = deepest.max(parens);
                    k += 1;
                }
                Some(b')') => {
                    parens = parens.saturating_sub(1);
                    k += 1;
                }
                Some(_) => k += 1,
            }
        };
        if !matches!(kind, Kind::Close | Kind::Else) && depth + deepest > max {
            return true;
        }
        match kind {
            Kind::Open => {
                links.push(0);
                depth += 1;
            }
            Kind::Chain => {
                let Some(l) = links.last_mut() else { return false };
                *l += 1;
                depth += 1;
            }
            Kind::Close => {
                let Some(l) = links.pop() else { return false };
                depth = depth.saturating_sub(1 + l);
            }
            Kind::Else | Kind::Plain => (),
        }
        i = end;
    }
    false
}

/// Whether the blocks and subexpressions in `elements` nest at most
/// `budget` deep: a block's template and inverse, and a subexpression,
/// are each a level.
fn nests_within(elements: &[TemplateElement], budget: usize) -> bool {
    use TemplateElement::*;
    let below =
        |elements: &[TemplateElement]| budget > 0 && nests_within(elements, budget - 1);
    elements.iter().all(|el| {
        let (name, params, hash, templates) = match el {
            Expression(h) | HtmlExpression(h) | HelperBlock(h) => {
                (&h.name, &h.params, &h.hash, [h.template.as_ref(), h.inverse.as_ref()])
            }
            DecoratorExpression(d)
            | DecoratorBlock(d)
            | PartialExpression(d)
            | PartialBlock(d) => {
                (&d.name, &d.params, &d.hash, [d.template.as_ref(), None])
            }
            _ => return true,
        };
        iter::once(name).chain(params).chain(hash.values()).all(|p| match p {
            Parameter::Subexpression(s) => below(slice::from_ref(&*s.element)),
            _ => true,
        }) && templates.into_iter().flatten().all(|t| below(&t.elements))
    })
}

struct RenderDepth;

impl HelperDef for RenderDepth {
    fn call<'reg: 'rc, 'rc>(
        &self,
        h: &Helper<'rc>,
        r: &'reg Handlebars<'reg>,
        ctx: &'rc Context,
        rc: &mut RenderContext<'reg, 'rc>,
        out: &mut dyn Output,
    ) -> HelperResult {
        let depth = RENDER_DEPTH.with(|d| d.replace(d.get() + 1)) + 1;
        let res = match h.template() {
            _ if depth > MAX_RENDER_DEPTH => Err(RenderErrorReason::Other(format!(
                "templates nest more than {MAX_RENDER_DEPTH} deep"
            ))
            .into()),
            Some(t) => t.render(r, ctx, rc, out),
            None => Ok(()),
        };
        RENDER_DEPTH.with(|d| d.set(depth - 1));
        res
    }
}

/// Wrap every block and partial expansion in `t`, nested templates and
/// inline partials included, in a [`DEPTH_HELPER`] block like `block`.
fn bound_nesting(t: &mut Template, block: &TemplateElement) {
    let Template { elements, mapping, .. } = t;
    for (i, el) in elements.iter_mut().enumerate() {
        match el {
            TemplateElement::PartialExpression(_) => (),
            TemplateElement::PartialBlock(d) | TemplateElement::DecoratorBlock(d) => {
                if let Some(t) = &mut d.template {
                    bound_nesting(t, block)
                }
            }
            TemplateElement::HelperBlock(h) => {
                for t in [&mut h.template, &mut h.inverse].into_iter().flatten() {
                    bound_nesting(t, block)
                }
            }
            _ => continue,
        }
        if let TemplateElement::DecoratorBlock(_) = el {
            continue;
        }
        let mut wrapper = block.clone();
        if let TemplateElement::HelperBlock(h) = &mut wrapper {
            let mut inner = Template::default();
            inner
                .elements
                .push(mem::replace(el, TemplateElement::Comment(String::new())));
            inner.mapping.extend(mapping.get(i).cloned());
            h.template = Some(inner);
        }
        *el = wrapper;
    }
}

/// Register `text` as the template `name`, compiled by [`compile`] with
/// every block and partial expansion bounded by [`bound_nesting`].
fn register(
    registry: &mut Handlebars<'static>,
    block: &TemplateElement,
    name: &str,
    text: &str,
) -> std::result::Result<(), String> {
    let mut t = compile(name, text)?;
    bound_nesting(&mut t, block);
    registry.register_template(name, t);
    Ok(())
}

fn build_compiled(
    strict: bool,
    partials: &[(ArcStr, ArcStr)],
    template: &str,
) -> Result<Compiled> {
    let mut registry = Handlebars::new();
    registry.set_strict_mode(strict);
    let block =
        Template::compile(&format!("{{{{#{DEPTH_HELPER}}}}}{{{{/{DEPTH_HELPER}}}}}"))?
            .elements
            .pop()
            .ok_or_else(|| anyhow!("the partial depth helper did not compile"))?;
    for (name, text) in partials {
        register(&mut registry, &block, name.as_str(), text.as_str())
            .map_err(|e| anyhow!("{e}"))?;
    }
    let mut main = compile("main", template).map_err(|e| anyhow!("{e}"))?;
    bound_nesting(&mut main, &block);
    registry.register_helper(DEPTH_HELPER, Box::new(RenderDepth));
    Ok(Compiled { registry, main })
}

#[derive(Debug, IntoValue)]
#[value(shape = "graphix_compiler::rep::GraphixShape")]
enum HbsError {
    HbsError(ArcStr),
}

impl From<anyhow::Error> for HbsError {
    fn from(e: anyhow::Error) -> Self {
        Self::HbsError(format_compact!("{e}").as_str().into())
    }
}

impl From<serde_json::Error> for HbsError {
    fn from(e: serde_json::Error) -> Self {
        Self::HbsError(format_compact!("{e}").as_str().into())
    }
}

impl From<handlebars::RenderError> for HbsError {
    fn from(e: handlebars::RenderError) -> Self {
        Self::HbsError(format_compact!("{e}").as_str().into())
    }
}

#[builtin(typed, cached)]
fn hbs_render(
    env: &Env,
    ft: &FnType,
    strict: bool,
    partials: &Value,
    template: &ArcStr,
    data: &Value,
) -> std::result::Result<ArcStr, HbsError> {
    use crate::sig::hbs_render::index as a;
    let data_type = ft.args.get(a::data).map(|a| &a.typ);
    // handlebars renders from a JSON tree, built here once
    let view = JsonView::new(env, data_type, data, Form::Template);
    let json_data = match serde_json::to_value(view)? {
        j @ handlebars::JsonValue::Object(_) => j,
        _ => {
            return Err(HbsError::HbsError(
                format_compact!(
                    "the data must be a struct or a map, not {}",
                    NakedPrefix(data)
                )
                .as_str()
                .into(),
            ));
        }
    };
    let partials_type = ft.args.get(a::partials).map(|a| &a.typ);
    let resolved_partials = resolve_partials(env, partials_type, partials)
        .map_err(|e| HbsError::HbsError(ArcStr::from(e)))?;
    let key = (template.clone(), strict, resolved_partials);
    let compiled = TEMPLATES.with(|c| {
        c.borrow_mut().with(
            &key,
            || build_compiled(strict, &key.2, template).map(Rc::new),
            Rc::clone,
        )
    })?;
    let ctx = Context::wraps(&json_data)?;
    let mut rc = RenderContext::new(None);
    let mut out = StringOutput::new();
    compiled.main.render(&compiled.registry, &ctx, &mut rc, &mut out)?;
    let rendered = out
        .into_string()
        .map_err(|e| HbsError::HbsError(format_compact!("{e}").as_str().into()))?;
    Ok(ArcStr::from(rendered))
}

graphix_derive::defpackage! {
    builtins => [
        hbs_render,
    ],
}

#[cfg(test)]
mod test {
    use super::*;

    /// Whether handlebars' build of `text` nests within `max`, `None` where
    /// it does not compile.
    fn built_within(text: &str, max: usize) -> Option<bool> {
        let t = Template::compile_with_name(text, "t".to_owned()).ok()?;
        Some(nests_within(&t.elements, max))
    }

    /// The scan refuses only what the built template refuses.
    fn agrees(text: &str, max: usize) {
        if surely_deeper(text, max) {
            assert_eq!(built_within(text, max), Some(false), "max {max}: {text}");
        }
    }

    #[test]
    fn nested_blocks_and_chains_are_counted_exactly() {
        let nest =
            |k: usize| format!("{}x{}", "{{#if a}}".repeat(k), "{{/if}}".repeat(k));
        let chain =
            |k: usize| format!("{{{{#if a}}}}x{}{{{{/if}}}}", "{{else if a}}y".repeat(k));
        let sub = |k: usize| {
            format!("{{{{x {}a{}}}}}", "(lookup ".repeat(k), " \"b\")".repeat(k))
        };
        for k in 0..8 {
            for max in 0..6 {
                for text in [nest(k), chain(k), sub(k)] {
                    let refused = built_within(&text, max) == Some(false);
                    assert_eq!(surely_deeper(&text, max), refused, "max {max}: {text}");
                }
            }
        }
        assert!(!surely_deeper(&nest(64), MAX_BLOCK_DEPTH));
        assert!(surely_deeper(&nest(65), MAX_BLOCK_DEPTH));
        assert!(surely_deeper(&nest(5000), MAX_BLOCK_DEPTH));
    }

    #[test]
    fn what_the_grammar_reads_as_text_counts_no_level() {
        let three = "{{#if a}}{{#if a}}{{#if a}}";
        for text in [
            format!("{{{{!-- {three} --}}}}x"),
            format!("{{{{! {three} }}}}x"),
            format!("{{{{lookup this \"{three}\"}}}}"),
            format!("{{{{lookup this '{three}'}}}}"),
            format!("{{{{x.[{three}]}}}}"),
            format!("\\{three}x"),
            "\\{{{{#if a}}\\{{{{#if a}}\\{{{{#if a}}x".to_owned(),
            "{{#if a}}{{else}}{{else}}x{{/if}}".to_owned(),
            "{{#if a}}{{^}}x{{/if}}".to_owned(),
        ] {
            assert!(!surely_deeper(&text, 2), "{text}");
            agrees(&text, 2);
        }
    }

    /// Raw blocks and triple-stash tags no longer disable `surely_deeper`, and
    /// an unrecognized construct the scan still leaves to `compile` is refused
    /// cleanly without stack overflow.
    #[test]
    fn a_deep_text_the_scan_leaves_is_refused_by_the_compile() {
        let k = 5000;
        let raw_deep = format!(
            "{{{{{{{{raw}}}}}}}}{{{{{{{{/raw}}}}}}}}{}x{}",
            "{{#if a}}".repeat(k),
            "{{/if}}".repeat(k)
        );
        assert!(surely_deeper(&raw_deep, MAX_BLOCK_DEPTH));
        let triple_deep =
            format!("{{{{{{x}}}}}}{}x{}", "{{#if a}}".repeat(k), "{{/if}}".repeat(k));
        assert!(surely_deeper(&triple_deep, MAX_BLOCK_DEPTH));

        // A quoted path key (`{{x.["a"]}}`) triggers the conservative fallback in
        // `surely_deeper`, leaving depth 80 to `compile` / `nests_within`.
        let fallback = format!(
            "{{{{x.[\"a\"]}}}}{}x{}",
            "{{#if a}}".repeat(80),
            "{{/if}}".repeat(80)
        );
        assert!(!surely_deeper(&fallback, MAX_BLOCK_DEPTH));
        let refused = compile("t", &fallback).err();
        assert!(
            refused.as_deref().is_some_and(|e| e.contains("nest more than 64 deep")),
            "{refused:?}"
        );
    }

    #[test]
    fn two_million_literal_parens_renders_without_stack_oom() {
        let text = "(".repeat(2_000_000);
        assert_eq!(tag_parser_nesting(&text), Ok(0));
        let t = compile("t", &text).expect("plain literal text must compile");
        let mut hbs = Handlebars::new();
        hbs.register_template("t", t);
        let out = hbs.render("t", &serde_json::json!({})).expect("render");
        assert_eq!(out.len(), 2_000_000);
    }

    #[test]
    fn unclosed_tag_excessive_nesting_returns_hbs_error() {
        for bad in [
            format!("{{{{{}", "(".repeat(2000)),
            "{".repeat(2_000_000),
            "{{#if a}}".repeat(600),
        ] {
            let err = compile("t", &bad).unwrap_err();
            assert!(err.contains("nest more than 64 deep"), "unexpected err: {err}");
        }
    }

    /// A balanced template of `depth` levels at most, from the pieces the
    /// scan reads, drawn by `next`.
    fn template(next: &mut impl FnMut(usize) -> usize, depth: usize, out: &mut String) {
        for _ in 0..next(4) {
            match next(if depth == 0 { 13 } else { 17 }) {
                0 => out.push('x'),
                1 => out.push_str(" \n"),
                2 => out.push_str("{{x}}"),
                3 => {
                    let k = next(4);
                    out.push_str(&format!(
                        "{{{{~x {}a{}~}}}}",
                        "(lookup ".repeat(k),
                        " \"b\")".repeat(k)
                    ))
                }
                4 => out.push_str("{{!-- {{#if a}}{{/if}} }} --}}"),
                5 => out.push_str("{{! {{#if a}} }}"),
                6 => out.push_str("{{lookup this \"}}{{#if a}}\" 'x}}'}}"),
                7 => out.push_str("{{x.[}}{{#if a}}]}}"),
                8 => out.push_str("\\{{#if a}}"),
                9 => out.push_str("\\\\{{x}}"),
                10 => out.push_str("{{{x}}}"),
                11 => {
                    let k = next(3);
                    out.push_str(&format!(
                        "{{{{~{{x {}a{}}}~}}}}",
                        "(lookup ".repeat(k),
                        " \"b\")".repeat(k)
                    ))
                }
                12 => out.push_str("{{{{raw}}}}a \\{{{{raw}}}} b{{{{/raw}}}}"),
                13 | 14 => {
                    out.push_str("{{~#if a}}");
                    template(next, depth - 1, out);
                    for _ in 0..next(3) {
                        out.push_str("{{else if b~}}");
                        template(next, depth - 1, out);
                    }
                    if next(2) == 0 {
                        out.push_str("{{else}}");
                        template(next, depth - 1, out);
                    }
                    out.push_str("{{/if}}");
                }
                15 => {
                    out.push_str("{{#> p}}");
                    template(next, depth - 1, out);
                    out.push_str("{{/p}}");
                }
                _ => {
                    out.push_str("{{#*inline \"q\"}}");
                    template(next, depth - 1, out);
                    out.push_str("{{/inline}}");
                }
            }
        }
    }

    #[test]
    fn generated_templates_are_refused_only_where_the_build_is() {
        let mut state: u64 = 0x9e3779b97f4a7c15;
        let mut next = |n: usize| {
            state ^= state << 13;
            state ^= state >> 7;
            state ^= state << 17;
            (state % n as u64) as usize
        };
        let (mut refused, mut compiled) = (0, 0);
        for _ in 0..2000 {
            let mut text = String::new();
            template(&mut next, 5, &mut text);
            if built_within(&text, 0).is_none() {
                continue;
            }
            compiled += 1;
            for max in 0..5 {
                agrees(&text, max);
                refused += surely_deeper(&text, max) as usize;
            }
        }
        assert!(
            compiled > 1500 && refused > 1000,
            "{compiled} compiled, {refused} refused"
        );
    }

    graphix_package_core::run!(
        partial_named_main_renders_without_collision,
        r#"hbs::render(#partials: {main: "from-main-{{x}}"}, "<{{> main}}>", {x: 42})$"#,
        graphix_package_core::testing::is(Value::String(arcstr::literal!("<from-main-42>")));
        graphix_package_core::testing::FuseExpect::None
    );

    graphix_package_core::run!(
        reentrant_render_in_cast_hook_does_not_panic,
        r#"{
            type P = Abstract<{p: string}>;
            impl Cast for P {
                let to_value = |x| {
                    let s = hbs::render("{{a}}", {a: x.0.p})$;
                    {p: s}
                }
            };
            hbs::render(#partials: P({p: "inner"}), "<{{> p}}>", {a: 1})$
        }"#,
        graphix_package_core::testing::is(Value::String(arcstr::literal!("<inner>")));
        graphix_package_core::testing::FuseExpect::None
    );

    graphix_package_core::run!(
        reentrant_render_in_eq_hash_hook_does_not_panic,
        r#"{
            type W = Abstract<i64>;
            impl Cast for W {};
            impl Eq for W {
                let eq = |a, b| a.0 == b.0;
                let hash = |w| hbs::render("inner", {a: w.0})
            };
            let warm = hbs::render("warm", {a: 1})$;
            let r = hbs::render(#partials: {p: warm ~ W(1)}, "outer", {a: 1});
            (warm, is_err(r))
        }"#,
        |v: Result<&Value>| matches!(
            v,
            Ok(Value::Array(a)) if matches!(&a[..], [Value::String(s), Value::Bool(true)] if &**s == "warm")
        );
        graphix_package_core::testing::FuseExpect::Jit
    );
}
