#!/usr/bin/env python3
"""The counts the runtime paper prints, from the repository's source.

Run from anywhere: `python3 tools/rt_counts.py [REPO]` (REPO defaults to
the directory above paper/). It prints one `name = value` line a count,
and fails, naming the entry, when it cannot classify a builtin.

Builtins: every entry of each stdlib package's `defpackage! { builtins
=> [..] }`, classified by its `BuiltIn::EFFECT`:
  - a `#[builtin]` fn: `async fn` is Async (`CachedArgsAsync`, the trait's
    default), `cached` is Stateless with no direct-call entry, `typed`
    Stateless with a typed entry, any other Stateless with a plain entry
    (graphix-derive's `fastcall`);
  - a type with `impl BuiltIn for T`: the `const EFFECT` written in the
    impl, else the trait's default; through `CachedArgs<E>`, E's
    `EvalCached::EFFECT`;
  - a type a macro generates: the table MACRO_MADE, each entry checked
    against the source line it cites.
A builtin can sit inside a kernel when `Effect::fastcall` is `Some`: a
Stateless builtin with an entry, or an Io one with an `IoCall`.
"""
import glob
import os
import re
import sys

REPO = os.path.abspath(sys.argv[1] if len(sys.argv) > 1 else
                       os.path.join(os.path.dirname(__file__), '..', '..'))
STDLIB = os.path.join(REPO, 'stdlib')


def read(path):
    with open(path) as f:
        return f.read()


def bracketed(src, start, open_c='[', close_c=']'):
    """The text between the bracket at or after `start` and its match."""
    i = src.index(open_c, start)
    depth = 0
    for k in range(i, len(src)):
        if src[k] == open_c:
            depth += 1
        elif src[k] == close_c:
            depth -= 1
            if depth == 0:
                return src[i + 1:k]
    raise ValueError('unbalanced')


def split_top(body):
    out, cur, d = [], '', 0
    for c in body:
        d += (c == '<') - (c == '>')
        if c == ',' and d == 0:
            out.append(cur.strip())
            cur = ''
        else:
            cur += c
    out.append(cur.strip())
    return [e for e in out if e and not e.startswith('//')]


def strip_comments(src):
    return re.sub(r'//[^\n]*', '', src)


def packages():
    for lib in sorted(glob.glob(f'{STDLIB}/graphix-package-*/src/lib.rs')):
        pkg = lib.split('/')[-3].replace('graphix-package-', '')
        src = strip_comments(read(lib))
        m = re.search(r'defpackage!\s*\{', src)
        if not m:
            continue
        i = src.index('builtins', m.end())
        yield pkg, split_top(bracketed(src, i))


def sources(pkg):
    return sorted(glob.glob(f'{STDLIB}/graphix-package-{pkg}/src/**/*.rs',
                            recursive=True))


ALL_SOURCES = sorted(glob.glob(f'{STDLIB}/graphix-package-*/src/**/*.rs',
                               recursive=True))


def builtin_fns(pkg):
    found = {}
    for f in sources(pkg):
        lines = read(f).split('\n')
        for n, l in enumerate(lines):
            s = l.strip()
            if not s.startswith('#[builtin'):
                continue
            opts = s[len('#[builtin'):].rstrip(']').strip('()')
            for m in range(n + 1, min(n + 10, len(lines))):
                fm = re.search(r'\b(async\s+)?fn\s+(\w+)', lines[m])
                if fm and not lines[m].strip().startswith('#'):
                    found[fm.group(2)] = (bool(fm.group(1)), opts)
                    break
    return found


def classify_fn(is_async, opts):
    words = re.findall(r'\b(cached|typed)\b', opts)
    if is_async:
        return 'Async'
    if 'cached' in words:
        return 'Stateless(None)'
    if 'typed' in words:
        return 'Stateless(Typed)'
    return 'Stateless(Plain)'


def effect_of_expr(expr):
    e = re.sub(r'\s+', '', expr)
    e = re.sub(r'(::)?graphix_compiler::(effects::)?', '', e)
    if e.startswith('Effect::Async'):
        return 'Async'
    if e.startswith('Effect::Sync'):
        return 'Sync'
    if e.startswith('Effect::Stateless(None'):
        return 'Stateless(None)'
    if e.startswith('Effect::Stateless(Some(FastCall::Plain'):
        return 'Stateless(Plain)'
    if e.startswith('Effect::Stateless(Some(FastCall::Typed'):
        return 'Stateless(Typed)'
    if e.startswith('Effect::Io(None'):
        return 'Io(None)'
    if e.startswith('Effect::Io(Some'):
        return 'Io(Some)'
    return None


TRAIT_DEFAULT = None


def trait_default():
    src = read(os.path.join(REPO, 'graphix-compiler/src/traits.rs'))
    m = re.search(r'pub trait BuiltIn\b', src)
    body = bracketed(src, m.end(), '{', '}')
    d = re.search(r'const EFFECT:\s*Effect\s*=\s*([^;]+);', body)
    return effect_of_expr(d.group(1))


def impl_effect(name, files):
    """EFFECT of `impl<..> BuiltIn for name<..>` in `files`, or None."""
    pat = re.compile(r'impl\s*(<[^{]*?>)?\s*BuiltIn\s+for\s+' + re.escape(name)
                     + r'\b[^{]*\{')
    for f in files:
        src = strip_comments(read(f))
        for m in pat.finditer(src):
            body = bracketed(src, m.end() - 1, '{', '}')
            d = re.search(r'const EFFECT:\s*Effect\s*=\s*([^;]+);', body)
            if not d:
                return TRAIT_DEFAULT
            c = effect_of_expr(d.group(1))
            if c is None and d.group(1).strip() == 'T::EFFECT':
                return ('param', m.group(0))
            return c
    return None


def eval_cached_effect(ev, files):
    pat = re.compile(r'impl\s*(<[^{]*?>)?\s*EvalCached\s+for\s+' + re.escape(ev)
                     + r'\b[^{]*\{')
    for f in files:
        src = strip_comments(read(f))
        for m in pat.finditer(src):
            body = bracketed(src, m.end() - 1, '{', '}')
            d = re.search(r'const EFFECT:\s*Effect\s*=\s*([^;]+);', body)
            if d:
                return effect_of_expr(d.group(1))
    return None


def alias_of(name, files):
    pat = re.compile(r'\btype\s+' + re.escape(name) + r'\b\s*(<[^=]*>)?\s*=\s*([^;]+);')
    for f in files:
        m = pat.search(strip_comments(read(f)))
        if m:
            return m.group(2).strip()
    return None


def classify_type(entry, files):
    base = entry.split('::')[-1]
    name = re.sub(r'<.*', '', base)
    for _ in range(4):
        c = impl_effect(name, files)
        if isinstance(c, str):
            return c
        if isinstance(c, tuple):
            return None
        target = alias_of(name, files)
        if target is None:
            return None
        t = target.split('::')[-1] if '<' not in target else target
        m = re.match(r'(?:[\w:]*::)?(CachedArgs|CachedArgsAsync)<\s*([\w:]+)', target)
        if m and m.group(1) == 'CachedArgsAsync':
            return TRAIT_DEFAULT
        if m and m.group(1) == 'CachedArgs':
            return eval_cached_effect(m.group(2).split('::')[-1], files)
        name = re.sub(r'<.*', '', target).split('::')[-1]
    return None


# Builtins a macro generates: (package, entry) -> (class, file, a pattern
# that must occur in it). The pattern is the effect the macro writes.
MACRO_MADE = {
    ('core', 'print::Dbg'): ('Io(Some)', 'core/src/print.rs', r'Effect::Io\(Some\(IoCall'),
    ('core', 'print::Log'): ('Io(Some)', 'core/src/print.rs', r'Effect::Io\(Some\(IoCall'),
    ('core', 'print::Print'): ('Io(Some)', 'core/src/print.rs', r'Effect::Io\(Some\(IoCall'),
    ('core', 'print::Println'): ('Io(Some)', 'core/src/print.rs', r'Effect::Io\(Some\(IoCall'),
}


def macro_check(pkg, entry):
    hit = MACRO_MADE.get((pkg, entry))
    if hit is None:
        return None
    cls, f, pat = hit
    src = read(os.path.join(STDLIB, 'graphix-package-' + f))
    if not re.search(pat, src, re.S):
        sys.exit(f'rt_counts: {pkg} {entry}: `{pat}` not found in {f}')
    return cls


MAKERS = None


def macro_makers():
    """Every `macro_rules!` that makes a builtin, with the effect it writes:
    one whose body implements `BuiltIn` or `EvalCached` for a metavariable,
    or invokes such a macro."""
    bodies = {}
    for f in ALL_SOURCES:
        src = strip_comments(read(f))
        for m in re.finditer(r'macro_rules!\s*(\w+)\s*\{', src):
            bodies[m.group(1)] = bracketed(src, m.end() - 1, '{', '}')
    makers = {}
    for name, body in bodies.items():
        if re.search(r'(BuiltIn|EvalCached)\s+for\s+\$', body):
            d = re.search(r'const EFFECT:[^=]*=\s*([^;]+);', body)
            makers[name] = effect_of_expr(d.group(1)) if d else TRAIT_DEFAULT
    grew = True
    while grew:
        grew = False
        for name, body in bodies.items():
            if name in makers:
                continue
            for k, eff in list(makers.items()):
                if re.search(r'\b' + k + r'!', body):
                    makers[name] = eff
                    grew = True
                    break
    return makers


def generated_by_macro(pkg, entry, files):
    """A builtin made by a macro (`born_builtin!`, `stdio!`, `list!`, ..)."""
    global MAKERS
    if MAKERS is None:
        MAKERS = macro_makers()
    name = re.sub(r'<.*', '', entry.split('::')[-1])
    for k, eff in MAKERS.items():
        inv = re.compile(r'\b' + k + r'!\s*[\(\{\[]\s*' + re.escape(name) + r'\b')
        for g in files:
            if inv.search(strip_comments(read(g))):
                return eff
    return None


def builtins():
    rows = []
    for pkg, ents in packages():
        fns = builtin_fns(pkg)
        files = sources(pkg) + [f for f in ALL_SOURCES if f not in sources(pkg)]
        for e in ents:
            last = re.sub(r'<.*', '', e.split('::')[-1])
            if last in fns:
                rows.append((pkg, e, classify_fn(*fns[last])))
                continue
            cls = (macro_check(pkg, e) or classify_type(e, files)
                   or generated_by_macro(pkg, e, files))
            if cls is None:
                sys.exit(f'rt_counts: cannot classify builtin {pkg} {e}')
            rows.append((pkg, e, cls))
    return rows


def node_kinds():
    src = read(os.path.join(REPO, 'graphix-compiler/src/traits.rs'))
    m = re.search(r'pub enum NodeView<\'a>\s*\{', src)
    body = bracketed(src, m.end() - 1, '{', '}')
    return re.findall(r'^\s*(\w+)\(', body, re.M)


def region_refusals():
    """Node kinds the region discovery refuses, whatever their contents,
    wherever they stand (`fusion::effect_blocker`) and at a region's root
    (`lowering::root_blocker`); an arm with a guard refuses only some
    nodes of its kind and is not counted."""
    fm = read(os.path.join(REPO, 'graphix-compiler/src/fusion/mod.rs'))
    lo = read(os.path.join(REPO, 'graphix-compiler/src/fusion/lowering.rs'))

    def kinds(src, fn):
        m = re.search(r'fn ' + fn + r'\b[^{]*\{', src)
        body = bracketed(src, m.end() - 1, '{', '}')
        arms = re.findall(r'NodeView::(\w+)\([^)]*\)\s*(if\b)?', body)
        return sorted({k for k, guard in arms if not guard})
    return kinds(fm, 'effect_blocker'), kinds(lo, 'root_blocker')


def findings():
    fz = os.path.join(REPO, 'graphix-fuzz')
    pins = glob.glob(f'{fz}/findings/**/*.gx', recursive=True)
    dirs = {os.path.relpath(p, f'{fz}/findings').split('/')[0] for p in pins}
    verdicts = {}
    for l in read(f'{fz}/outcome.manifest').splitlines():
        if l.strip():
            v = l.split('\t')[0]
            verdicts[v] = verdicts.get(v, 0) + 1
    fusing, regions, rows = 0, 0, 0
    for l in read(f'{fz}/fusecheck.manifest').splitlines():
        if l.strip():
            n = int(l.split('\t')[0])
            rows += 1
            regions += n
            fusing += n > 0
    return len(pins), len(dirs), verdicts, rows, fusing, regions


RUN_RE = re.compile(r'^\s*(?:[\w:]*::)?run!\s*\(', re.M)
CLOSE = {'(': ')', '{': '}', '[': ']'}


def macro_fixtures(src):
    """The fixtures a file's own `macro_rules!` helpers make beyond the
    one `run!` each body holds: a helper is expanded once an invocation,
    or once an entry (`name => ..` or `name: ..`) where its body repeats
    (`$(..)*`)."""
    extra = 0
    for m in re.finditer(r'macro_rules!\s*(\w+)\s*\{', src):
        body = bracketed(src, m.end() - 1, '{', '}')
        runs = len(RUN_RE.findall(body))
        if not runs:
            continue
        made = 0
        for inv in re.finditer(rf'^\s*{m.group(1)}!\s*([({{\[])', src, re.M):
            o = inv.group(1)
            args = bracketed(src, inv.start(1), o, CLOSE[o])
            made += (len(re.findall(r'^\s*\w+\s*(?:=>|:)', args, re.M))
                     if '$(' in body else 1)
        extra += runs * made - runs
    return extra


def fixtures():
    # skel/ is the package template, text a new package starts from
    files = [f for f in glob.glob(f'{REPO}/**/*.rs', recursive=True)
             if '/target/' not in f and '/skel/' not in f
             and not f.endswith('testing.rs')]
    total = jit_only = jit_only_refused = build_only = 0
    for f in files:
        src = read(f)
        if 'run!' not in src:
            continue
        starts = [m.start() for m in RUN_RE.finditer(src)]
        total += len(starts) + macro_fixtures(src)
        for m in re.finditer(r';\s*jit_only\s*\)', src):
            jit_only += 1
            start = max((p for p in starts if p < m.start()), default=0)
            jit_only_refused += 'refused(' in src[start:m.start()]
        build_only += len(re.findall(r';\s*build_only\s*\)', src))
    t = read(f'{STDLIB}/graphix-package-core/src/testing.rs')
    modes = re.search(r'pub const ALL: \[Mode; (\d+)\]', t).group(1)
    return total, jit_only, jit_only_refused, build_only, int(modes)


def constants():
    """The constants the paper names: each read from the code that defines it."""
    src = f'{REPO}/graphix-compiler/src'
    def const(path, name):
        m = re.search(rf'const {name}: \w+ = ([^;]+);', read(f'{src}/{path}'))
        return int(m.group(1).replace('_', ''), 0)
    out = {
        'MAX_FORK_DEPTH': const('branch.rs', 'MAX_FORK_DEPTH'),
        'POLL_EVERY': const('fusion/emit/body.rs', 'POLL_EVERY'),
        'CTX_WIRE_SLOTS': const('fusion/kernel_abi.rs', 'CTX_WIRE_SLOTS'),
    }
    tval = read(f'{src}/tval.rs')
    mask = int(re.search(r'const TAG_MASK: u64 = (0x[0-9A-Fa-f_]+);', tval)
               .group(1).replace('_', ''), 16)
    shift = (mask & -mask).bit_length() - 1
    for bit in ('TAINT_BIT', 'STALE_BIT', 'UNMOVED_BIT', 'NOT_GENUINE_BIT',
                'CONSTANT_BIT'):
        v = int(re.search(rf'const {bit}: u8 = (0x[0-9A-Fa-f]+);', tval).group(1), 16)
        out[f'{bit}.disc_bit'] = shift + v.bit_length() - 1
    return out


def paper_cases():
    """This paper's own cases, in data/rt.cases."""
    text = read(os.path.join(REPO, 'paper', 'data', 'rt.cases'))
    return sum(1 for l in text.splitlines()
               if l.strip() and not l.startswith('#') and l.count(' | ') >= 3)


def semantics_cases():
    """The companion paper's cases and the modes its runner runs each in."""
    paper = os.path.join(REPO, 'paper')
    n = sum(1 for l in read(os.path.join(paper, 'data/sem.cases')).splitlines()
            if l.strip() and not l.startswith('#') and l.count(' | ') >= 3)
    runner = read(os.path.join(paper, 'tools/sem_cases.py'))
    body = runner[runner.index('MODES = ['):]
    body = body[:body.index(']\n')]
    return n, len(re.findall(r'^\s*\("', body, re.M))


def main():
    global TRAIT_DEFAULT
    TRAIT_DEFAULT = trait_default()
    rows = builtins()
    print(f'builtins.total = {len(rows)}')
    print(f'builtins.packages = {len({r[0] for r in rows})}')
    classes = ['Async', 'Sync', 'Stateless(Plain)', 'Stateless(Typed)',
               'Stateless(None)', 'Io(Some)', 'Io(None)']
    for c in classes:
        print(f'builtins.{c} = {sum(1 for r in rows if r[2] == c)}')
    stateless = sum(1 for r in rows if r[2].startswith('Stateless'))
    io = sum(1 for r in rows if r[2].startswith('Io'))
    kernel = sum(1 for r in rows if r[2] in
                 ('Stateless(Plain)', 'Stateless(Typed)', 'Io(Some)'))
    print(f'builtins.Stateless = {stateless}')
    print(f'builtins.Io = {io}')
    entry = sum(1 for r in rows if r[2] in ('Stateless(Plain)', 'Stateless(Typed)'))
    print(f'builtins.Stateless(Some) = {entry}')
    print(f'builtins.in_kernel = {kernel}')
    kinds = node_kinds()
    anywhere, root = region_refusals()
    print(f'nodes.kinds = {len(kinds)}')
    print(f'nodes.refused_anywhere = {len(anywhere)}  # {" ".join(anywhere)}')
    print(f'nodes.refused_at_root = {len(root)}  # {" ".join(root)}')
    pins, dirs, verdicts, rows_, fusing, regions = findings()
    print(f'findings.pins = {pins}')
    print(f'findings.dirs = {dirs}')
    for v in sorted(verdicts):
        print(f'findings.outcome.{v} = {verdicts[v]}')
    print(f'findings.fusecheck.rows = {rows_}')
    print(f'findings.fusecheck.fusing = {fusing}')
    print(f'findings.fusecheck.regions = {regions}')
    total, jit_only, jit_only_refused, build_only, modes = fixtures()
    print(f'fixtures.run = {total}')
    print(f'fixtures.jit_only = {jit_only}')
    print(f'fixtures.jit_only.refused = {jit_only_refused}')
    print(f'fixtures.build_only = {build_only}')
    print(f'fixtures.modes = {modes}')
    n, m = semantics_cases()
    print(f'semantics.cases = {n}')
    print(f'paper.cases = {paper_cases()}')
    for k, v in constants().items():
        print(f'const.{k} = {v}')
    print(f'semantics.modes = {m}')


if __name__ == '__main__':
    main()
