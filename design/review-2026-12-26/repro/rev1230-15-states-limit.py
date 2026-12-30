# prebind_decided_parts stops after 16 passes (rev1230-15). command: GRAPHIX=<binary> python3 solve-05b-pass-cap.py
# expected: one verdict for every n. head b02fd936b: exit 0 for n <= 16, 1 for n >= 17 ("does not contain `S17"). base a09a539e8: 1 for all n.
import os,subprocess,tempfile
def P(n,mode,rev):
    ty='['+', '.join(f'`E{i}(`S{i+1})' for i in range(n))+']'
    pats=['null']+[f'`S{i}' for i in range(1,n)]
    arms=[f'(`E{i}(v), {pats[i]}) => s <- v' for i in range(n)]
    if rev: arms=arms[::-1]
    b=f'let mut s = null;\nselect (ev, s) {{ {", ".join(arms)}, _ => never() }};'
    x='sys::exit(sys::time::after_idle(duration:60.ms, 0))\n'
    if mode=='top': return f'let ev: {ty} = `E0(`S1);\n{b}\nprintln("[s]");\n'+x
    return f'let f = |ev: {ty}| {{\n{b}\ns }};\nprintln("[f(`E0(`S1))]");\n'+x

for n in (2, 8, 16, 17, 20):
    f = os.path.join(os.path.dirname(os.path.abspath(__file__)), f'solve-05b.{n}.gx')
    open(f, 'w').write(P(n, 'top', 0))
    print(n, subprocess.run([os.environ['GRAPHIX'], '--no-cache', '--check', f], capture_output=True).returncode)
