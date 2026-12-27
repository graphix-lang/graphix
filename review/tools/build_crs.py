#!/usr/bin/env python3
"""STATE/results.json -> crs.json for insert_crs.py, and crs_excluded.json
(duplicates, refuted and unproven findings, CLAUDE.md drift, findings with
nowhere to put a comment).

STATE/merge.json, written by hand once the findings are read, decides what the
tools cannot: {"merge": {kept: [others]}, "addr": {id: eric|claude},
"tag": {id: "tag/sev"}, "edit": {id: [[old, new], ..]}, "note": {id: text}}.
A kept CR takes the highest severity of its group and names the others. With
no merge.json, findings in one file within 8 lines of each other and with
similar titles are merged."""
import json, os, re, sys
from collections import Counter
sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from cfg import REPO, STATE

res = json.load(open(STATE + '/results.json'))
TAGS = {'bug', 'risk', 'test-gap', 'doc-drift', 'structure', 'perf', 'readability', 'style', 'dead'}
SEVS = {'critical', 'high', 'medium', 'low'}
# a comment in the grammar's generated sources fails zed_grammar_rev_is_current
GENERATED = ('docs/', 'ide/tree-sitter-graphix/src/', 'graphix-fuzz/findings/')
NO_COMMENTS = ('.json', '.lock', '.manifest', '.txt', '.html', '.css', '.svg', '.png')
crs, excluded = [], []
hand = json.load(open(STATE + '/merge.json')) if os.path.exists(STATE + '/merge.json') else None
LINE_REF = re.compile(r'\b([\w./-]+\.(?:rs|gx|gxi|md|toml|py|sh|js|c)):\d+(?:[-:]\d+)?')
for r in res.values():
    for f in r['findings']:
        i = f['id']
        p = (f.get('cr_file') or '').strip()
        if p.startswith(REPO + '/'): p = p[len(REPO) + 1:]
        text = ' '.join((f.get('cr_text') or '').split())
        if f.get('verdict', 'confirmed') != 'confirmed': excluded.append((i, f['verdict'], p)); continue
        for old, new in (hand or {}).get('edit', {}).get(i, []):
            assert old in text, (i, old)
            text = text.replace(old, new)
        if not p or not text: excluded.append((i, 'no-placement', p)); continue
        if p.startswith(('../', '/')): excluded.append((i, 'out-of-repo', p)); continue
        if p in ('CLAUDE.md', 'AGENTS.md'): excluded.append((i, 'claude-md', p)); continue
        if p.startswith(GENERATED): excluded.append((i, 'generated', p)); continue
        if p.endswith(NO_COMMENTS): excluded.append((i, 'no-comment-syntax', p)); continue
        if not os.path.isfile(os.path.join(REPO, p)): excluded.append((i, 'missing-file', p)); continue
        text = LINE_REF.sub(r'\1', text)
        crs.append(dict(id=i, tag=f['tag'] if f['tag'] in TAGS else 'risk',
                        sev=f['severity'] if f['severity'] in SEVS else 'medium',
                        addr=f['addressee'] if f['addressee'] in ('eric', 'claude') else 'claude',
                        file=p, line=f.get('cr_line') or 1, anchor=f.get('cr_anchor') or '', repro=os.path.basename(f.get('repro_path') or ''),
                        text=f'{text} ({i})', title=f['title'], ev=f['evidence']))
# merge duplicates: same file, nearby line, similar title; the kept CR names the others
SEVR = {'critical': 0, 'high': 1, 'medium': 2, 'low': 3}
STOP = set('a an the of to in is and or on for by at its it as be not no with from into that this'.split())


def words(c): return {w for w in re.findall(r'[a-z0-9_:]+', c['title'].lower()) if w not in STOP}


crs.sort(key=lambda c: (SEVR[c['sev']], c['ev'] != 'ran', c['id']))
kept = []
if hand is not None:
    by = {c['id']: c for c in crs}
    into = {o: k for k, os_ in hand.get('merge', {}).items() for o in os_}
    for i, who in hand.get('addr', {}).items(): by[i]['addr'] = who
    for i, ts in hand.get('tag', {}).items(): by[i]['tag'], by[i]['sev'] = ts.split('/')
    for o, k in into.items():
        assert k not in into, (o, k)
        by[k].setdefault('also', []).append(o)
        by[k]['sev'] = min(by[k]['sev'], by[o]['sev'], key=SEVR.get)
        excluded.append((o, 'dup-of-' + k, by[o]['file']))
    kept = [c for c in crs if c['id'] not in into]
for c in crs if hand is None else ():
    w = words(c)
    for k in kept:
        if k['file'] == c['file'] and abs(int(k['line']) - int(c['line'])) <= 8:
            kw = words(k)
            if w and kw and len(w & kw) / len(w | kw) >= 0.35:
                k.setdefault('also', []).append(c['id'])
                excluded.append((c['id'], 'dup-of-' + k['id'], c['file']))
                break
    else:
        kept.append(c)
for k in kept:
    if k.get('also'):
        rp = {c['id']: c['repro'] for c in crs}
        k['text'] = (k['text'][:-len(f" ({k['id']})")] + ' Also reported as '
                     + ', '.join(f'({a})' + (f' with {rp[a]}' if rp[a] and rp[a] not in k['text'] else '')
                                 for a in k['also']) + f". ({k['id']})")
for i, t in (hand or {}).get('note', {}).items():
    k = next(k for k in kept if k['id'] == i)
    k['text'] = k['text'][:-len(f" ({i})")] + f' {t} ({i})'
json.dump(kept, open(STATE + '/crs.json', 'w'), indent=1)
json.dump(excluded, open(STATE + '/crs_excluded.json', 'w'), indent=1)
print('crs', len(kept), 'excluded', len(excluded), Counter(e[1].split('-of-')[0] for e in excluded))
print('by tag/sev', Counter(f"{c['tag']}/{c['sev']}" for c in kept).most_common())
print('by addr', Counter(c['addr'] for c in kept))
