#!/usr/bin/env python3
"""Read the workflow journal (first result per label wins) -> STATE/results.json:
{key: {model, summary, findings[]}}, each finding with id <key>-NN and, where a
verifier judged it, its verdict: `severity` and `cr_text` are the verifier's,
`found_severity` and `found_text` the reviewer's.
usage: collect.py JOURNAL.jsonl.. (a second run for reviewers the first lost is a second journal)"""
import json, os, sys
from collections import Counter
sys.path.insert(0, os.path.dirname(os.path.dirname(os.path.abspath(__file__))))
from cfg import STATE

args = json.load(open(STATE + '/args.json'))
fable = args['fable']


def model(label): return 'session' if fable is None else 'fable' if label in fable else 'opus'


reviews, verdicts, lab = {}, {}, {}
for l in (l for j in sys.argv[1:] for l in open(j)):
    d = json.loads(l)
    if d['type'] == 'started': lab[d['agentId']] = d['label']
    elif d['type'] == 'result':
        L = lab.get(d['agentId'], ''); r = d['result']
        if L.startswith('verify:') and isinstance(r, dict): verdicts.setdefault(L[7:], r['verdicts']); continue
        if not isinstance(r, dict) or 'findings' not in r or L in reviews: continue
        for i, f in enumerate(r['findings'], 1): f['id'] = f'{L}-{i:02d}'; f['unit'] = L
        reviews[L] = dict(model=model(L), summary=r.get('summary', ''), findings=r['findings'])
for k, vs in verdicts.items():
    for v in vs:
        f = reviews[k]['findings'][v['n'] - 1]
        f.update(verdict=v['verdict'], reason=v['reason'], found_severity=f['severity'], severity=v['severity'])
        if v.get('cr_text', '').strip(): f.update(found_text=f['cr_text'], cr_text=v['cr_text'])
json.dump(reviews, open(STATE + '/results.json', 'w'), indent=1)
fs = [f for v in reviews.values() for f in v['findings']]
order = args['order']
print('reviews', len(reviews), 'of', len(order), 'findings', len(fs))
print('missing', [k for k in order if k not in reviews])
print('verdicts', Counter(f.get('verdict', 'unverified') for f in fs),
      'severity changed', sum(f['severity'] != f.get('found_severity', f['severity']) for f in fs),
      'text changed', sum('found_text' in f for f in fs))
print(Counter(f"{f['tag']}/{f['severity']}" for f in fs).most_common())
print('evidence', Counter(f['evidence'] for f in fs), 'addr', Counter(f['addressee'] for f in fs))
for m in ('fable', 'opus', 'session'):
    rs = [v for v in reviews.values() if v['model'] == m]
    if rs: print(m, 'reviewers', len(rs), 'findings', sum(len(v['findings']) for v in rs))
