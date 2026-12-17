#!/usr/bin/env python3
"""census_sum.py FILE.tsv: tabulate a census: expectation against each binary's verdict."""
import sys, csv, collections
rows = list(csv.DictReader(open(sys.argv[1]), delimiter='\t', quoting=csv.QUOTE_NONE))
n = len(rows)
def agrees(r, b):
    if r[b] == 'timeout': return False
    if r['expect'] == 'ok': return r[b] == 'ok'
    return r[b] == 'no' and True
def text_ok(r, b):
    return r['expect'] == 'no' and r[b] == 'no' and r['text'] in r[b + '_says']
print(f'{sys.argv[1]}: {n} cases; expect ok {sum(r["expect"]=="ok" for r in rows)}, expect no {sum(r["expect"]=="no" for r in rows)}')
for b in ('old', 'new'):
    a = sum(agrees(r, b) for r in rows)
    t = sum(text_ok(r, b) for r in rows)
    to = sum(r[b] == 'timeout' for r in rows)
    print(f'  {b}: verdict as the file says {a}/{n}; refusals whose last line holds the expected text {t}; timeouts {to}')
c = collections.Counter((r['old'], r['new']) for r in rows)
print('  old/new verdicts:', dict(sorted(c.items())))
