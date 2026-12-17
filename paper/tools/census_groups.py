#!/usr/bin/env python3
"""census_groups.py FILE.tsv [-v]: sort the cases whose verdict changed by the
message of the checker that refuses them (the old checker's for a case now
accepted, the new one's for a case now refused). The groups are regular
expressions over that message, first match wins; -v lists each case."""
import sys, csv, re, collections

ACCEPTED = [
    ('a value that two members of a union could take',
     r'could go to|could be fn|takes one function type, and this callee'),
    ('a pattern that tests or binds inside a declared type variable',
     r'(tests|binds) (inside )?a value of|written test types'),
    ('a pattern that matches more than one member of a union',
     r'matches (two|more than one) members?'),
    ('a union of a signature\'s own type variables',
     r'is a union of'),
    ('the operand of ? or $ not decided where it is written',
     r'the operand of [?$]'),
    ('a comparison of a union with a member, or across numeric types',
     r'cannot compare|can.t order'),
    ('arithmetic and predicates on an inferred variable',
     r'cannot compute|within Number|within Ordered|needs .* within'),
    ('the order of use, type and module statements',
     r'a later|nothing above this module'),
    ('a second type for one binding or variable',
     r'does not contain|inferred from an earlier use|cannot hold|signature has'),
]
REFUSED = [
    ('a select arm that nothing reaches', r'will never match'),
    ('a name bound over Any is an Any', r'does not contain Any|Any has no'),
    ('a written variable has exactly the bound written', r"write '|declare '|needs '"),
    ('a type-directed read of which no type is asked', r'must be known here|not known here'),
    ('a test that names a declared variable', r'cannot name|type variable'),
]

def groups(rows, table, col):
    out = collections.OrderedDict((name, []) for name, _ in table)
    out['other'] = []
    for r in rows:
        for name, rx in table:
            if re.search(rx, r[col]):
                out[name].append(r); break
        else:
            out['other'].append(r)
    return out

rows = list(csv.DictReader(open(sys.argv[1]), delimiter='\t', quoting=csv.QUOTE_NONE))
verbose = '-v' in sys.argv
for title, pick, table, col in (
    ('refused before, accepted now', lambda r: r['old'] == 'no' and r['new'] == 'ok', ACCEPTED, 'old_says'),
    ('accepted before, refused now', lambda r: r['old'] == 'ok' and r['new'] == 'no', REFUSED, 'new_says'),
):
    sel = [r for r in rows if pick(r)]
    print(f'{title}: {len(sel)}')
    for name, rs in groups(sel, table, col).items():
        print(f'  {len(rs):4d}  {name}')
        if verbose:
            for r in rs:
                print(f'          {r["file"]}:{r["line"]}  {r[col][:150]}')
