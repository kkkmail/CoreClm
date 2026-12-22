"""How did the runs of evolve.py end, and in which order did the abilities rise? Usage: evolve_outcomes.py <file.json> ...

Averages over the last quarter of a run (evolve_table.py), put into classes:
    no machine    the best copier and builder scores are below 0.1 (random chains from the soup have about 0.015)
    one molecule  both forms do tape and machine jobs alike, or one form does nearly everything (split below 0.3)
    tape+machine  one form is the tape, the other the machine (split of at least 0.6), and the same machines copy and build (copier-builder overlap above 0.5)
    machine rest  the same split, but one of the two machine jobs has almost disappeared (less than 10% of the machine jobs)
    three         the same split, and copier and builder are different molecules (overlap below 0.3, each at least 10% of the machine jobs)
    between       anything else
Order: which ability first reaches 0.1 as the average of one form."""
import json
import sys
from collections import Counter
import numpy as np
from evolve import BASE
from evolve_table import I, end

NAMES = ['no machine', 'one molecule', 'tape+machine', 'machine rest', 'three', 'between']


def outcome(e):
    if max(e['best c'], e['best r']) < .1:
        return 'no machine'
    if e['split'] < .3:
        return 'one molecule'
    if e['split'] >= .6:
        if min(e['build share'], 1 - e['build share']) < .1:
            return 'machine rest'
        if e['cr overlap'] < .3:
            return 'three'
        if e['cr overlap'] > .5:
            return 'tape+machine'
    return 'between'


def order(r):
    o, w = np.array(r['out']), {}
    for k in 'tcr':
        ok = np.maximum(o[:, I[k + '0']], o[:, I[k + '1']]) > .1
        w[k] = o[np.argmax(ok), 0] if ok.any() else np.inf
    return w


if __name__ == '__main__':
    runs = [r for f in sys.argv[1:] for r in json.load(open(f))]
    runs = [({**BASE, **r['p']}, end(r), order(r)) for r in runs]
    show = {'burst': ('back', 'burst'), 'no compartments': ('beta', 'seeded'), 'control': ('busy', 'V'), 'rule tape': ('beta', 'flip')}
    for tag in sorted({p['tag'] for p, _, _ in runs}):
        q, by = [x for x in runs if x[0]['tag'] == tag], show.get(tag, ('beta', 'V'))
        print(f'\n{(tag + ": " + str(len(q)) + " runs").ljust(34)}' + '  '.join(f'{n:>12s}' for n in NAMES) + '   best c, best r (median)')
        for k in sorted({tuple(p[b] for b in by) for p, _, _ in q}):
            z = [e for p, e, _ in q if tuple(p[b] for b in by) == k]
            c = Counter(outcome(e) for e in z)
            print('  ' + ', '.join(f'{b} {v:g}' for b, v in zip(by, k)).ljust(32) + '  '.join(f'{c[n] or "":>12}' for n in NAMES) + f"   {np.median([e['best c'] for e in z]):.2f}, {np.median([e['best r'] for e in z]):.2f}")
        if tag in ('main', 'rule tape'):
            for f in (0, 1):
                w = [x for p, _, x in q if p['flip'] == f]
                first = Counter(' = '.join(k for k in 'tcr' if x[k] == min(x.values())) if min(x.values()) < np.inf else 'none' for x in w)
                last = Counter(' = '.join(k for k in 'tcr' if x[k] == max(x.values())) for x in w if min(x.values()) < np.inf)
                print(f"  {'an unhelped copy has the other form' if f else 'an unhelped copy has the same form'}: {len(w)} runs, first above 0.1: {dict(first)}; last: {dict(last)}")
