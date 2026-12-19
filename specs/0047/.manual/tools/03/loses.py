"""A closer look at the sets that hold by themselves only at a much lower flow than with the uncatalysed synthesis on (k0 < half of stay in k0.json), or not at all.
1. Was a state missed? 300 starts of the kinds used in k0.py at each of five flows between stay and stay / 5 (k0_hard).
2. Which letters does the set lose when the uncatalysed synthesis is switched off, and are they needed by the others?
3. How small may the uncatalysed synthesis be and still keep the set together, at half of stay?
Usage: loses.py <folder with the sets> <k0.json> <processes> <out.json>"""
import json
import sys
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from k0 import made_by_catalysis, starts
from soup import Soup, Y0


def job(a):
    folder, r = a
    q = Soup(f"{folder}/{r['set']}.json")
    n = len(q.aa)
    ok = q.members()
    o = dict(set=r['set'], id=r['id'], k0=r['k0'], stay=r['stay'], members=r['members'])
    rng = np.random.default_rng(7)
    best = 0.0
    for c in (0.9, 0.7, 0.5, 0.35, 0.2):
        g = r['stay'] * c
        if g <= r['k0']:
            break
        if any(q.holds(*starts(q, ok, rng, k, g), g) is not None for k in range(300)):
            best = g
            break
    o['k0_hard'] = float(max(best, r['k0']))
    g = r['stay'] / 2
    T, W = q.holds(np.zeros(n), 0.0, g, plain=1.0)
    start = T.copy()
    o['made_on'], o['share_on'] = float(T.sum()), made_by_catalysis(q, T, W, g)
    for _ in range(400):                                                        # switch off and watch the first letter fall below a thousandth of its amount
        T, W = q.run(T, W, g, 0.0, 2 / g)
        if (T[start > 1e-3 * start.max()] < 1e-3 * start[start > 1e-3 * start.max()]).any():
            lost = int(np.argmin(T / np.maximum(start, 1e-12)))
            o['first_lost'], o['made_then'] = q.aa[lost], float(T.sum())
            break
        if T.sum() < 1e-6:
            break
    o['end'] = float(0.0 if q.holds(T, W, g) is None else q.holds(T, W, g)[0].sum())
    lo, hi = 1e-12, 1.0
    while hi / lo > 1.5:
        c = np.sqrt(lo * hi)
        T, W = q.holds(start, 0.0, g, plain=c) or (np.zeros(n), 0.0)
        if T.sum() > 0.1 * start.sum():
            hi = c
        else:
            lo = c
    o['trickle'] = float(hi)
    return o


if __name__ == '__main__':
    R = [r for r in json.load(open(sys.argv[2])) if r['members'] and r.get('stay', 0) and r['k0'] < 0.5 * r['stay']]
    with ProcessPoolExecutor(int(sys.argv[3])) as ex:
        out = list(ex.map(job, [(sys.argv[1], r) for r in R]))
    for o in out:
        print({k: (float(f'{v:.3g}') if isinstance(v, float) else v) for k, v in o.items()})
    json.dump(out, open(sys.argv[4], 'w'))
