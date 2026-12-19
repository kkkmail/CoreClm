"""The soup test for CLM sets with activated catalysts (default family 4005...), with the full equations (stiff.py). One run takes minutes, so it is a map over flows instead of a search.

In this family the uncatalysed synthesis is reversible, with an equilibrium constant of 1 for each of the 40 letters. It fills the box with letters by itself, so "most letters are made by catalysis" (k0.py) says
nothing here. The question is therefore asked directly: let the set settle from food alone with the uncatalysed synthesis on, switch that synthesis off (its reverse stays), and see whether the set holds by itself.
From the fastest flow at which it holds, the flow is then raised in small steps: that gives k0, to 5%.
Usage: activated.py <folder with the sets> <processes> <out.json> <set> [<set> ...]"""
import json
import sys
import time
from concurrent.futures import ProcessPoolExecutor, as_completed
import numpy as np
from stiff import Flow

FLOWS = [1e-4, 3e-4] + [round(1e-3 * 1.3 ** k, 6) for k in range(12)]
GONE = 1e-6


def load(folder, name, plain):
    q = Flow(f'{folder}/{name}.json', plain)
    f = q.full
    food_in = (f.inputs == 0).any(1)
    q.is_cat = np.array(['catalytic synthesis' in k for k in f.kind]) & food_in
    q.is_plain = (f.kind == 'synthesis') & food_in
    return q


def letters(q, x):
    f = q.full
    T = np.zeros(len(f.letters))
    at = {c: i for i, c in enumerate(f.letters)}
    for i, s in enumerate(f.names):
        if s not in ('food', 'waste', 'Z', 'z') and x[i]:
            for c in s.rstrip('*'):
                T[at[c]] += x[i]
    return T


def describe(q, x):
    f = q.full
    v = f.k * np.prod(np.where(f.inputs >= 0, x[f.inputs], 1.0), axis=1)
    cat, plain = v[q.is_cat].sum(), v[q.is_plain].sum()
    T = letters(q, x)
    n = T.size // 2
    return dict(made=float(T.sum()), share=float(cat / max(cat + plain, 1e-300)), food=float(x[0]), waste=float(x[1]), activated=float(sum(x[i] for i, s in enumerate(f.names) if '*' in s)),
                letters=int((T > 0.01 * T.max()).sum()), smallest=float(T.min()), one_hand=float(abs(T[:n].sum() - T[n:].sum()) / T.sum()), hand=float(np.abs(T[:n] - T[n:]).sum() / T.sum()))


def point(a):
    folder, name, g = a
    t0 = time.time()
    q = load(folder, name, True)
    x = np.zeros(q.n)
    x[0] = q.y0
    x = q.run(x, g, 300 / g, settle=1e-5, kill=0)
    o = dict(set=name, g=g, on=describe(q, x), on_cut=q.cut)
    p = load(folder, name, False)
    assert p.full.names == q.full.names
    y = p.run(x, g, 1000 / g, settle=1e-6, kill=GONE)
    o['off'] = describe(p, y)
    o['holds'], o['off_cut'] = o['off']['made'] > 1e-3, p.cut
    o['minutes'] = (time.time() - t0) / 60
    return o, y


def raise_flow(a):
    """k0: raise the flow for as long as the set holds by itself."""
    folder, name, g, x = a
    t0 = time.time()
    p = load(folder, name, False)
    up = 1.3
    while up > 1.05:
        y = p.run(x, g * up, 1000 / (g * up), settle=1e-6, kill=GONE)
        if describe(p, y)['made'] > 1e-3:
            g, x = g * up, y
        else:
            up = np.sqrt(up)
    return dict(set=name, k0=float(g), **describe(p, x), minutes=(time.time() - t0) / 60)


if __name__ == '__main__':
    folder, procs, out, names = sys.argv[1], int(sys.argv[2]), sys.argv[3], sys.argv[4:]
    res, best = dict(points=[], k0=[]), {}
    short = lambda d: {k: float(f'{d[k]:.3g}') for k in ('made', 'share', 'food', 'letters', 'smallest', 'hand')}
    with ProcessPoolExecutor(procs) as ex:
        for done in as_completed([ex.submit(point, (folder, s, g)) for g in FLOWS[::-1] for s in names]):
            o, x = done.result()
            res['points'].append(o)
            if o['holds'] and o['g'] > best.get(o['set'], (0,))[0]:
                best[o['set']] = (o['g'], x)
            print(o['set'], o['g'], 'on:', short(o['on']), 'CUT' if o['on_cut'] else '', '| off:', o['holds'], 'CUT' if o['off_cut'] else '', short(o['off']), f"{o['minutes']:.1f} min", flush=True)
            json.dump(res, open(out, 'w'))
        for o in ex.map(raise_flow, [(folder, s, *best[s]) for s in names if s in best]):
            res['k0'].append(o)
            print('k0', o['set'], float(f"{o['k0']:.3g}"), short(o), f"{o['minutes']:.1f} min", flush=True)
            json.dump(res, open(out, 'w'))
