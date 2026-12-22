"""In which states can a growing compartment settle, and how fast does it grow in each of them? Smooth equations, all sets of round 3.
Usage: states.py <folder with the sets> <k0.json of round 3> <processes> <out.json> [<set name> ...]

For every set, wall P = 0.1, 0.3, 1, 3 and uncatalysed synthesis on (as in CLM) or off: 60 different starts (random mixtures, smaller teams, mixed hands), each followed until it settles.
A state counts only if it comes back after a push of 0.1%; the mirror image of a state is a state as well, because the reactions are symmetric.
    states   letters T, waste W, rate of growth, number of starts that ended there (the mirror image is listed separately with 0 starts if no start hit it)
    cut      starts not settled after 14,000 units of time (very slow, or swinging for ever); empty: starts that ended with less than 0.1% organic content (only possible with the synthesis off)"""
import json
import os
import sys
import traceback
from concurrent.futures import ProcessPoolExecutor, as_completed
import numpy as np
from box import Set, Y0

WALLS = (0.1, 0.3, 1.0, 3.0)
STARTS = 60


def start(q, rng, ok, k):
    """The random starts of round 4 (clm_roles.py)."""
    n = q.n
    team = ok.copy()
    if k % 3 == 0:
        for a in rng.permutation(n)[:rng.integers(1, n)]:
            less = team.copy()
            less[a] = False
            less = q.members(less)
            if less.any():
                team = less
    T = np.where(team, 1.0, 0.0)
    if k % 3 == 1:
        T[np.arange(n // 2) + n // 2 * rng.integers(0, 2, n // 2)] *= 0.01
    T = T * np.exp(rng.normal(0, 1.5 * rng.random(), n))
    return T * rng.uniform(1, 9) / T.sum(), 0.0


def mirror(T):
    h = T.size // 2
    return np.concatenate((T[h:], T[:h]))


def search(q, P, plain, rng, n_starts=STARTS, leak=0.0):
    ok, states, cut, empty = q.members(), [], 0, 0
    for k in range(n_starts):
        T, W, calm = q.settle(*start(q, rng, ok, k), P, plain, leak)
        if calm and T.sum() > 1e-3 * Y0:
            T, W, calm = q.settle(T * (1 + 1e-3 * rng.standard_normal(q.n)), W, P, plain, leak)
        if not calm:
            cut += 1
            continue
        if T.sum() < 1e-3 * Y0:
            empty += 1
            continue
        for s in states:
            if np.abs(s['T'] - T).sum() < 1e-3 * Y0:
                s['hits'] += 1
                break
        else:
            states.append(dict(T=T, W=W, hits=1))
            if np.abs(mirror(T) - T).sum() > 1e-3 * Y0:
                states.append(dict(T=mirror(T), W=W, hits=0))
    h = q.n // 2
    for s in states:
        T = s['T']
        s.update(rate=float(P * T.sum() / Y0), organic=float(T.sum() / Y0), hand=float(np.abs(T[:h] - T[h:]).sum() / T.sum()), letters=int((T > .01 * T.max()).sum()))
        s['T'], s['W'] = [float(v) for v in T], float(s['W'])
    return dict(states=sorted(states, key=lambda s: -s['rate']), cut=cut, empty=empty)


def job(path, name, seed):
    q, out = Set(path), dict(set=name)
    for P in WALLS:
        for plain in (1.0, 0.0):
            out[f'{P}/{plain:g}'] = search(q, P, plain, np.random.default_rng([seed, int(P * 10), int(plain)]))
    return out


def safe(a):
    try:
        return job(*a)
    except Exception:
        return dict(set=a[1], error=traceback.format_exc()[-900:])


if __name__ == '__main__':
    folder, k0, procs, dest, *names = sys.argv[1:]
    todo = [(os.path.join(folder, o['set'] + '.json'), o['set'], o['seed']) for o in json.load(open(k0)) if (o['set'] in names if names else o['id'] in (1000016002, 1000018001))]
    out = []
    with ProcessPoolExecutor(min(int(procs), len(todo))) as ex:
        for f in as_completed([ex.submit(safe, t) for t in todo]):
            o = f.result()
            if 'error' in o:
                print('FAILED', o['set'], o['error'], flush=True)
                continue
            out.append(o)
            print(o['set'], {k: ([round(s['rate'], 4) for s in v['states']], v['cut'], v['empty']) for k, v in o.items() if k != 'set'}, flush=True)
    json.dump(sorted(out, key=lambda o: o['set']), open(dest, 'w'))
