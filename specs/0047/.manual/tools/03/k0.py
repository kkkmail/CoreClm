"""Runs the soup test on many sets and writes one JSON record per set.
Usage: k0.py <folder with the sets> <processes> <out.json> [<default id or set name> ...]

For every set (flows g in CLM's units of 1 / time):
    members   letters that the set can make by itself, from the structure alone
    start     largest flow at which it takes over from food alone, with CLM's uncatalysed synthesis on; "takes over": more than half of the new letters are made by catalysis; to 2%
    stay      largest flow at which it stays once it has taken over, uncatalysed synthesis on; stay > start means that there is a threshold; to 1%
    k0        largest flow at which it holds by itself, uncatalysed synthesis off; to 1%. A search over many starts, so it can only be too low
    even      the same when both hands are kept exactly equal
    slower2, slower10   how many times slower the uncatalysed synthesis could be and still start the set from food alone, at a half and at a tenth of stay; 0 = it does not start there; to 10%
    seed      at half of k0, uncatalysed synthesis off: the share of the settled amount that is enough as a start; to 5%"""
import glob
import json
import os
import sys
import traceback
from concurrent.futures import ProcessPoolExecutor, as_completed
import numpy as np
from soup import Soup, Y0


def made_by_catalysis(q, T, W, g, plain=1.0):
    """Share of the new letters that comes from catalysed synthesis."""
    a, a2, a3 = q.free(T, g)
    F = Y0 - T.sum() - W
    cat = (q.Sk * a3 * a[q.Si[:, 1]] * a[q.Si[:, 2]] * a[q.Si[:, 3]]).sum() * F
    return float(cat / max(cat + plain * q.ks.sum() * F, 1e-300))


def climb(q, T, W, g, plain=0.0, even=False, fine=1.01):
    """Raise the flow in small steps from a settled state for as long as the set holds (plain off) or is mostly made by catalysis (plain on)."""
    half = T.size // 2

    def mirror(T):
        return np.tile((T[:half] + T[half:]) / 2, 2) if even else T
    T, up = mirror(T), 1.25
    while up > fine:
        r = q.holds(T, W, g * up, plain=plain, even=even)
        if r is None or (plain and made_by_catalysis(q, *r, g * up, plain) <= 0.5):
            up = np.sqrt(up)
        else:
            g, T, W = g * up, mirror(r[0]), r[1]
    return float(g), T, W


def starts(q, ok, rng, k, g):
    """The k-th start for flow g: 0 = the state with the uncatalysed synthesis on, 1 = both hands equal, then random mixtures of three kinds."""
    n = len(q.aa)
    if k == 0:
        r = q.holds(np.zeros(n), 0.0, g, plain=1.0)                         # what it looks like with the uncatalysed synthesis on
        return r
    team = ok.copy()
    if k % 3 == 0:                                                          # a smaller team that can still make itself
        for a in rng.permutation(n)[:rng.integers(1, n)]:
            less = team.copy()
            less[a] = False
            less = q.members(less)
            if less.any():
                team = less
    T = np.where(team, 1.0, 0.0)
    if k % 3 == 1 and k > 1:                                                # one hand per amino acid, the other 100 times rarer
        hand = rng.integers(0, 2, n // 2)
        T[np.arange(n // 2) + n // 2 * hand] *= 0.01
    if k > 1:
        T = T * np.exp(rng.normal(0, 1.5 * rng.random(), n))
    return T * (8.0 if k < 8 else rng.uniform(1, 9)) / T.sum(), 0.0


def by_itself(q, ok, on, stay, rng):
    """Largest flow at which the set holds with the uncatalysed synthesis off. Two searches, the better one counts."""
    found, even = [], 0.0
    for c in (0.1, 0.3):                                                        # a slow flow, then climb
        for k in range(12):
            r = q.holds(*starts(q, ok, rng, k, c * stay), c * stay)
            if r is not None:
                found.append(climb(q, *r, c * stay))
        r = q.holds(*starts(q, ok, rng, 1, c * stay), c * stay, even=True)
        if r is not None:
            even = max(even, climb(q, *r, c * stay, even=True)[0])
    best = max((v[0] for v in found), default=0.0)
    for g in np.geomspace(1.2 * stay, stay / 500, 20):                          # from fast to slow, the first flow at which any of 90 starts holds
        if g <= best:
            break
        r = next((r for r in (q.holds(*starts(q, ok, rng, k, g), g) for k in range(90)) if r is not None), None)
        if r is not None:
            found.append(climb(q, *r, g))
            break
    return found, even


def job(path):
    q = Soup(path)
    n = len(q.aa)
    half = n // 2
    ok = q.members()
    zero = np.zeros(n)
    o = dict(set=os.path.basename(path)[:-5], id=q.d['id'], seed=q.d['seed'], synth=len(q.Sk), destr=len(q.Dk), members=int(ok.sum()), start=0.0, stay=0.0, k0=0.0, even=0.0)
    lo, hi, x = None, None, 12.0
    while x > 1e-4:
        r = q.holds(zero, 0.0, x, plain=1.0)
        share = made_by_catalysis(q, *r, x)
        if share > 0.5:
            lo, on = x, r
            break
        hi, below = x, r
        x /= 1.5
    if lo is None:
        o['share_slow'] = share                                                 # never more than half, even in the slowest flow
        return o
    while hi and hi / lo > 1.02:
        x = np.sqrt(lo * hi)
        r = q.holds(zero, 0.0, x, plain=1.0)
        if made_by_catalysis(q, *r, x) > 0.5:
            lo, on = x, r
        else:
            hi, below = x, r
    o.update(start=float(lo), start_made=float(on[0].sum()), start_made_below=float(below[0].sum()))
    top = climb(q, *on, lo, plain=1.0)
    if ok.any():
        found, o['even'] = by_itself(q, ok, on, top[0], np.random.default_rng(q.d['seed']))
        if found:
            g, T, W = max(found, key=lambda v: v[0])
            other = climb(q, T, W, g, plain=1.0)
            top = max(top, other, key=lambda v: v[0])
            a, a2, a3 = q.free(T, g)
            s = a.sum()
            o.update(k0=g, tops=sorted(round(v[0], 5) for v in found), total=float(T.sum()), waste=float(W), food=float(Y0 - T.sum() - W), letters=int((T > 0.01 * T.max()).sum()),
                     hand=float(np.abs(T[:half] - T[half:]).sum() / T.sum()), one_hand=float(abs(T[:half].sum() - T[half:].sum()) / T.sum()),
                     free=float(s), pairs=float(2 * a2 * s * s), triples=float(3 * a3 * s ** 3), amounts=[float(v) for v in T])
            r = q.holds(T, W, g / 2)
            o['half'] = r is not None                                           # False: it holds at k0 but not at half of it
            if r is not None:
                lo, hi = 1e-4, 1.0
                while hi / lo > 1.05:
                    x = np.sqrt(lo * hi)
                    if q.holds(r[0] * x, r[1] * x, g / 2) is None:
                        lo = x
                    else:
                        hi = x
                o.update(seed_share=float(hi), seed_amount=float(hi * r[0].sum()), settled=float(r[0].sum()))
    o.update(stay=top[0], stay_made=float(top[1].sum()))
    for nm, x in (('slower2', top[0] / 2), ('slower10', top[0] / 10)):
        o[nm] = 0.0
        r = q.holds(zero, 0.0, x, plain=1.0)
        if made_by_catalysis(q, *r, x) > 0.5:
            a1, b1 = 1e-6, 1.0                                                  # takes over at b1, not at a1
            while b1 / a1 > 1.1:
                c = np.sqrt(a1 * b1)
                r = q.holds(zero, 0.0, x, plain=c)
                if r is not None and made_by_catalysis(q, *r, x, c) > 0.5:
                    b1 = c
                else:
                    a1 = c
            o[nm] = float(1 / b1)
    o['unsettled'] = q.unsettled                                  # number of runs that were cut off before they settled
    return o


def safe(path):
    try:
        return job(path)
    except Exception:
        return dict(set=os.path.basename(path)[:-5], error=traceback.format_exc()[-900:])


if __name__ == '__main__':
    files = sorted(glob.glob(os.path.join(sys.argv[1], '*.json')))
    ids = set(sys.argv[4:])
    files = [f for f in files if not ids or os.path.basename(f).split('_')[0] in ids or os.path.basename(f)[:-5] in ids]
    out = []
    with ProcessPoolExecutor(min(int(sys.argv[2]), max(len(files), 1))) as ex:
        for done in as_completed([ex.submit(safe, f) for f in files]):
            o = done.result()
            if 'error' in o:
                print('FAILED', o['set'], o['error'], file=sys.stderr, flush=True)
                continue
            out.append(o)
            print({k: (round(v, 4) if isinstance(v, float) else v) for k, v in o.items() if k not in ('amounts', 'tops')}, flush=True)
            if len(out) % 25 == 0 or len(out) == len(files):
                json.dump(sorted(out, key=lambda o: (o['id'], o['seed'])), open(sys.argv[3], 'w'))
    json.dump(sorted(out, key=lambda o: (o['id'], o['seed'])), open(sys.argv[3], 'w'))
