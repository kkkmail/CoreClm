"""The measure applied to real CLM sets: content of the soup, say of its catalysts, what is remembered.
Usage: clm_roles.py <folder with the sets> <k0.json of round 3> <processes> <out.json> [<default id> ...]

content    share of the material that is organic (letters in all forms) after 300 turnovers, starting from food and a trace (1e-6) of unequal hands, with and without the catalysts. Without them
           it is just 0.04 / (0.04 + flow): 40 letters, each with the uncatalysed rate 0.001 that CLM was given
say        what a catalyst of synthesis decides about the letter it makes (swap test over all chains of three, all with the same weight), and how many random chains are catalysts at all
memory     bits about a mother letter that are left after k generations. A new letter has the three letters of its catalyst as mothers, one third each. All letters have the same weight.
states     number of different settled states that 60 different starts end in, uncatalysed synthesis off, at half of k0; log2 of it is what the soup as a whole can remember"""
import glob
import json
import os
import sys
import traceback
from concurrent.futures import ProcessPoolExecutor, as_completed
import numpy as np
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '03'))
from soup import Soup, Y0                                                       # noqa: E402  the test of round 3, unchanged

GEN = [1, 2, 3, 5, 10, 20, 50]
STARTS = 60
FLOWS = [0.001, 0.003, 0.01, 0.03, 0.1, 0.3, 1.0]


def info(J):
    """Bits that the row says about the column, every column having the same weight."""
    J = J[:, J.sum(0) > 0]
    p = J / J.sum(0) / J.shape[1]
    m = p.sum(0, keepdims=True) * p.sum(1, keepdims=True)
    ok = p > 0
    return float((p[ok] * np.log2(p[ok] / m[ok])).sum())


def start(q, rng, ok, k):
    n = len(q.aa)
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


def job(path, old):
    q = Soup(path)
    n, half = len(q.aa), len(q.aa) // 2
    o = dict(set=old['set'], id=old['id'], k0=old['k0'], stay=old['stay'], content={}, content_plain={})
    Sk, Dk = q.Sk, q.Dk
    trace = 1e-6 * np.random.default_rng(1).random(n)
    for g in FLOWS:
        T, W = q.run(trace, 0.0, g, 1.0, 300 / g)
        o['content'][g] = float(T.sum() / Y0)
        q.Sk, q.Dk = Sk * 0, Dk * 0
        T, W = q.run(trace, 0.0, g, 1.0, 300 / g)
        o['content_plain'][g] = float(T.sum() / Y0)
        q.Sk, q.Dk = Sk, Dk
    # say: product letter against the chain, all 8 n^3 chains dosed alike; only catalysts give events
    table = np.zeros((q.Si.shape[0], n))
    chains = [tuple(c) for c in q.Si[:, 1:]]
    num = {c: i for i, c in enumerate(dict.fromkeys(chains))}
    for c, s, k in zip(chains, q.Si[:, 0], q.Sk):
        table[num[c], s] += k
    table = table[:len(num)]
    o.update(catalysts=len(num), share=len(num) / n ** 3, say=info(table.T))
    if old['k0'] <= 0:
        return o
    g, ok, rng = old['k0'] / 2, q.members(), np.random.default_rng(old['seed'])
    T0 = np.array(old['amounts'])
    r = q.holds(T0, old['waste'], g)
    if r is None:
        o['falls'] = True
        return o
    T, W = r
    a, a2, a3 = q.free(T, g)
    F = Y0 - T.sum() - W
    amount = a3 * a[q.Si[:, 1]] * a[q.Si[:, 2]] * a[q.Si[:, 3]]                 # of the chain that catalyses reaction j
    made = amount * q.Sk * F                                                    # letters per unit time by reaction j
    with np.errstate(divide='ignore', invalid='ignore'):
        M = np.zeros((n, n))                                                    # new letters i per unit of time and per letter j present, one third of the credit to each letter of the catalyst
        for c in (1, 2, 3):
            np.add.at(M, (q.Si[:, 0], q.Si[:, c]), made / 3)
        there = T > 1e-9 * T.sum()
        M = np.where(there, M / np.where(there, T, 1.0), 0.0)
    ids = np.flatnonzero(there & (M.sum(0) > 0))
    if ids.size:
        step, res = np.eye(n)[:, ids], []
        for k in range(1, max(GEN) + 1):
            step = M @ step
            step /= np.where(step.sum(0) > 0, step.sum(0), 1.0)                 # every mother letter keeps the same weight, however many descendants it has
            if k in GEN:
                res.append(info(step))
        o.update(memory=res, start_bits=float(np.log2(ids.size)))
    work, per, own = {}, {}, {}                                                 # per catalyst, summed over all reactions that it helps
    for j, c in enumerate(chains):
        work[c] = work.get(c, 0.0) + made[j]
        per[c] = per.get(c, 0.0) + q.Sk[j] * F / (2 * q.b + g)                  # letters that one chain makes before it falls apart or leaves
        own[c] = own.get(c, False) or q.Si[j, 0] in c
    w = np.sort(np.array(list(work.values())))[::-1]
    o.update(total=float(T.sum()), hand=float(np.abs(T[:half] - T[half:]).sum() / T.sum()), work90=int(np.searchsorted(np.cumsum(w) / w.sum(), 0.9) + 1), letters=int((T > 0.01 * T.max()).sum()))
    mass = {c: amount[j] for j, c in enumerate(chains)}
    o.update(per_life=float(sum(per[c] * mass[c] for c in per) / sum(mass.values())), own=float(np.mean(list(own.values()))))
    # states
    def push(r):                                                                # a state counts only if it comes back after a push of 0.1%
        return q.holds(r[0] * (1 + 1e-3 * rng.standard_normal(n)), r[1], g) if r is not None else None
    states = []
    for k in range(STARTS + 1):
        r = push((T, W) if k == 0 else q.holds(*start(q, rng, ok, k), g))
        if r is not None:
            for s in (r[0], np.concatenate((r[0][half:], r[0][:half]))):        # the mirror image is a state as well, because the reactions are symmetric
                if not any(np.abs(s - t).sum() < 1e-3 * Y0 for t in states):
                    states.append(s)
        if q.unsettled > 20:
            break
    o.update(states=len(states), unsettled=q.unsettled)
    return o


def safe(a):
    try:
        return job(*a)
    except Exception:
        return dict(set=a[1]['set'], error=traceback.format_exc()[-900:])


if __name__ == '__main__':
    old = {o['set']: o for o in json.load(open(sys.argv[2]))}
    ids = set(sys.argv[5:])
    todo = [(os.path.join(sys.argv[1], s + '.json'), o) for s, o in old.items() if not ids or str(o['id']) in ids]
    out = []
    with ProcessPoolExecutor(min(int(sys.argv[3]), len(todo))) as ex:
        for f in as_completed([ex.submit(safe, t) for t in todo]):
            o = f.result()
            if 'error' in o:
                print('FAILED', o['set'], o['error'], file=sys.stderr, flush=True)
            else:
                out.append(o)
                print(json.dumps(o), flush=True)
    json.dump(sorted(out, key=lambda o: o['set']), open(sys.argv[4], 'w'))
