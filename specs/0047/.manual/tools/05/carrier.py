"""What carries the state of a compartment: which letters there are, or the chains that they form? Every molecule counted.
Usage: carrier.py <folder with the sets> <states.json> <processes> <out.json> [<size N>]

Compartments of N = 100,000 molecules at wall P = 1, 12 per state. Before the start
    whole    nothing is changed
    broken   every pair and every chain of three is broken into its letters, so no catalyst is left
    swapped  the chains are thrown away and replaced by the chains of another state (the next one in the list); the free letters stay. The amount of material that is moved is counted.
Then three splittings, and the smooth equations say in which state it would settle. Also: how many working catalyst chains a compartment has, per 10,000 molecules.
    working = mean number of copies of a catalyst chain, weighted by the letters that it makes"""
import json
import os
import sys
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from box import Set, Y0, N1, NP, NT, NF
from lines import which

LINES, P = 12, 1.0


def job(path, name, states, k, N, seed):
    q, rng = Set(path), np.random.default_rng(seed)
    out = dict(set=name, k=k, states=len(states), rate=states[k]['rate'])
    s, other = states[k], states[(k + 1) % len(states)]
    par = q.par(P)
    for how in ('whole', 'broken', 'swapped'):
        kept, moved = 0, []
        for _ in range(LINES):
            B = q.new(2 * N + 100).fill(s['T'], s['W'], s['rate'], N, rng)
            size = B.size()
            if how == 'broken':
                B.a[:] = B.letters()
                B.m[NP] = B.m[NT] = 0
                B.m[N1] = B.a.sum()
            if how == 'swapped':
                A = q.new(2 * N + 100).fill(other['T'], other['W'], other['rate'], N, rng)
                B.p, B.t, B.m[NP], B.m[NT] = A.p, A.t, A.m[NP], A.m[NT]
                moved.append((2 * A.m[NP] + 3 * A.m[NT]) / (B.a.sum() + 2 * A.m[NP] + 3 * A.m[NT]))
                B.m[NF] = max(B.m[NF] + size - B.size(), 0)
            for _ in range(3):
                B.run(par, 100.0, int(rng.integers(1 << 31)), stop=2 * N)
                B.halve(int(rng.integers(1 << 31)))
            kept += which(q, states, *B.content(), P) == k
        out[how] = kept / LINES
        if moved:
            out['moved'] = float(np.mean(moved))
    T = np.array(s['T'])
    a, a2, a3 = q.free(T, s['rate'])
    F = Y0 - T.sum() - s['W']
    n = a3 * np.array([a[c // q.n // q.n] * a[c // q.n % q.n] * a[c % q.n] for c in q.cats]) * 1000  # copies per 10,000 molecules, V = 1000
    w = n * q.syn_sum * F
    out.update(working=float((n * w).sum() / w.sum()), kinds=float(w.sum() ** 2 / (w ** 2).sum()), per_life=float((q.syn_sum * F / (2 * q.b) * w).sum() / w.sum()))
    return out


if __name__ == '__main__':
    folder, src, procs, dest = sys.argv[1:5]
    size = int(sys.argv[5]) if len(sys.argv) > 5 else 100000
    todo = [(os.path.join(folder, o['set'] + '.json'), o['set'], o['1.0/1']['states'], k, size, 100 * i + k) for i, o in enumerate(json.load(open(src))) if len(o['1.0/1']['states']) > 1 for k in range(len(o['1.0/1']['states']))]
    with ProcessPoolExecutor(int(procs)) as ex:
        out = list(ex.map(job, *zip(*todo)))
    json.dump(out, open(dest, 'w'))
    print(f"{len(out)} states of {len({o['set'] for o in out})} sets. Share of compartments that are in their first state after three splittings: " + ', '.join(f"{h} {np.mean([o[h] for o in out]):.3f}" for h in ('whole', 'broken', 'swapped')))
    print(f"swapped: the foreign chains are {np.mean([o['moved'] for o in out]):.2f} of all organic material in the compartment")
    print(f"per 10,000 molecules: copies of a working catalyst chain, median {np.median([o['working'] for o in out]):.2f}, quartiles {np.percentile([o['working'] for o in out], [25, 75]).round(2)}; catalysts that share the work, median {np.median([o['kinds'] for o in out]):.1f}; letters that one chain makes before it breaks, median {np.median([o['per_life'] for o in out]):.0f}")
