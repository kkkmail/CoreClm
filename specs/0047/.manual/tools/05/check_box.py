"""Check of box.py: counting every molecule against the smooth equations, for an open soup and for a growing compartment.
Usage: check_box.py <folder with the sets> <k0.json of round 3> [<set name> ...]"""
import json
import os
import sys
import numpy as np
from box import Set, Y0

folder, k0, *names = sys.argv[1:]
known = {o['set']: o for o in json.load(open(k0))}
for name in names or ['1000016002_1', '1000018001_39', '1000018001_29', '1000016002_22']:
    q, o, rng = Set(os.path.join(folder, name + '.json')), known[name], np.random.default_rng(1)
    g = P = o['k0'] / 2
    T, W = q.holds(np.array(o['amounts']), o['waste'], g, plain=1.0)
    for N in (100000, 1000000):
        B, mean = q.new(N).fill(T, W, g, N, rng), []
        for c in range(60):
            B.run(q.par(0.0, g=g), 0.5 / g, int(rng.integers(1 << 31)), V=N / Y0)
            if c >= 20:
                mean.append(B.letters() / (N / Y0))
        A = np.mean(mean, 0)
        print(f'{name} open soup, flow {g:.2f}, {N} molecules: all letters {T.sum():.3f} (smooth) {A.sum():.3f} (counted); sum of all differences between letters {np.abs(A - T).sum() / T.sum():.1%}', flush=True)
    T, W, calm = q.settle(T, W, P)
    N, rate = 200000, []
    B = q.new(2 * N + 1000).fill(T, W, P * T.sum() / Y0, N, rng)
    for c in range(12):
        size = B.size()
        rate.append(np.log(2 * N / size) / B.run(q.par(P), 1e9, int(rng.integers(1 << 31)), stop=2 * N))
        B.halve(int(rng.integers(1 << 31)))
    print(f'{name} growing compartment of {N}: rate of growth {P * T.sum() / Y0:.4f} (smooth) {np.mean(rate[4:]):.4f} +- {np.std(rate[4:]) / 8 ** .5:.4f} (counted)', flush=True)
