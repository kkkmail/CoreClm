"""Do compartments help a soup that cannot start by itself? Exact master equation, no random numbers.

One substance X stands for "organic, made by the set". A compartment holds N molecules, x of them X, the rest food. Per unit of time
    food -> X     (N - x) (s + K x(x-1)(x-2) / N^3)       s: uncatalysed; K: catalysed, three X have to meet, as in a CLM catalyst of three letters
    X -> food     g_in x                                   X leaves or falls apart and food comes in; in the open soup the same with g = 1, so time is counted in lifetimes of X there
Compartments form by enclosing the soup as it is, and burst at rate d, whatever is in them.
    soup: dz/dt = (1 - z)(s + K z^3) - z + phi / (1 - phi) (d (z_b - z) + leak g_in m)
          phi: share of the volume in compartments;  m: mean share of X over all compartments alive at one moment, which is also their mean when they burst
          z_b = m: the content goes back into the soup;  z_b = 0: it is lost (the compartment sinks) and pure food takes its place
          leak = 1: what X loses through the wall reaches the soup;  leak = 0: it is gone
The state is found by iteration from a soup without catalysis. Usage: compartments.py <out.json> <processes>"""
import json
import sys
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from scipy.linalg import solve_banded
from scipy.optimize import brentq
from scipy.stats import binom


def low(s, K, extra=0.0, z2=0.0, gain=0.0):
    """Smallest steady share of X in the open soup; extra = rate of exchange with compartments whose content is z2; gain = X that leaks in."""
    f = lambda z: (1 - z) * (s + K * z ** 3) - z + extra * (z2 - z) + gain * (1 - z)                            # noqa: E731
    zs = np.concatenate((np.geomspace(1e-9, 1e-2, 400), np.linspace(1e-2, 1, 4000)[1:]))
    i = int(np.argmax(f(zs) <= 0))
    return brentq(f, zs[i - 1], zs[i]) if i else zs[0]


def inside(N, s, K, gin, d, z):
    """Mean share of X over all compartments alive at one moment, if each starts as a random sample of a soup with share z."""
    x = np.arange(N + 1.0)
    up = (N - x) * (s + K * x * (x - 1) * (x - 2) / N ** 3)
    dn = gin * x
    ab = np.zeros((3, N + 1))                                                   # (d + up + dn) p - inflow = d p0
    ab[1] = d + up + dn
    ab[0, 1:] = -dn[1:]
    ab[2, :-1] = -up[:-1]
    return float(solve_banded((1, 1), ab, d * binom.pmf(x, N, z)) @ x / N)


def settle(N, s, K, phi, d, gin=1.0, lost=False, leak=0.0):
    z = low(s, K)
    for k in range(5000):
        m = inside(N, s, K, gin, d, z)
        e = phi / (1 - phi)
        new = low(s, K, e * d, 0.0 if lost else m, e * leak * gin * m)
        if abs(new - z) < 1e-10 + 1e-7 * z:
            break
        z = new
    return new, m


def needed(a):
    """Smallest uncatalysed rate s at which the whole open soup takes over, with the best of several burst rates and sizes."""
    K, phi, gin, lost, leak = a
    best = (9.0, 0, 0)
    for d in (1e-3, 1e-2, .1, 1.0):
        for N in (30, 100, 300):
            lo, hi = 1e-4, .3
            while hi / lo > 1.01:
                mid = np.sqrt(lo * hi)
                lo, hi = (lo, mid) if settle(N, mid, K, phi, d, gin, lost, leak)[0] > .5 else (mid, hi)
            best = min(best, (float(hi), d, N))
    return dict(K=K, phi=phi, gin=gin, lost=lost, leak=leak, s=best[0], d=best[1], N=best[2])


def job(a):
    z, m = settle(*a)
    return dict(N=a[0], s=a[1], K=a[2], d=a[4], gin=a[5], soup=z, inside=m)


if __name__ == '__main__':
    Ns, ds = (10, 20, 30, 50, 100, 300, 2000), (1e-4, 1e-3, 1e-2, .1)
    grid = [(N, s, K, .01, d, gin) for gin in (1.0, .3) for K in (20.0, 50.0) for s in (1e-3, 1e-2, 3e-2) for N in Ns for d in ds]
    ask = [(K, phi, gin, lost, leak) for K in (20.0, 50.0) for phi in (.01, .1, .3) for gin, lost, leak in ((1.0, False, 0.0), (.3, False, 0.0), (.3, True, 0.0), (.3, True, 1.0), (.3, False, 1.0))]
    with ProcessPoolExecutor(int(sys.argv[2])) as ex:
        res, need = list(ex.map(job, grid, chunksize=4)), list(ex.map(needed, ask))
        bare = dict(zip((20.0, 50.0), ex.map(needed, [(K, 1e-9, 1.0, False, 0.0) for K in (20.0, 50.0)])))
    json.dump(dict(grid=res, needed=need, bare={str(k): v for k, v in bare.items()}), open(sys.argv[1], 'w'))
    pick = {(r['gin'], r['K'], r['s'], r['N'], r['d']): r for r in res}
    print('share of X inside the compartments; 1% of the volume in compartments, content goes back; life of a compartment 10,000 / 1000 / 100 / 10 lifetimes of X')
    for gin, text in ((1.0, 'the wall only encloses: X is lost inside as fast as outside'), (.3, 'the wall keeps X: lost 3.3 times more slowly inside')):
        print(text)
        for K in (20.0, 50.0):
            for s in (1e-3, 1e-2, 3e-2):
                print(f'  K {K:.0f} s {s:g}: open soup {low(s, K):.3f}; ' + '; '.join(f'N={N}: ' + ' '.join(f"{pick[gin, K, s, N, d]['inside']:.2f}" for d in ds) for N in Ns))
    print('\nsmallest uncatalysed rate s at which the WHOLE soup takes over (best of life 1 to 1000 lifetimes and N = 30, 100, 300), as a share of what it needs without compartments')
    print('without compartments: ' + ', '.join(f'K = {K:.0f}: s = {v["s"]:.4f}' for K, v in bare.items()))
    names = {(1.0, False, 0.0): 'wall only encloses, content goes back', (.3, False, 0.0): 'wall keeps X, content goes back', (.3, True, 0.0): 'wall keeps X, content is lost', (.3, True, 1.0): 'content is lost, but what leaks reaches the soup', (.3, False, 1.0): 'content goes back and leak reaches the soup'}
    for k, text in names.items():
        print(f'  {text:50s}' + '  '.join(f"K={r['K']:.0f} phi={r['phi']:g}: {r['s'] / bare[r['K']]['s']:.2f} (life {1 / r['d']:.0f}, N {r['N']})" for r in need if (r['gin'], r['lost'], r['leak']) == k))
