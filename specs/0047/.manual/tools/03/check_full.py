"""Checks soup.py against the full equations of the set: every substance, every reaction, nothing reduced, integrated in time.
For each set: just below k0 (3% lower) the set must hold, just above (3% higher) it must be washed out, and the settled amounts must be those of the reduced equations.
For sets that hold by themselves only at much lower flows, the collapse is checked instead: settled with the uncatalysed synthesis on at half of `stay`, then switched off.
The same for the start from food alone (either hand may win there), where the reduction is not exact on the way but only at the end.
Usage: check_full.py <folder with the sets> <k0.json> <processes> <set> [<set> ...]"""
import json
import sys
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from numba import njit
from clmset import Full, _rhs
from soup import Soup, Y0


@njit(cache=True)
def flow(x, g, t_end, k, inputs, ptr, who, change, tol):
    """Explicit Runge-Kutta 4(5) (Cash-Karp, as CLM's own choices) for dx/dt = reactions + g (inflow - x); x[0] is food."""
    t, h = 0.0, 1e-3
    inflow = np.zeros(x.size)
    inflow[0] = 10.0

    def f(v):
        return _rhs(np.maximum(v, 0.0), k, inputs, ptr, who, change) + g * (inflow - v)
    steps = 0
    while t < t_end and steps < 2_000_000:
        h = min(h, t_end - t)
        k1 = f(x)
        k2 = f(x + h * (k1 / 5))
        k3 = f(x + h * (3 / 40 * k1 + 9 / 40 * k2))
        k4 = f(x + h * (3 / 10 * k1 - 9 / 10 * k2 + 6 / 5 * k3))
        k5 = f(x + h * (-11 / 54 * k1 + 5 / 2 * k2 - 70 / 27 * k3 + 35 / 27 * k4))
        k6 = f(x + h * (1631 / 55296 * k1 + 175 / 512 * k2 + 575 / 13824 * k3 + 44275 / 110592 * k4 + 253 / 4096 * k5))
        y5 = x + h * (37 / 378 * k1 + 250 / 621 * k3 + 125 / 594 * k4 + 512 / 1771 * k6)
        y4 = x + h * (2825 / 27648 * k1 + 18575 / 48384 * k3 + 13525 / 55296 * k4 + 277 / 14336 * k5 + k6 / 4)
        e = np.abs(y5 - y4).sum() / (tol * 10.0)
        if e <= 1:
            t += h
            x = y5
        h *= min(4.0, max(0.2, 0.9 * (1 / max(e, 1e-12)) ** 0.2))
        steps += 1
    return x, steps


def expand(q, full, T, W, g):
    """Reduced state -> every substance."""
    a, a2, a3 = q.free(T, g)
    at = dict(zip(q.aa, a))
    x = np.zeros(len(full.names))
    for i, s in enumerate(full.names):
        if s == 'food':
            x[i] = Y0 - T.sum() - W
        elif s == 'waste':
            x[i] = W
        else:
            x[i] = np.prod([at[c] for c in s]) * (1.0 if len(s) == 1 else a2 if len(s) == 2 else a3)
    return x


def letters_in(full, aa, x):
    T = dict.fromkeys(aa, 0.0)
    for s, v in zip(full.names, x):
        if s not in ('food', 'waste'):
            for c in s:
                T[c] += v
    return np.array([T[c] for c in aa])


def job(a):
    folder, o = a
    q = Soup(f"{folder}/{o['set']}.json")
    out = dict(set=o['set'], k0=round(o['k0'], 4), start=round(o['start'], 4))
    if o['k0'] < 0.5 * o['stay']:                                               # the collapse: settled with the uncatalysed synthesis on, then switched off, at half of stay
        g = o['stay'] / 2
        on, off = (Full(f"{folder}/{o['set']}.json", plain_synthesis=p) for p in (True, False))
        x = np.zeros(len(on.names))
        x[0] = Y0
        x, _ = flow(x, g, 200 / g, on.k, on.inputs, on.ptr, on.who, on.change, 1e-8)
        a = letters_in(on, q.aa, x).sum()
        x, _ = flow(x, g, 1000 / g, off.k, off.inputs, off.ptr, off.who, off.change, 1e-8)
        R = q.holds(*q.holds(np.zeros(len(q.aa)), 0.0, g, plain=1.0), g)
        out['collapse: on, off, off reduced'] = (round(float(a), 4), round(float(letters_in(off, q.aa, x).sum()), 5), 0.0 if R is None else round(float(R[0].sum()), 5))
        return out
    T0 = np.array(o['amounts'])
    T0 *= o['total'] / T0.sum()
    for plain in (False, True):
        full = Full(f"{folder}/{o['set']}.json", plain_synthesis=plain)
        p = (full.k, full.inputs, full.ptr, full.who, full.change)
        for nm, c in (('below', 0.97), ('above', 1.03)):
            if not plain:
                g = o['k0'] * c
                r = q.holds(T0, o['waste'], g)
                x0 = expand(q, full, T0, o['waste'], o['k0'])
            else:
                g = o['start'] * c
                r = q.holds(np.zeros(len(q.aa)), 0.0, g, plain=1.0)
                x0 = np.zeros(len(full.names))
                x0[0] = Y0
            x, steps = flow(x0, g, 400 / g, *p, 1e-9)
            T = letters_in(full, q.aa, x)
            R = r[0] if r else np.zeros_like(T)
            h = T.size // 2
            diff = min(np.abs(T - R).sum(), np.abs(np.roll(T, h) - R).sum())                   # from food alone either hand may win
            out[('start ' if plain else 'hold ') + nm] = (round(float(T.sum()), 5), round(float(R.sum()), 5), f'{diff / max(R.sum(), 1e-2):.0e}')
    return out


if __name__ == '__main__':
    folder, data, procs = sys.argv[1], {o['set']: o for o in json.load(open(sys.argv[2]))}, int(sys.argv[3])
    with ProcessPoolExecutor(procs) as ex:
        for o in ex.map(job, [(folder, data[s]) for s in sys.argv[4:]]):
            print(o, flush=True)
