"""Is the state of a compartment passed on when it splits? Every molecule counted; no copying of chains, no selection.
Usage: lines.py <folder with the sets> <states.json> <wall P> <processes> <out.json> [<largest size>]

Only sets with at least two states at this wall (uncatalysed synthesis on). From every state, compartments of N molecules start, each with a random sample of the settled content. Each grows to
2 N and splits, and one of its two halves is followed, 20 times in a row. After 1, 3, 10 and 20 splittings the smooth equations say in which state the content would settle.
    table    for each of these moments: how many lines from state i are in state j; the last column counts everything that is none of the known states
    bits     what the state at that moment says about the state at the start, all starting states with the same weight (the test "wait" of 006)
    slow     how often a compartment had not doubled after 100 / P units of time; it then goes on without splitting"""
import json
import os
import sys
import traceback
from concurrent.futures import ProcessPoolExecutor, as_completed
import numpy as np
from box import Set, Y0

SIZES = (300, 1000, 3000, 10000, 30000, 100000, 300000)
LINES = {300: 40, 1000: 40, 3000: 40, 10000: 40, 30000: 40, 100000: 24, 300000: 12}
GEN = (1, 3, 10, 20)


def bits(table):
    """Information in bits that the column says about the row, all rows with the same weight."""
    p = np.asarray(table, float)
    p = p / p.sum(1, keepdims=True)
    m = p.mean(0)
    with np.errstate(divide='ignore', invalid='ignore'):
        return float(np.where(p > 0, p * np.log2(p / m), 0.0).sum(1).mean())


def which(q, states, T, W, P, leak=0.0):
    """Number of the state in which this content would settle; len(states) if it is none of them."""
    T, W, _ = q.settle(T, W, P, 1.0, leak, )
    d = [np.abs(np.asarray(s['T']) - T).sum() for s in states]
    k = int(np.argmin(d))
    return k if d[k] < 0.01 * Y0 else len(states)


def job(path, name, states, P, N, k, seed):
    q, rng = Set(path), np.random.default_rng([seed, N, k])
    L, s = LINES[N], states[k]
    table, slow, time = np.zeros((len(GEN), len(states) + 1), int), 0, []
    par = q.par(P)
    for _ in range(L):
        B = q.new(2 * N + 100).fill(s['T'], s['W'], s['rate'], N, rng)
        for c in range(1, GEN[-1] + 1):
            t = B.run(par, 100 / P, int(rng.integers(1 << 31)), stop=2 * N)
            time.append(t)
            if B.size() >= 2 * N:
                B.halve(int(rng.integers(1 << 31)))
            else:
                slow += 1
            if c in GEN:
                table[GEN.index(c), which(q, states, *B.content(), P)] += 1
    return dict(set=name, N=N, k=k, table=table.tolist(), slow=slow, time=float(np.mean(time)))


def safe(a):
    try:
        return job(*a)
    except Exception:
        return dict(set=a[1], N=a[4], k=a[5], error=traceback.format_exc()[-900:])


if __name__ == '__main__':
    folder, src, P, procs, dest, *more = sys.argv[1:]
    top = int(more[0]) if more else SIZES[-1]
    todo, sets = [], {}
    for i, o in enumerate(json.load(open(src))):
        st = o[f'{float(P)}/1']['states']
        if len(st) > 1:
            sets[o['set']] = dict(set=o['set'], rates=[s['rate'] for s in st], hands=[s['hand'] for s in st], letters=[s['letters'] for s in st], sizes={})
            todo += [(os.path.join(folder, o['set'] + '.json'), o['set'], st, float(P), N, k, i) for N in SIZES if N <= top for k in range(len(st))]
    todo.sort(key=lambda a: -a[4])
    print(len(sets), 'sets,', len(todo), 'jobs', flush=True)
    with ProcessPoolExecutor(int(procs)) as ex:
        for j, f in enumerate(as_completed([ex.submit(safe, t) for t in todo])):
            o = f.result()
            if 'error' in o:
                print('FAILED', o, flush=True)
                continue
            sets[o['set']]['sizes'].setdefault(str(o['N']), {})[o['k']] = o
            if j % 50 == 0:
                print(j, o['set'], o['N'], o['k'], o['table'], o['slow'], round(o['time'], 2), flush=True)
    for s in sets.values():
        for N, v in s['sizes'].items():
            if len(v) < len(s['rates']):
                continue
            v = [v[k] for k in range(len(s['rates']))]
            tables = np.array([o['table'] for o in v]).transpose(1, 0, 2)       # moment, from, to
            s['sizes'][N] = dict(table=tables.tolist(), bits=[bits(t) for t in tables], slow=[o['slow'] for o in v], time=[o['time'] for o in v])
    json.dump(list(sets.values()), open(dest, 'w'))
