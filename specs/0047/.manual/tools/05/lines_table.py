"""Summary of the heredity test. Usage: lines_table.py <lines.json> <states.json> <folder with the sets> [<wall P>]"""
import json
import os
import sys
import numpy as np
from box import Set, Y0
from lines import GEN, SIZES

d = json.load(open(sys.argv[1]))
P = float(sys.argv[4]) if len(sys.argv) > 4 else 1.0
states = {o['set']: o[f'{P}/1']['states'] for o in json.load(open(sys.argv[2]))}


def catalysts(name):
    """Chains that catalyse synthesis in 10,000 units of material, all kinds together, mean number at rest; the state with the fewest counts."""
    q = Set(os.path.join(sys.argv[3], name + '.json'))
    out = []
    for s in states[name]:
        a, a2, a3 = q.free(np.array(s['T']), s['rate'])
        c = q.cats[q.syn_sum > 0]
        out.append(a3 * float((a[c // q.n // q.n] * a[c // q.n % q.n] * a[c % q.n]).sum()) * 1e4 / Y0)
    return min(out)


full = {o['set']: np.log2(len(o['rates'])) for o in d}
two = [o for o in d if max(o['rates']) > 1.01 * min(o['rates'])]
print(f"{len(d)} sets with more than one state; bits at the start: 1 in {sum(v == 1 for v in full.values())}, 1.6 in {sum(1 < v < 2 for v in full.values())}, 2 or more in {sum(v >= 2 for v in full.values())}")
print('size N   share of the bits left after ' + ', '.join(map(str, GEN)) + ' splittings (mean over sets)   same state after 10    time per splitting    sets that keep half of their bits for 10 splittings')
for N in SIZES:
    o = [x for x in d if str(N) in x['sizes'] and 'bits' in x['sizes'][str(N)]]
    if not o:
        continue
    v = np.array([np.array(x['sizes'][str(N)]['bits']) / full[x['set']] for x in o])
    same = [np.mean([t[i] / sum(t) for i, t in enumerate(x['sizes'][str(N)]['table'][2])]) for x in o]
    time = [np.mean(x['sizes'][str(N)]['time']) for x in o]
    other = np.mean([sum(t[-1] for t in x['sizes'][str(N)]['table'][2]) / sum(map(sum, x['sizes'][str(N)]['table'][2])) for x in o])
    slow = sum(sum(x['sizes'][str(N)]['slow']) for x in o)
    print(f'{N:7d}   ' + '  '.join(f'{m:.2f}' for m in v.mean(0)) + f'   {np.mean(same):.2f}   {np.median(time):.2f}   {sum(v[:, 2] >= .5)} of {len(o)}   (in none of the known states {other:.3f}; compartments that did not double in time {slow})')


def loss(x, N):
    """Chance per splitting to leave the state, for every state: from the share that is still there after 3 splittings (or 10, if nearly nothing was lost after 3)."""
    out = []
    for i in range(len(x['rates'])):
        t3, t10 = (x['sizes'][str(N)]['table'][k][i] for k in (1, 2))
        p3, p10 = t3[i] / sum(t3), t10[i] / sum(t10)
        out.append(1 - p10 ** .1 if p3 > .9 else 1 - max(p3, .5 / sum(t3)) ** (1 / 3))
    return out


print('\nsize needed: smallest size at which half of the bits is left after 10 splittings (line between two sizes), and number of catalyst chains in a compartment of this size')
need, cat = [], []
for x in d:
    y = [x['sizes'][str(N)]['bits'][2] / full[x['set']] if str(N) in x['sizes'] and 'bits' in x['sizes'][str(N)] else np.nan for N in SIZES]
    k = next((i for i, v in enumerate(y) if v >= .5), None)
    if k is None:
        need.append(np.inf)
        continue
    if k == 0:
        need.append(SIZES[0])
    else:
        a, b = y[k - 1], y[k]
        need.append(float(np.exp(np.log(SIZES[k - 1]) + (.5 - a) / (b - a) * np.log(SIZES[k] / SIZES[k - 1]))))
    cat.append(need[-1] / 1e4 * catalysts(x['set']))
need = np.array(need)
print('  quartiles ' + ', '.join(f'{v:.0f}' for v in np.percentile(np.where(np.isinf(need), 1e9, need), [10, 25, 50, 75, 90])) + f'  (10%, 25%, 50%, 75%, 90%); not reached: {int(np.isinf(need).sum())}; catalysts of synthesis at this size, all kinds together, in the state with the fewest: median {np.median(cat):.1f}, quartiles {np.percentile(cat, [25, 75]).round(1)}')
print('\nis the faster state also the one that is kept better? sets with rates that differ by more than 1%; chance per splitting to leave the fastest and the slowest state')
for N in (10000, 30000, 100000):
    if not any(str(N) in x['sizes'] for x in two):
        continue
    a = np.array([(lambda v: (v[int(np.argmax(x['rates']))], v[int(np.argmin(x['rates']))]))(loss(x, N)) for x in two if 'bits' in x['sizes'].get(str(N), {})])
    if len(a):
        print(f'  N = {N}: fastest {np.median(a[:, 0]):.3f}, slowest {np.median(a[:, 1]):.3f} (median); fastest kept better in {int((a[:, 0] < a[:, 1]).sum())}, worse in {int((a[:, 0] > a[:, 1]).sum())} of {len(a)}')
