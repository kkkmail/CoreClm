"""Summary of the selection and the pool experiment. Usage: ponds_table.py <select.json or pool.json, or the log of either> <states.json>"""
import collections
import json
import sys
import numpy as np

rows = [json.loads(v) for v in open(sys.argv[1]) if v[0] == '{'] if sys.argv[1].endswith('log') else json.load(open(sys.argv[1]))
states = {o['set']: o['1.0/1']['states'] for o in json.load(open(sys.argv[2]))}
print(f"{len(rows)} runs, failed: {sum('error' in o for o in rows)}")
rows = [o for o in rows if 'error' not in o]


def groups(name):
    """For every state: 0 = as fast as the fastest (a state and its mirror image are equally fast), 1 = slower."""
    r = np.array([s['rate'] for s in states[name]])
    return r, (r > r.max() * .999)


def fast(name, counts):
    r, top = groups(name)
    c = np.array(counts, float)
    return c[:-1][top].sum() / max(c.sum(), 1)


def rate(name, counts):
    """Mean rate of growth of the population, as a share of that of the fastest state (compartments in none of the known states are left out)."""
    r, _ = groups(name)
    c = np.array(counts[:-1], float)
    return (c * r).sum() / max(c.sum(), 1) / r.max()


if rows[0]['job'][0] == 'select':
    g = collections.defaultdict(list)
    for o in rows:
        _, name, N, M, begin, rule, seed = o['job']
        g[begin, N, rule].append((name, o['course']))
    print('share of compartments in the fastest state (a state and its mirror image together), mean over the sets, at the start and after 3, 10, 20, 30 splittings per compartment; then the sets in which it is above 90% / below 10% at the end')
    for k in sorted(g, key=str):
        v = [(n, c) for n, c in g[k] if len(c) == 5]
        f = np.array([[fast(n, c[2]) for c in course] for n, course in v])
        q = np.array([[rate(n, c[2]) for c in course] for n, course in v])
        print(f"  start {k[0]:5s} N = {k[1]:6d} {k[2]:8s} ({len(v)} sets" + (f', {len(g[k]) - len(v)} too slow' if len(v) < len(g[k]) else '') + '): ' + ' '.join(f'{x:.2f}' for x in f.mean(0)) + f'   >90%: {int((f[:, -1] > .9).sum())}  <10%: {int((f[:, -1] < .1).sum())}   growth as share of the fastest: {q[:, 0].mean():.2f} -> {q[:, -1].mean():.2f}')
    end = {(o['job'][1], o['job'][4], o['job'][2], o['job'][5]): fast(o['job'][1], o['course'][-1][2]) for o in rows}
    for N in (3000, 10000, 30000, 100000):
        p = [(end[n, 'even', N, 'compete'], end[n, 'even', N, 'alone']) for n in states if (n, 'even', N, 'compete') in end and (n, 'even', N, 'alone') in end]
        print(f"  N = {N}: with competition higher than without in {sum(a > b + .05 for a, b in p)}, lower in {sum(a < b - .05 for a, b in p)}, equal within 5% in {sum(abs(a - b) <= .05 for a, b in p)} of {len(p)} sets")
    p = [(end[n, 'even', 30000, 'compete'], end[n, 'even', 30000, 'alone'], end[n, 'even', 30000, 'reverse']) for n in states if (n, 'even', 30000, 'reverse') in end and (n, 'even', 30000, 'alone') in end and (n, 'even', 30000, 'compete') in end]
    print(f"  reversed advantage, N = 30000: lower than without competition in {sum(c < b - .05 for a, b, c in p)}, higher in {sum(c > b + .05 for a, b, c in p)} of {len(p)} sets; in the order reverse < alone < compete: {sum(c <= b <= a and a - c > .1 for a, b, c in p)}")
    one = [(n, end[n, 'food', 30000, 'compete'], end[n, 'food', 30000, 'alone']) for n in states if (n, 'food', 30000, 'compete') in end]
    hand = lambda n: (max(states[n], key=lambda s: s['rate'])['hand'], min(states[n], key=lambda s: s['rate'])['hand'])  # noqa: E731
    chosen = [(n, a) for n, a, b in one if hand(n)[0] > .5 and hand(n)[1] < .1]
    print(f"  sets whose fastest state prefers one hand (by more than half) and whose slowest has both hands equal: {len(chosen)}; from food alone the one-handed state ends above 90% in {sum(a > .9 for _, a in chosen)} of them, above 50% in {sum(a > .5 for _, a in chosen)}")
else:
    g = collections.defaultdict(dict)
    for o in rows:
        _, name, N, M, begin, x, flow, seed = o['job']
        g[flow, x, begin][name] = o
    print('end of 15 life cycles; "goes to" = more than 90% of the compartments')
    for k in sorted(g):
        v = g[k]
        f = np.array([fast(n, o['course'][-1][3]) for n, o in v.items()])
        done = sum(len(o['course']) == 5 for o in v.values())
        print(f"  flow of the soup {k[0]:g}, share that splits {k[1]:g}, start with {k[2]:4.0%} in the fastest state ({len(v)} sets, {done} finished): fastest state {f.mean():.2f} on average; goes to the fastest {np.mean(f > .9):.2f}, to the others {np.mean(f < .1):.2f}, both stay {np.mean((f >= .1) & (f <= .9)):.2f}; organic share of the soup {np.median([o['course'][-1][4] for o in v.values()]):.2f}")
    print('memory of the whole pond: start with all compartments in the fastest or all in the slowest state; is the majority at the end in the same state?')
    for x in (1.0, .5, 0.0):
        a, b = g.get((1.3, x, 1.0), {}), g.get((1.3, x, 0.0), {})
        both = [n for n in a if n in b]
        print(f"  share that splits {x:g}: start is remembered in {sum(fast(n, a[n]['course'][-1][3]) > .5 and fast(n, b[n]['course'][-1][3]) < .5 for n in both)} of {len(both)} sets")
