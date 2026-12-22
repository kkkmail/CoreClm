"""Summary of the combined run and its repeats. Usage: story_table.py <states.json> <start.json> <story.json or a log> [<again.json or a log> ...]

For every set the share of its runs in which the soup started for good, then the mean over the sets. "early" = share of the compartments in the fastest state after 3 life cycles."""
import collections
import json
import sys
import numpy as np

NAME, FLOW, M, X, COMPETE = 1, 2, 4, 5, 7                                       # places in the label of a run
states = {o['set']: o['1.0/1']['states'] for o in json.load(open(sys.argv[1]))}
rich = {(o['job'][1], round(o['job'][3], 6)): o['rich'] for o in json.load(open(sys.argv[2])) if o['job'][4] == 0}
rows = [o for f in sys.argv[3:] for o in ([json.loads(v) for v in open(f) if v[0] == '{'] if f.endswith('log') else json.load(open(f)))]
print(f"{len(rows)} runs, failed: {sum('error' in o for o in rows)}")


def fast(name, c):
    """Share of these compartments in the fastest state (with its mirror image)."""
    r, c = np.array([s['rate'] for s in states[name]]), np.array(c, float)
    return c[:-1][r > r.max() * .999].sum() / c.sum()


def best(name, k):
    r = [s['rate'] for s in states[name]]
    return k < len(r) and r[k] > max(r) * .999


groups, seen = collections.defaultdict(lambda: collections.defaultdict(list)), set()
for o in rows:
    if 'error' in o or json.dumps(o['job']) in seen:
        continue
    seen.add(json.dumps(o['job']))
    n, level = o['job'][NAME], rich[o['job'][NAME], round(o['job'][FLOW], 6)]
    started = o['after'] > (o['poor'] + level) / 2
    kinds = np.array(o['course'][-1][3][:-1])
    hands = np.array([sum(s['T'][:20]) - sum(s['T'][20:]) for s in states[n]]) * (np.array([s['hand'] for s in states[n]]) > .5)
    early = next((p for p in o['course'] if (p[1] + p[2]) >= 3 * o['job'][M]), o['course'][-1])
    at = next((p for p in o['course'] if p[4] > (o['poor'] + level) / 2), None)
    groups[o['job'][X], o['job'][COMPETE]][n].append(dict(started=started, best=started and best(n, o['soup']), early=fast(n, early[3]), end=fast(n, o['course'][-1][3]),
        at=fast(n, at[3]) if at else None, one=started and o['soup'] < len(states[n]) and states[n][o['soup']]['hand'] > .5, same=max(kinds[hands > 0].sum(), kinds[hands < 0].sum()) > .9 * o['job'][M]))
for key, text in (((1.0, True), 'all compartments split'), ((1.0, False), 'all split, no competition: one half of every split bursts'), ((0.0, True), 'all burst and form anew')):
    if key not in groups:
        continue
    g = groups[key]
    v = [o for n in g for o in g[n]]
    share = {n: np.mean([o['started'] for o in g[n]]) for n in g}
    print(f"\n{text}: {len(v)} runs of {len(g)} sets. Soup started for good in {sum(o['started'] for o in v)} runs = {np.mean(list(share.values())):.2f} (mean over the sets); always in {sum(s == 1 for s in share.values())} sets, never in {sum(s == 0 for s in share.values())}, sometimes in {sum(0 < s < 1 for s in share.values())}")
    print(f"  of the runs that started, in the fastest state: {sum(o['best'] for o in v)}; one-handed soup: {sum(o['one'] for o in v)}, of these with more than 90% of the compartments of the same hand: {sum(o['one'] and o['same'] for o in v)}")
    print(f"  compartments in the fastest state at the end: {np.mean([o['end'] for o in v]):.2f}")
    for a, b, t in ((-1, 0, 'none'), (0, .1, 'up to 10%'), (.1, 2, 'more than 10%')):
        w = [o['started'] for o in v if a < o['early'] <= b]
        print(f"  fastest state after 3 life cycles in {t}: {len(w)} runs, the soup started in {sum(w)}")
    w = [o['at'] for o in v if o['started'] and o['at'] is not None]
    if w:
        print(f"  compartments in the fastest state at the first look at which the soup was half rich: median {np.median(w):.2f}, least {min(w):.2f}")
    print('  ' + '; '.join(f'{n} {sum(o["started"] for o in g[n])} of {len(g[n])}' for n in sorted(g)))
