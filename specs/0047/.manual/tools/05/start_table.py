"""Summary of the start experiment. Usage: start_table.py <start.json or its log> [<wall.json> [<big.json>]]"""
import collections
import json
import sys
import numpy as np

rows = [json.loads(v) for v in open(sys.argv[1]) if v[0] == '{'] if sys.argv[1].endswith('log') else json.load(open(sys.argv[1]))
bad = [o for o in rows if 'error' in o]
rows = [o for o in rows if 'error' not in o]
for o in rows:
    o['set'], o['flow'], o['g'], o['phi'], o['N'], o['x'], o['leak'], o['lost'] = o['job'][1:9]
    o['started'] = o['after'] > (o['poor'] + o['rich']) / 2
can = {(o['set'], o['flow']) for o in rows if o['phi'] == 0 and o['rich'] > 2 * o['poor'] and o['rich'] > .2 and not o['started']}
print(f'{len(rows)} runs, {len(bad)} failed; {len({o["set"] for o in rows})} sets. Cases (set and flow) with a rich state that the bare soup does not reach: {len(can)} from {len({s for s, _ in can})} sets')
alone = {(o['set'], o['flow']) for o in rows if o['phi'] == 0 and o['started']}
print(f'left out: started without compartments, by the noise of a soup of finite size: {len(alone)}; no clearly richer state found at that flow: {len({(o["set"], o["flow"]) for o in rows}) - len(can) - len(alone)}')
groups = collections.defaultdict(dict)
for o in rows:
    if (o['set'], o['flow']) in can:
        groups[o['phi'], o['N'], o['x'], o['leak'], o['lost']][o['set'], o['flow']] = o
print('soup started for good, as a share of these cases; flow = 1.25 / 1.6 / 2.5 times the largest flow at which the soup starts by itself')
for k in sorted(groups):
    v = groups[k]
    by = [[o['started'] for (s, f), o in v.items() if f == w] for w in (1.25, 1.6, 2.5)]
    t = np.median([next((5 * (i + 1) for i, c in enumerate(o['course']) if c[0] > (o['poor'] + o['rich']) / 2), 99) for o in v.values() if o['started']] or [0])
    phi, N, x, leak, lost = k
    print(f"  {phi:4.0%} of the volume, N = {N:5d}, {'splits' if x else 'bursts':6s}, leak {leak:g}, what bursts {'is lost     ' if lost else 'goes back   '}: all {np.mean([o['started'] for o in v.values()]):.2f} ({len(v)})   " + ' / '.join(f'{np.mean(b):.2f} ({len(b)})' if b else '-' for b in by) + f"   compartments hold {np.median([np.mean([c[1] for c in o['course'][-4:]]) for o in v.values()]):.2f} organic, soup {np.median([np.mean([c[0] for c in o['course'][-4:]]) for o in v.values()]):.2f}; median start after {t:.0f} turnovers")
if len(sys.argv) > 2:
    more = collections.defaultdict(list)
    for o in json.load(open(sys.argv[2])):
        if (o['job'][1], o['job'][2]) in can:
            more[o['job'][10]].append(o['after'] > (o['poor'] + o['rich']) / 2)
    print('other walls, 10% of the volume, N = 3000, splits, content goes back: ' + ', '.join(f'P = {w:g}: {np.mean(v):.2f} ({len(v)})' for w, v in sorted(more.items())))
if len(sys.argv) > 3:
    big = collections.defaultdict(list)
    for o in json.load(open(sys.argv[3])):
        big[o['job'][1], o['job'][2], o['job'][9]].append(o['after'] > (o['poor'] + o['rich']) / 2)
    print('repeats, 10% of the volume, N = 3000, splits, content goes back; starts among the repeats with a soup of 1 million / 10 million molecules:')
    for n, f in sorted({k[:2] for k in big}):
        print(f'  {n} at {f:g} times: ' + ' / '.join(f'{sum(big[n, f, s])} of {len(big[n, f, s])}' for s in (1000000, 10000000)))
    print('  share over all cases: ' + ' / '.join(f'{np.mean([np.mean(v) for k, v in big.items() if k[2] == s]):.2f}' for s in (1000000, 10000000)))
