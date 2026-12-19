"""Tables from k0.json: one line per CLM default, and the cases that need a closer look.
Usage: k0_table.py <k0.json> <structure.json>"""
import json
import sys
from collections import defaultdict
import numpy as np

R = json.load(open(sys.argv[1]))
per = {o['set']: o['per'] for o in json.load(open(sys.argv[2]))}
G = defaultdict(list)
for r in R:
    G[r['id']].append(r)


def q(v, p=(.1, .5, .9)):
    return ' / '.join(f'{x:.3g}' for x in np.quantile(v, p)) if len(v) else '-'


print('numbers with slashes: 10% / 50% / 90% of the sets')
for i, g in sorted(G.items(), key=lambda t: (np.mean([per[r['set']] for r in t[1]]), t[0])):
    up = [r for r in g if r['start'] > 0]
    ok = [r for r in g if r['k0'] > 0]
    print(f"\n{i}: {len(g)} sets, {np.mean([per[r['set']] for r in g]):.1f} catalysts per amino acid | structure allows {sum(r['members'] > 0 for r in g)} | catalysis takes over from food alone in {len(up)}"
          f" | hold by themselves {len(ok)} | sets with runs that never settled {sum(r.get('unsettled', 0) > 0 for r in g)}")
    if up:
        print('   with the uncatalysed synthesis on: starts up to', q([r['start'] for r in up]), '| stays up to', q([r['stay'] for r in up]), '| smallest, largest', f"{min(r['stay'] for r in up):.3g} {max(r['stay'] for r in up):.3g}")
        print('      stay / start', q([r['stay'] / r['start'] for r in up]), f"| threshold (more than 1.05) in {sum(r['stay'] / r['start'] > 1.05 for r in up)}",
              '| amount just above and just below start', q([r['start_made'] for r in up], (.5,)), q([r['start_made_below'] for r in up], (.5,)), f"| jump by more than 1.5 times in {sum(r['start_made'] > 1.5 * r['start_made_below'] for r in up)}")
        print('      uncatalysed synthesis could be slower by, at half of stay:', q([r.get('slower2', 0) for r in up]), '| at a tenth:', q([r.get('slower10', 0) for r in up]))
    if ok:
        print('   by themselves: k0', q([r['k0'] for r in ok]), '| smallest, largest', f"{min(r['k0'] for r in ok):.3g} {max(r['k0'] for r in ok):.3g}", '| k0 / stay', q([r['k0'] / r['stay'] for r in ok]),
              f"| less than half of stay: {sum(r['k0'] < 0.5 * r['stay'] for r in ok)}, less than a tenth: {sum(r['k0'] < 0.1 * r['stay'] for r in ok)}")
        e = [r for r in ok if r['even'] > 0]
        print('      k0 / the same with both hands equal', q([r['k0'] / r['even'] for r in e]), f"| one hand rules at k0 (more than 3:1) in {sum(r['one_hand'] > 0.5 for r in ok)}, hands differ letter by letter in {sum(r['hand'] > 0.1 for r in ok)}",
              '| letters above 1% of the largest (min, median, max)', q([r['letters'] for r in ok], (0, .5, 1)))
        h = [r for r in ok if r.get('half')]
        print(f"      holds at half of k0: {len(h)} | seed needed there, share of the settled amount", q([r['seed_share'] for r in h]), '| amount of 10', q([r['seed_amount'] for r in h]))
        print('      at k0, of 10: letters in all forms', q([r['total'] for r in ok]), '| in free letters, pairs, triples (median)', ' '.join(f"{np.median([r[k] for r in ok]):.2g}" for k in ('free', 'pairs', 'triples')))
