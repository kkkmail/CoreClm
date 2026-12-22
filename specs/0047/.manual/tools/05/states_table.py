"""Summary of states.json. Usage: states_table.py <states.json> [<clm_roles.json of round 4>]"""
import collections
import json
import sys
import numpy as np

d = json.load(open(sys.argv[1]))
old = {o['set']: o for o in json.load(open(sys.argv[2]))} if len(sys.argv) > 2 else {}


def kinds(st):
    """Different rates of growth: a state and its mirror image count once."""
    out = []
    for s in sorted(st, key=lambda s: -s['rate']):
        if not out or s['rate'] < out[-1] * (1 - 1e-4):
            out.append(s['rate'])
    return out


for key in [k for k in d[0] if k != 'set']:
    n = [len(o[key]['states']) for o in d]
    many = [o for o in d if len(o[key]['states']) > 1]
    gap = np.array([kinds(o[key]['states']) for o in many], object)
    gaps = np.array([g[0] / g[-1] - 1 for g in gap])
    P, plain = key.split('/')
    print(f"\nwall P = {P}, uncatalysed synthesis {'on' if plain == '1' else 'off'}: number of states " + ', '.join(f'{k}: {v} sets' for k, v in sorted(collections.Counter(n).items())))
    print(f"  more than one: {len(many)}; of these only the two hands (same rate): {int((gaps < 1e-4).sum())}; rates differ by more than 1%: {int((gaps > .01).sum())}, 5%: {int((gaps > .05).sum())}, 20%: {int((gaps > .2).sum())}; median gap of those above 1%: {np.median(gaps[gaps > .01]) if (gaps > .01).any() else 0:.3f}")
    print(f"  rate of growth, median of the fastest state of all sets {np.median([max((s['rate'] for s in o[key]['states']), default=0) for o in d]):.3f}; sets with starts that did not settle: {sum(o[key]['cut'] > 0 for o in d)}")
    hits = [max(s['hits'] for s in o[key]['states']) / max(sum(s['hits'] for s in o[key]['states']), 1) for o in many]
    best = [sum(s['hits'] for s in o[key]['states'] if s['rate'] > kinds(o[key]['states'])[0] * (1 - 1e-4)) / max(sum(s['hits'] for s in o[key]['states']), 1) for o, g in zip(many, gaps) if g > .01]
    if best:
        print(f"  share of random starts that end in the fastest state, median over the sets with a gap above 1%: {np.median(best):.2f}; the fastest state uses {np.median([min(o[key]['states'], key=lambda s: -s['rate'])['letters'] for o, g in zip(many, gaps) if g > .01]):.0f} letters, the slowest {np.median([min(o[key]['states'], key=lambda s: s['rate'])['letters'] for o, g in zip(many, gaps) if g > .01]):.0f}")
    if old:
        a, b = {o['set'] for o in many}, {s for s, o in old.items() if o.get('states', 0) > 1}
        print(f'  also more than one state in round 4 (open soup at half of k0, synthesis off): {len(a & b)} of {len(a)}; only here {len(a - b)}, only there {len(b - a)}')
