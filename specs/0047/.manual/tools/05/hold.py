"""Which states of a growing compartment could also live in the open soup, at the flow of the combined run? Smooth equations, uncatalysed synthesis on.
Usage: hold.py <folder with the sets> <states.json> <story.json or its log> <out.json>"""
import json
import os
import sys
import numpy as np
from box import Set, Y0

folder, src, story, dest = sys.argv[1:5]
states = {o['set']: o['1.0/1']['states'] for o in json.load(open(src))}
rows = [json.loads(v) for v in open(story) if v[0] == '{'] if story.endswith('log') else json.load(open(story))
out = {}
for name, g, poor in sorted({(o['job'][1], o['job'][2], o['poor']) for o in rows}):
    q = Set(os.path.join(folder, name + '.json'))
    left = [float(q.holds(np.array(s['T']), s['W'], g, plain=1.0)[0].sum() / Y0) for s in states[name]]
    out[name] = dict(flow=g, poor=poor, rate=[s['rate'] for s in states[name]], organic=left, lives=[v > 3 * poor for v in left])
    print(name, f'flow {g:.2f}:', ', '.join(f"rate {s['rate']:.2f} -> organic share {v:.2f}" for s, v in zip(states[name], left)), flush=True)
json.dump(out, open(dest, 'w'))
top = [max(range(len(o['rate'])), key=lambda k: o['rate'][k]) for o in out.values()]
low = [min(range(len(o['rate'])), key=lambda k: o['rate'][k]) for o in out.values()]
print(f"{len(out)} sets: the fastest state lives in the soup in {sum(o['lives'][k] for o, k in zip(out.values(), top))}, the slowest in {sum(o['lives'][k] for o, k in zip(out.values(), low))}")
