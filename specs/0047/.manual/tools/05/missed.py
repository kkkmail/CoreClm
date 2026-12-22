"""Which states did the 60 random starts of states.py miss? Starts at wall P = 1 from the state of round 3 and from the states found at other walls.
Usage: missed.py <folder with the sets> <k0.json of round 3> <states.json> <processes>"""
import json
import os
import sys
from concurrent.futures import ProcessPoolExecutor
import numpy as np
from box import Set, Y0
from states import mirror


def job(path, name, known, starts):
    q, new = Set(path), []
    for tag, T, W in starts:
        for push in (0.0, 1e-3):                                                # a state counts only if it comes back after a small push
            T, W, calm = q.settle(np.array(T) * (1 + push * np.random.default_rng(1).standard_normal(q.n)), W, 1.0)
        if calm and T.sum() > 1e-3 * Y0 and all(np.abs(np.array(s) - T).sum() > 1e-3 * Y0 for s in known + [v for _, t in new for v in (t, mirror(t))]):
            new.append((tag, T))
    return name, [(tag, round(float(T.sum() / Y0), 3)) for tag, T in new]


if __name__ == '__main__':
    folder, k0, src, procs = sys.argv[1:5]
    old, todo = {o['set']: o for o in json.load(open(k0))}, []
    for o in json.load(open(src)):
        starts = [('round 3', old[o['set']]['amounts'], old[o['set']]['waste'])] if 'amounts' in old[o['set']] else []
        starts += [(key, s['T'], s['W']) for key, v in o.items() if key not in ('set', '1.0/1') for s in v['states'] if s['hits']]
        todo.append((os.path.join(folder, o['set'] + '.json'), o['set'], [s['T'] for s in o['1.0/1']['states']], starts))
    with ProcessPoolExecutor(int(procs)) as ex:
        out = [v for v in ex.map(job, *zip(*todo), chunksize=4) if v[1]]
    print(f'{len(out)} of {len(todo)} sets have a state that the random starts missed (found from; rate of growth):')
    for v in out:
        print('  ', *v)
