"""One line per group of runs of evolve.py. Usage: evolve_table.py <file.json> [<parameter> ...]: groups by these parameters, the other differences are pooled.
Averages over the last quarter of a run, medians over the runs. The tape form of a run is the form that does more of the tape jobs than of the machine jobs."""
import json
import sys
import numpy as np
from evolve import BASE, COLS

I = {c: i for i, c in enumerate(COLS)}


def end(r):
    o = np.array(r['out'])
    e = o[len(o) * 3 // 4:].mean(0)
    v = {c: float(e[i]) for c, i in I.items()}
    tape, copy, build = (np.array([v[f'{k} jobs 0'], v[f'{k} jobs 1']]) for k in ('tape', 'copy', 'build'))
    work = copy + build
    v['made'] = v['copied'] + v['built'] + v['by itself']
    v['machines'] = float(work.sum() / max(v['made'], 1e-30))                   # share of the new molecules that a machine made
    v['build share'] = float(build.sum() / max(work.sum(), 1e-30))
    a = tape / max(tape.sum(), 1e-30)
    b = work / max(work.sum(), 1e-30)
    v['split'] = float(abs(a[0] - b[0]))
    v['tape form'] = t = int(a[1] - b[1] > a[0] - b[0])
    for k in 'tcr':
        v['T ' + k], v['M ' + k] = v[k + str(t)], v[k + str(1 - t)]
    n = np.array([v['n0'], v['n1']])
    v['tape share'] = float(n[t] / max(n.sum(), 1e-30))
    v['main form'] = float(n.max() / max(n.sum(), 1e-30))
    v['cr overlap'] = v['copier-builder']
    v['best c'], v['best r'], v['best t'] = max(v['c0'], v['c1']), max(v['r0'], v['r1']), max(v['t0'], v['t1'])
    return v


if __name__ == '__main__':
    by = sys.argv[2:] or ['tag', 'beta', 'V']
    g = {}
    for r in json.load(open(sys.argv[1])):
        g.setdefault(tuple({**BASE, **r['p']}.get(k, '') for k in by), []).append(end(r))
    print(' '.join(f'{k:>8s}' for k in by) + ' runs filled | by machines | of these built | tape form: t c r, share of molecules | machine form: t c r | split (jobs) | copier-builder overlap')
    for k in sorted(g):
        m = lambda c: np.median([x[c] for x in g[k]])                           # noqa: E731
        print(' '.join(f'{str(x):>8s}' for x in k), f"{len(g[k]):4d} {m('filled'):6.2f} | {m('machines'):11.2f} | {m('build share'):14.2f} | " + ' '.join(f"{m('T ' + c):4.2f}" for c in 'tcr') + f"  {m('tape share'):17.2f}   | " +
              ' '.join(f"{m('M ' + c):4.2f}" for c in 'tcr') + f"      | {m('split'):12.2f} | {m('cr overlap'):6.2f}")
