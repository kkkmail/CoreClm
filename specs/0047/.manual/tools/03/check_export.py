"""Compares the reaction sets read by clmset.py with CLM's own derivative (ModelCalculationData.getDerivative), which export_sets.fsx saved at a random point.
Usage: check_export.py <folder with the sets>"""
import glob
import os
import sys
import numpy as np
from clmset import Full

worst = 0.0
for f in sorted(glob.glob(os.path.join(sys.argv[1], '*.check'))):
    s = Full(f[:-6] + '.json')
    v = np.fromfile(f)
    x, y = v[:v.size // 2], v[v.size // 2:]
    names = [t.strip() for t in open(os.path.join(sys.argv[1], f"names_{s.d['n']}_{s.d['m']}.txt"), encoding='utf-8')]
    where = {t: i for i, t in enumerate(names)}
    assert len(names) == x.size == s.d['substances']
    at = np.array([where[t] for t in s.names])
    mine = s.rates(x[at])
    err = np.abs(mine - y[at]) / np.maximum(np.abs(y[at]), 1e-9)
    rest = np.ones(x.size, bool)
    rest[at] = False
    atoms = np.abs((mine * s.atoms).sum()) / np.abs(mine * s.atoms).sum()
    worst = max(worst, err.max())
    print(f"{os.path.basename(f)[:-6]:>16}  substances used {at.size} of {x.size}  reactions one way {s.k.size}  largest relative difference {err.max():.1e}"
          f"  CLM's derivative of unused substances {np.abs(y[rest]).max() if rest.any() else 0:.1g}  mass not conserved (share) {atoms:.1e}")
print('largest relative difference over all', worst)
