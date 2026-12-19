# Tools behind the soup test (spec 0047, round 3)

Tools used for `004-soup-test.md`. They are not part of the solution and nothing builds them. They read what CLM itself
generates; they change nothing in `CoreClm/` and do not touch the database. Output goes to `specs/0047/.artifacts/03`
(git-ignored).

Run from `specs/0047/.artifacts/03`, so that the relative folders are the ones below.

## 1. Get real CLM sets

```
dotnet fsi --optimize+ ../../.manual/tools/03/export_sets.fsx sets20 20 3 1 20 1000016002
python ../../.manual/tools/03/check_export.py sets20
```

| tool | what it does |
|---|---|
| `export_sets.fsx <folder> <n> <m> <first seed> <seeds> <default id> ...` | generates sets with CLM's own generator and writes substances, reactions and rates as JSON. Needs a Release x64 build of `ClmGenerator` and `ClmDefaults`. About 8 s per set with n = 20, about 100 s for the activated family 4005... |
| `clmset.py` | reads such a file back into arrays: every substance, every reaction |
| `check_export.py <folder>` | compares the result with CLM's own derivative at a random point |

## 2. The test

Needs Python 3.14 with `numpy`, `numba` and `scipy`. Set `NUMBA_NUM_THREADS=1` and `OPENBLAS_NUM_THREADS=1`; the number
of processes is an argument.

| tool | what it does |
|---|---|
| `structure.py <folder> <out.json>` | without rates: (1) the linear test near zero that 003 proposed, and why it always says no; (2) can the set make itself at all; (3) the rule "about 3 catalysts per amino acid" |
| `soup.py` | **the test**: the set in a flow. Exact reduction from 65,642 substances to 40 letters, food and waste, for sets with plain ligation, catalytic synthesis and catalytic destruction |
| `k0.py <folder> <processes> <out.json> [<default id> ...]` | the numbers for every set: k0, the flow up to which it starts from food alone, the flow up to which it stays, the seed it needs; described at the top of the file |
| `k0_table.py <k0.json> <structure.json>` | one block per default id |
| `loses.py <folder> <k0.json> <processes> <out.json>` | sets that hold by themselves only at a much lower flow: a longer search, which letter they lose first, and how small a trickle of uncatalysed synthesis keeps them together |
| `check_full.py <folder> <k0.json> <processes> <set> ...` | the same answers from the full equations, with every substance and nothing reduced |
| `stiff.py`, `activated.py <folder> <processes> <out.json> <set> ...` | the test for sets with activated catalysts, where the reduction does not hold: full equations, implicit steps, minutes per run |

A set counts as settled only if it is still the same after another 10,000 turnovers, because letters can squeeze each
other out very slowly. Some sets never settle but swing for ever. Such runs are cut off and counted (`unsettled`,
`CUT`).
