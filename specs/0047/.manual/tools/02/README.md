# Tools behind the tape, copier and replicator proposal (spec 0047, round 2)

Throwaway Python used to test the model in `003-tape-copier-replicator-model-proposal.md` before any F# is written. It is
not part of the solution and nothing builds it. It stands alone: nothing is imported from the first round in `tools/`.
Output goes to `specs/0047/.artifacts/02` (git-ignored).

Run from `specs/0047/.artifacts/02`, so that the relative file names land there:

```
python ../../.manual/tools/02/<tool>.py <arguments>
```

Needs Python 3.14 with `numpy` and `numba`. Set `NUMBA_NUM_THREADS=1` and `OPENBLAS_NUM_THREADS=1` for the parallel
scans: they start the number of processes given as an argument.

## Formulas only (seconds to minutes)

| tool | what it does |
|---|---|
| `chance.py` | longest chain that chance finds, from the mix of early amino acids or nucleotides, for a given number of tries |
| `preference.py` | smallest preference b of the first copier that keeps a tape of n letters, and b from measured copying errors |
| `first_step.py` | exact solution: how good copying must be when compartments hold several tapes and tapes decay |
| `checks.py` | `first_step.py` against a simulation; the rule for when a copier starts to pay; the formula for a path with no gap |

## The model

| tool | what it does |
|---|---|
| `ladder.py` | **the model as written in section 6 of the proposal**: parameter ranges, rates, moves and time stepping |
| `check_formulas.py` | the formulas of section 6 coded a second time and compared with `ladder.py` at random points |
| `jumps.py <n> <processes> <out.json> [<variants>]` | no time: how many parts must appear at once on the best route from the soup, per code, for `n` random parameter sets and 13 variants |
| `jumps_table.py <jumps.json>` | tables made from it, counting a path to any code, even a poor one; section 7.1 uses `yardstick.py` instead |
| `arms.py <sets.json> <n> <epochs> <every> <processes> <out.json> <arms>` | full dynamics from the soup or from a given code; the arms are described in the file |
| `arms_table.py <arms.json>` | reach, order of appearance and code paths per arm |
| `stall.py <arms.json> [<arm>]` | why runs stop: better states nearby, parts needed at once, and the tape length against the copier rule |
| `rule.py <arms.json> <arm> [<arm> ...]` | does P1 / P2 of section 7.3 tell in advance which populations climb |
| `yardstick.py <jumps.json> <arms.json>` | the scan of `jumps.py` on the same yardstick as "climbed" (the numbers in section 7.1), what P1 and P2 each predict, and 3 × 4 against 4 × 3 without the penalty for an odd number of letters |
| `routes.py <sets.json> <n> <processes>` | from 4 × 3 to 3 × 4 through 4 × 4 or through 3 × 3: the growth that is left after each of the two steps |

`arms.py` follows the **leading** state, not the most common one. A long tape that is copied badly sheds so many failed
copies that they outnumber it, although they all descend from it. Its check is built in: at balance the mean growth of the
population equals the growth of the leader.

## Superseded (kept for the record)

- `try_ladder.py`: first trials of the model.
- `paths.py`: first count of gaps on the way up; replaced by `jumps.py`.
