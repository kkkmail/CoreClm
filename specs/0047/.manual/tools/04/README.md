# Tools behind the measure of tape, copier and replicator (spec 0047, round 4)

Tools used for `006-measuring-tape-copier-replicator.md`. They are not part of the solution and nothing builds them.
They change nothing in `CoreClm/` and do not touch the database. Output goes to `specs/0047/.artifacts/04`
(git-ignored).

Run from `specs/0047/.artifacts/04`. Needs Python 3.14 with `numpy`, `scipy` and `numba`. Set `NUMBA_NUM_THREADS=1` and
`OPENBLAS_NUM_THREADS=1`; the number of processes is an argument.

| section of 006 | tool | what it does | time |
|---|---|---|---|
| 2 | `chance.py` | how long a chain chance can supply, and how rare working chains are, in bits | seconds |
| 3, 5.5 | `clm_roles.py <sets> <k0.json> <processes> <out.json> [<default id> ...]` | the measure on real CLM sets: organic content, what a catalyst says, what is remembered, number of states. Uses the sets and the solver of round 3 (`.artifacts/03/sets20`, `tools/03/soup.py`) | 2 minutes with 7 processes |
| | `clm_table.py <out.json>` | one block per default id | |
| 4.3 | `compartments.py <out.json> <processes>` | a soup that cannot start by itself, with compartments that burst; exact, no random numbers | 10 seconds |
| 5.1, 5.2 | `roles.py` | **the measure**: add, swap, wait, leave out, for any list of reactions. The definition is at the top of the file | |
| 5.3 | `cases.py` | the measure on the simplest soups | seconds |
| 5.4 | `lab.py` | real molecules on the same scale, from measured error rates | seconds |
| 6 | `evolve.py <main, long, team, rule or control> <out.json> <processes>` | three weak scores on one kind of molecule: do specialists appear? `main`: from nothing, with bursting, and without compartments. `long`: four times longer. `team`: a ready team of three. `rule`: only good tapes are copied without help, or nothing is. `control`: one kind of work | on a busy computer about one hour each for `main` (56 processes) and `long` (24), 10 to 35 minutes for the others |
| | `evolve_table.py <out.json> [<parameter> ...]` | averages per group of runs | |
| | `evolve_outcomes.py <out.json> ...` | how the runs ended, and in which order the scores rose | |

```
python ../../.manual/tools/04/clm_roles.py ../03/sets20 ../03/k0.json 7 clm_roles.json 1000016002 1000018001
python ../../.manual/tools/04/evolve.py main ev_main.json 56
python ../../.manual/tools/04/evolve_outcomes.py ev_main.json ev_long.json ev_team.json ev_rule.json ev_control.json
```

In the output of the tools the replicator is called *builder*, and "machines lost" is `no machine`. The strengths of
conflict in section 6 are beta 20 and 2 (not at all, or weakly), 1 (one for one), 0.6 (strongly) and 0.4 (very
strongly).

The literature reports and the three independent designs of the measure (`design-*.md`) are in
`specs/0047/.artifacts/04/research`. The programs of the designs (`design-*`) and the independent recalculations
(`check-*`) are in `specs/0047/.artifacts/04`.
