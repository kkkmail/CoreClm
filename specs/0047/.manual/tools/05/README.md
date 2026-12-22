# Tools behind "CLM sets in compartments" (spec 0047, round 5)

Tools used for `007-clm-sets-in-compartments.md`. They are not part of the solution and nothing builds them. They change
nothing in `CoreClm/` and do not touch the database. Output goes to `specs/0047/.artifacts/05` (git-ignored).

Run from `specs/0047/.artifacts/05`. Needs Python 3.14 with `numpy`, `scipy` and `numba`, and the sets and results of
round 3 (`.artifacts/03/sets20`, `.artifacts/03/k0.json`). Set `NUMBA_NUM_THREADS=1` and `OPENBLAS_NUM_THREADS=1`; the
number of processes is an argument. The times are for 20 to 28 processes on a busy computer.

| section of 007 | tool | what it does | time |
|---|---|---|---|
| 2 | `box.py` | **one compartment, or the open soup, with every molecule counted**; the same as smooth equations | |
| | `pond.py` | many compartments that split, burst and form, with or without a soup | |
| 3 | `states.py <sets> <k0.json> <processes> <states.json>` | in which states a growing compartment can settle, and how fast it grows there | 25 minutes |
| | `states_table.py <states.json>` | summary | |
| 4 | `lines.py <sets> <states.json> <wall P> <processes> <out.json> [<largest size>]` | is the state passed on? | 40 minutes |
| | `lines_table.py <out.json> <states.json> <sets> [<wall P>]` | summary, and the size that is needed | |
| | `carrier.py <sets> <states.json> <processes> <out.json> [<size>]` | what carries the state: letters or chains? | minutes |
| 5, 6, 7, 8 | `ponds.py <batch> <sets> <states.json> <k0.json> <processes> <out.json>` | batches `select` (section 5), `pool` (6), `start`, `wall` and `big` (7), `story` and its repeats `again` (8); described at the top of the file. Runs that are already in the output file are kept | 10 to 40 minutes each |
| | `ponds_table.py <select.json or pool.json> <states.json>` | summary of sections 5 and 6 | |
| | `start_table.py <start.json> [<wall.json> [<big.json>]]` | summary of section 7 | |
| | `story_table.py <states.json> <start.json> <story.json> [<again.json> ...]` | summary of section 8 | |
| | `hold.py <sets> <states.json> <story.json> <out.json>` | which states could also live in the open soup | 1 minute |
| 12 | `check_box.py <sets> <k0.json>` | counting against the smooth equations | 2 minutes |
| | `missed.py <sets> <k0.json> <states.json> <processes>` | states that the random starts missed | 2 minutes |

The batches `big`, `story` and `again` read `start.json` from the working folder, so `start` comes first.

The literature report is `specs/0047/.artifacts/05/research/heredity.md`. The independent recalculation is in
`specs/0047/.artifacts/05/check-box`, the review of the text in `review.md`.
