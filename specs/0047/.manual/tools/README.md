# Tools behind the encoding-evolution proposal (spec 0047)

Throwaway Python used to test the proposed model before any F# is written. It is not part of the solution and nothing
builds it. Output goes to `specs/0047/.artifacts` (git-ignored).

Run from `specs/0047/.artifacts`, so that the relative file names land there:

```
python ../.manual/tools/<tool>.py <arguments>
```

Needs Python 3.14 with `numpy` and `numba`. Set `NUMBA_NUM_THREADS=1` and `OPENBLAS_NUM_THREADS=1` for the parallel
scans: they start the number of processes given as an argument.

## Current

| tool | what it does |
|---|---|
| `code_stats.py <csv>` | information carried by each codon position in the supplied codon table |
| `radix.py`, `path12.py` | slot arithmetic: words for A letters x length L, and the gain of each step along the 12-slot path |
| `tlusty.py` | usable meanings (Heawood limit on the codon-confusion graph), checked against the five published rows, extended to any A x L |
| `capacity.py` | when storing information pays, and how much is stored, as a function of the copying load |
| `fast2d.py <C> <seed>` | the existing 2D ee x information model (the animated run), with one Poisson draw per destination cell; `C` > 0 adds the proposed chirality-information link |
| `baseline2d.py [C]` | the same model with one draw per flow, as the F# code does; slow, kept as an independent check |
| `engine5.py` | **the model as written in section 5 of the proposal**: rates, axes and mutation kernel |
| `static7.py <n> <n map> <processes>` | best code with no history for `n` random parameter sets, one assumption changed at a time, then a map over k and r; writes `viable7.json`, `static7.json`, `static7_map.json` |
| `arms5.py <n> <epochs> <every> <processes> <out.json> [<arms>]` | full dynamics from the soup for the first `n` sets in `viable7.json`; the arms are described in the file, and `@0.1` after an arm's name cuts the machine's running cost to a tenth |
| `arms_report.py <arms output ...>` | summary per arm, and how the final word length depends on the share of messages kept |
| `equivalence.py <seeds> <processes>` | shows that one draw per cell and one draw per flow are the same process |
| `proposal-review.js`, `proposal-final-check.js` | the review workflows: four reviewers of the draft, then two of the finished document |

## Research

| tool | what it does |
|---|---|
| `code-evolution-research.js` | the literature workflow: six readers, three checkers |
| `digest.py <raw.json>` | joins each finding with its checker's verdict, one file per topic |
| `agent-helpers/` | small one-off scripts the research and review agents wrote for themselves: text extraction, reference lookups, recalculations |

## Superseded (kept for the record)

Their numbers are not used in the proposal. The first group used placeholder formulas, before the published error law and
the usable-meaning limit were found. The last group used the right formulas but cut information off at 25 units, so almost
every optimum sat at the edge of the grid.

- Placeholder formulas: `landscape.py`, `scan.py`, `engine.py`, `dynscan.py`, `dynscan_long.py` (stopped, no result),
  `dtcheck.py` (the time-step check; its conclusion still applies), `engine2.py`, `arms.py`.
- First version with a wide information axis: `engine4.py`, `static6.py`, `arms4.py`. Machines were free until
  information was stored, the benefit never levelled off, and the error range was narrower than the measurements. The
  stepping routine in `engine4.py` is still used by `engine5.py`.
- Information cut off too low: `engine3.py`, `static3.py`, `static4.py`, `static5_map.py`, `arms3.py` (stopped, no
  result), `occupancy.py`, and `mk3.py`, which generated `engine3.py` and `arms3.py`. Do not run `mk3.py` again: it would
  overwrite later edits to both. `engine3.py` is still needed by `equivalence.py`.
