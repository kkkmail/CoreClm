# How life's code could have evolved: model proposal

Spec 0047, answer to `001-task.txt`. This is about models only; no F# is proposed until we agree on one. Section 10
lists the eight decisions I need from you.

## 1. In short

**The model.** Keep the current equation, and extend the point it evolves from (ee, information) to six coordinates.
The four new ones are small and discrete, and say **how** the information is written:

| axis | meaning | values | soup start | today |
|---|---|---|---|---|
| η | enantiomeric excess (existing) | −1 … 1 | 0 | ±1 |
| ζ | information passed on per generation (existing) | 0, then a logarithmic scale | 0 | large |
| **A** | letters in the alphabet | 2, 3, 4, 5, 6, 8, 10, 12 | 12 | 4 |
| **L** | letters per word | 1 … 7 | 1 | 3 |
| **M** | distinct meanings in use | 2, 4, 7, 11, 12, 16, 21, 25, 36, 64, up to the limit for A and L | 12 | 21 (20 amino acids + stop) |
| **g** | machine grade: how good the separate copier and reader are | 0 … 8 | 0 | high |

Your barrier is in the model: each extra letter per word needs a better machine.

**What a throwaway version of it shows** (section 8):

1. **4 × 3 is the most common best code.** It wins in 29% of the random parameter sets in which storing information
   pays at all (half of those drawn), with nothing tuned towards it. This rests on three assumptions, one of them
   yours. Without a penalty for an unpaired letter, 3 × 4 wins more often; without your machine barrier, 2 × 7 does;
   if the benefit of information never levels off, 2 × 5 does.
2. **Populations that start from your soup rarely get there.** Even when machines cost no time, 16 of 60 died out at
   once, because the soup copied itself too poorly to keep up with decay. Of the other 44, 21 left the soup: 17 ended
   at two letters per word and 3 at 4 × 3.
3. **If words are held at three letters from the start and only the meanings grow, 4 × 3 is the most common end
   point**, 10 of 23. This can explain the four letters but not the three, because there the length is an input.
4. **Machines must be almost free until information pays.** If each machine grade slows replication by about 1% or
   more, hardly any population leaves the soup. This is the main open question in the model.

## 2. What the current model does, and what it leaves open

The animated run follows one population density u(η, ζ):

```
du(x)/dt = f · Σ_y ka(y) · p(x,y) · u(y)  −  γ(x) · u(x)        food f is eaten by births, waste returns to food
ka = k0 · (1 + η²/2) · (1 + z + z²/2)                            z = ζ / 16.67
γ  = γ0 · (1 − 0.002·η) · (1 + 1000·z⁸/8!)
```

It starts at (0, 0), climbs in information, breaks towards one hand around 30,000–40,000 epochs, and reaches the
corner near 60,000. I re-implemented this run, and the stages and their timing match your frames.

**The hand is mostly chance.** In nine runs with different random seeds, the population was on the +1 side at 60,000
epochs three times and on the −1 side six times, although the 0.002 asymmetry favours +1. Your animation shows one of
the +1 cases. Where −1 won, the favoured hand can still take over, but slowly: in one run the average was back near 0
after 200,000 epochs.

Three things matter for the extension:

1. **ζ is an amount, with no statement of how it is stored.** That is the gap this proposal fills.
2. **The limit on ζ is put in by hand.** The z⁸ term in the decay rate stops this run at ζ ≈ 20.5. In the new model
   the limit comes mainly from copying errors, so a better code or a better copier raises it.
3. **Nothing links η and ζ directly.** Both `ka` and `γ` are products of separate functions, so the two meet only
   through growth and the shared food.

## 3. Your ideas against the literature

Six topics were researched. Separate checkers then tested 84 findings against their sources: 57 confirmed, 27
corrected, none refuted.

| idea | verdict | what the literature says | in the model |
|---|---|---|---|
| Life began as a soup that reproduces itself: word length 1, long alphabet | **Plausible start; disputed as an evolving stage** | In simulations, a droplet can pass on its mix of molecules when it splits, if it has at least as many kinds as molecules [1, 2]. The mix may be copied too inaccurately for selection to work [3]; this is contested [4]. | Start at A = 12, L = 1, ζ = 0, with high copying error |
| The soup split into a tape and a copy machine | **Supported, with conditions** | The split arises by itself in simulations, given enough mutation and a suitable cell size, and it costs replication speed [5, 6]. Against the order "copier first, meaning later": some argue that both had to arise together [7]. | A machine grade g that slows replication |
| The alphabet shrank while words grew | **Weakly supported, by analogy** | Template copying is proposed to have narrowed a mixed pool of *sugars* [8], and narrows monomers in a simulation [9]. I found no source showing the number of *bases* shrinking. Crick argued for growth from 2 to 4 [10], and better copying favours *more* letters in folding simulations [11]. | A moves both ways |
| The third letter was added late, ignored at first, and gained meaning later | **Second half widely supported but contested; first half contradicted** | "Present but ignored, meaningful later" has many supporters [12–15] and some critics [16, 17]. A late *physical* insertion is rejected: changing how many letters the reader moves at a time "makes nonsense of all previous messages" [10], and the tRNAs that match words to amino acids are too wide to sit side by side on two-letter words [14]. I found no source for insertion by a copying error, so that part is your own. | M is separate from L, so a letter can be present and mean nothing. Changing L spoils a share of the messages |
| Length can only grow 1 → 2 → 3 → 4 | **Natural from a soup; one model says the reverse** | In the closest published simulation, words start with 8 or 4 letters, because a poor reader needs long pairing, and *shrink* to three, mainly because larger systems cost more to copy [18]. It fixes 4 letters and 20 amino acids in advance, so stopping at three is partly built in. | L changes one letter at a time, in either direction |
| 12 slots, and 4 × 3 is not the most compact | **Right** | Soto and Toha proposed the same cost, letters × length [19]. They called today's code optimal, but with a non-integer 2.71 letters; with whole letters 3 × 3 = 9 slots is cheaper, so your point stands. | Slots are a cost, not a fixed budget |

Two more points from the literature:

- **The leading published answer to "why four letters" does not involve word length.** Szathmáry proposed that copying
  accuracy falls and catalytic ability rises with the number of letters, and that the product peaks at four [21]. What
  is new here is joining that to word length. I found no published model in which both evolve; this was a targeted
  search, not a systematic review.
- **Your codon table shows how little the third letter carries.** Given the other two letters, position 3 adds **0.52
  bits of a possible 2**; position 1 adds 1.88 and position 2 adds 1.97. Of single-letter changes, 67% are silent at
  position 3, against 4% and 1%.

## 4. The 12 slots

With your correction, the first case is 12¹ = 12, the soup. Counting words is not enough, though, because words that
differ by one letter get confused. Tlusty derived an upper limit on how many meanings can survive misreading [20]. I
extended his formula to other codes; it reproduces his five published values for words of two or more letters.

| on the 12-slot path | words A^L | bits per word | **usable meanings (upper limit)** | gained by this step |
|---|---|---|---|---|
| 12 × 1, the soup | 12 | 3.58 | 12 | |
| 6 × 2 | 36 | 5.17 | 21 | +9 |
| **4 × 3** | 64 | 6.00 | **25** | +4 |
| 3 × 4 | 81 | 6.34 | 25 | **0** |
| 2 × 6 | 64 | 6.00 | 17 | −8 |

- **With 12 slots fixed, this supports your argument.** The step to 3 × 4 needs a machine that reads one more letter,
  loses full letter pairing (3 is odd), and gains no usable meanings.
- **It suggests where 12 comes from.** If about 20 meanings are needed, 12 is the smallest number of slots that
  supplies them. Counting raw words, 9 slots would be enough.

Three cautions. Only the 4 × 3 value is published; the other rows are my extension, and probably too generous for
6 × 2. The published limit for the code *as it is read today*, where the reader does not tell C from T in the third
place, is 20, not 25. And the model does not fix the slots at 12. By meanings alone the rival of 4 × 3 would be 4 × 4
(16 slots, 59 usable meanings). In the test it is the best code in only 4% of sets, because the value of extra meanings
levels off.

## 5. The model

**Equation:** unchanged, with x = (η, ζ, A, L, M, g).

**Replication rate:** `ka = k0 · (1 + η²/2) · B · Q · C`

| factor | formula | meaning |
|---|---|---|
| benefit B | `1 + q/(1 + q/Bmax)`, `q = X + X²/2`, `X = F·max(ζ − O, 0)/ζ0` | today's curve, levelling off at 1 + Bmax; only information beyond what describes the machine counts |
| function F | `(1−s)·d·φ(A) + s·b(L,g)·W(A)·φ(M)` | in the soup (s = 0) the letters themselves do the work; with a machine (s = 1) coded products do |
| machine description O | `oA·A + oG·g + s·(oH·A·L + oM·M)` | the machine must itself be written down; `A·L` is your slot count |
| copy fidelity Q | `(1 + ω)^(−n)`, `n = β·(ζ + ζc)/log2 A` | chance that none of the n letters that matter is copied wrongly |
| time C | `1/(1 + τ·N + cG·g)`, `N = ζ·((1−s)/log2 A + s·L/log2 M)` | longer tapes and better machines slow replication |

with `s = min(1, g/2)`, and:

- **Copying error.** The error per letter is `ω/(1+ω)`, with `ω = ω4(g)·((A−1)/3)^k`, multiplied by a penalty when A
  is odd, because one letter is left without a partner. For k = 1 this is a published law derived twice independently
  [22, 23]. Each machine grade lowers ω4 by the same factor, from the no-machine value at g = 0 to the best-machine
  value at g = 8 (section 7).
- **Reading: your barrier.** `b(L,g) = 1/(1 + exp(−σ·(g − g*(L))))`. The grade needed is `g*(L) = 1.5 + c·(L−2)^q`, so
  it rises with every letter. Single-letter words are read with a fixed low efficiency b1, because one pair binds
  weakly.
- **Usefulness of n distinct parts:** `φ(n) = n^h/(n^h + n0^h)`.
- **Gain of the machine from more letters:** `W(A) = (A/4)^(ln r / ln 1.5)`, which is 1 at four letters and r at six.
  The tRNAs and the ribosome are themselves folded from these letters. Beyond six letters this is extrapolation with
  no data.
- **cG is a net cost.** Copying and maintaining a machine slows a cell down, but a copier is also a catalyst and may
  speed replication up. The net effect could be zero or even negative.
- **ζc** is what must be copied correctly even before any information is stored. It drives all selection in the soup.

**An ignored letter adds no copying errors.** A word carries `log2 M` bits, so only about `log_A M` of its letters
matter, and errors in the rest are silent. L and M therefore cancel out of Q. Your codon table agrees: about log₄ 21 =
2.20 letters should matter per codon, and counting silent changes gives 2.28. An ignored letter still costs copying
time, a larger machine, and worse reading until the machine is good enough. So a third letter can sit there unused,
but only once the machine can handle it.

**Where this departs from your idea.** You tied length 4 to a much better *copier*. Here length loads the *reader*,
and one grade g improves both together. See decision 4.

**Mutation.** η moves as in the animated run. The ζ axis has a point at 0 and 139 points spaced evenly in log ζ from
0.1 to 5000; a birth moves one point up or down with probability 0.05 each, so ζ changes by a fixed percentage instead
of a fixed amount. Each of A, L, M and g moves one step, with a small probability ν. Changing the code spoils part of
what is already written:

| change | share of the information kept |
|---|---|
| larger alphabet, or any change of machine grade | all |
| smaller alphabet, A → A′ | A′/A |
| different number of meanings, M → M′ | 1 − s·\|M′ − M\| / max(M, M′) |
| **one letter more or less per word** | **1 − s·(1 − χ)**, with χ from 0 (Crick: total loss) to 1 |

If the new alphabet or length cannot carry M meanings, M drops to the new limit and the share kept is multiplied by
M′/M.

**Decay:** `γ = γ0·(1 − 0.002·η)`. The hand-made z⁸ term goes.

**Link between chirality and information (optional).** In one template system a wrong-handed monomer ends the growing
strand [25], so multiply Q by `exp(−cη·ζ·(1−|η|)/2)`. One or two wrong-handed letters in the *template* do no harm
[26], so cη should be scanned from 0.

**It contains the current model.** Freeze A, L, M and g; set F = 1, Q = 1, O = τ = cG = cη = 0 and Bmax = ∞; put the
z⁸ term back into γ; and use the old ζ axis and mutation spread. That is the model in the animation.

## 6. What follows from the formulas alone

1. **Information must clear two hurdles.** Each unit must earn more than it costs in errors and copying time. And the
   population must first cross a gap of width O, where a tape already costs but does not yet pay.
2. **Better copying allows more information, with diminishing returns.** With Bmax = 10, copying ten times better
   allows only about three times more.
3. **The letters are decided mainly by two measurable numbers:** k, how fast copying errors grow with the alphabet,
   and r, how much a machine gains from six letters instead of four. A large k favours two letters, a large r favours
   six or more.
4. **Word length tends to lock.** A new length takes over easily only if it does better with the χ·ζ it keeps than the
   old one does with ζ. Otherwise it must survive as a small minority until it has regained meanings. This reproduces
   Crick's argument, but the strength of the lock is set by χ, which is an input.
5. **Machine and information need each other.** Without a good machine, copying errors are so high that storing
   information never pays. Without information, a better machine brings only slightly more accurate copying of the
   soup, and dropping letters does that too, at no cost. So nothing starts unless machines are nearly free until then.
6. **Nothing stops the meanings at 21.** For 4 × 3, M rose to its limit of 25 in every set tested. Explaining 21 needs
   something more, such as today's reader not telling C from T.

## 7. Parameters

| quantity | range used | basis |
|---|---|---|
| copying error per letter at A = 4, no machine | 7–21% | measured without enzymes: 7.6% for a DNA-like system [28], 11% for RNA [29], 17–22% for RNA [30] |
| the same with the best machine | 0.04–0.7% | assumed; copying ribozymes today make about 1–11% [30–32] |
| k, growth of error with the alphabet | 1–4 | 4 → 6 letters: 1.5 ± 0.4 [33]. 2 → 4 letters: about 2 [28] to 4 [29] |
| r, machine gain from 4 to 6 letters | 1–2 | **open.** From 3 to 4 letters one ribozyme gained a factor of 20 [34]. From 4 to 6, one selection found a library at least 10 times richer in catalysts [35] |
| extra error for an odd alphabet | × 1–5 | assumed |
| c, q: how fast the needed grade rises with L | 0.5–1.5, 1–2 | **your hypothesis.** For: in *E. coli*, engineered tRNAs read one family of words with 30%, 11% and 6% efficiency at 3, 4 and 5 letters, though other words vary as much [36], and triplets look "simpler and sufficient" [37]. Against: a primitive reader may need *longer* words [18] |
| σ, b1: sharpness of the barrier; reading of single letters | 1.5–4, 0.05–0.5 | assumed |
| n0, h: distinct parts needed | 5–12, 1.5–3 | 10–12 amino acid types suffice for many folds, with rapid loss below 10 [24] |
| cG: net slowdown per machine grade | 0.03–0.28; also 0 and small values, see section 8 | in one simulation, cells with the split hold about 14% fewer replicators, which the authors relate to slower growth [6]; no speed was measured, so the range is assumed |
| χ: share kept when the word length changes | 0–1 | Crick: about 0 [10] |
| β, ζc: letters per unit of ζ, and what the soup must copy | 5–100, 0.02–0.5 | set the scale; assumed |
| d, oA, oG, oH, oM, τ | scanned over factors of 4–50 | no measurements found |
| Bmax, ν | 10, 10⁻⁶ | fixed by choice |

The two-letter errors behind k come from fixed templates or calculation, not from the same experiment as the
four-letter ones. I found no peer-reviewed error rate beyond six letters.

## 8. What the throwaway version shows

It implements section 5 exactly: code and formulas were compared at 4,000 random points. η is held fixed, except in
the last part. Parameters are drawn at random from section 7, with nothing tuned towards 4 × 3.

### Which code is best, ignoring history

Information pays at all in half of 1,500 random sets. Among those:

| model | 4 × 3 is best in | most frequent rivals (letters × length) |
|---|---|---|
| **full model** | **29 ± 2%, the most common code** | 2 × 5 (10%), 12 × 2 (9%), 10 × 2 (8%), 3 × 4 (7%) |
| without your machine barrier | 23 ± 1% | 2 × 7 (42%) |
| odd alphabets not penalised | 13 ± 1% | 3 × 4 (32%) |
| machine costs no time | 35 ± 2% | 12 × 2 (10%), 2 × 5 (9%) |
| benefit never levels off | 15 ± 1% | 2 × 5 (19%), 12 × 2 (14%) |

- **Your barrier works as you expected, but it is not the whole story.** It shortens the best words from 4.4 to 3.6
  letters on average, mainly by ruling out 2 × 7. It decides for 4 × 3 in 3% of sets and never against it.
- **Pairing and the levelling-off matter more.** Without the penalty for odd alphabets, 3 × 4 wins, as your
  compactness argument says it should. If the benefit never levels off, 2 × 5 wins.
- **Four letters need the right k and r.** Share of sets in which 4 × 3 is best:

| r \ k | 1 | 1.5 | 2 | 3 | 4 |
|---|---|---|---|---|---|
| 1.0 | 44% | 40% | 35% | 25% | 17% |
| 1.1 | 33% | 42% | 38% | 28% | 21% |
| 1.25 | 11% | 36% | 40% | 35% | 27% |
| 1.5 | 0% | 20% | 37% | 41% | 36% |
| 2.0 | 0% | 0% | 17% | 43% | 45% |

In the lower left six or more letters win, and in the upper right two letters do. The measured k of 1.5 to 4 is
compatible with 4 × 3 for most values of r; it is excluded only where k is low and r is high. The best test of this
model is therefore to measure k and r together: one copier run with four and with six letters, and the gain of a
machine made from each.

### Does a population from the soup get there?

**First, the soup must survive, and machines must be nearly free.** I ran 60 of the sets in which information can pay,
for 600,000 epochs each, starting from the soup. In 16 of them the population died out at the start at every machine
cost, because the 12-letter soup copies itself too poorly to keep up with decay. That leaves 44:

| net slowdown per machine grade (median over the sets) | populations that left the soup, of 44 |
|---|---|
| none | 21 |
| 0.2% | 10 |
| 0.7% | 3 |
| 2% | 0 |
| 7%, the range in section 7 | 0 |

When a machine costs something, populations improve their copying the cheap way, by dropping letters. At 2% per grade
all 44 ended as a two-letter soup, 35 of them with no machine at all. The difficulty is that information starts to pay
only at machine grade 4 at the earliest, and most often at grade 6, so a population has to climb most of the grades
with nothing to show for it. The test made all grades cheaper together, so it does not show whether a cheap start
alone would be enough.

**Second, when machines cost no time, the route decides mainly who leaves the soup, and less where they end:**

| variant | left the soup | length 1 or 2 | length 3 | longer | ended at 4 × 3 |
|---|---|---|---|---|---|
| **your path**: length grows from 1, random share χ of messages kept | 21 | 17 | 3 | 1 | **3** |
| the same without your barrier | 21 | 17 | 3 | 1 | 3 |
| a change of length destroys all messages (Crick) | 18 | 18 | 0 | 0 | 0 |
| a change of length destroys nothing | 19 | 13 | 4 | 2 | 4 |
| **three letters from the start**, length held, meanings free to grow | 23 | – | 23 | – | **10** |
| every code and machine grade present from the start | 51 | 25 | 13 | 13 | 11 |

- **Information starts with two-letter words, and most populations stay there.** This was so in all 21 soup runs,
  mostly with 6 to 12 letters in the alphabet. For 10 of the 17 that stayed, two letters is the best length.
- **Seven stopped short of a better, longer code, always at length 2.** Five of them ended at 6 × 2 although 4 × 3 was
  better, but by less than 10%. Only two of the seven went further when a change of length destroyed nothing, so
  spoiled messages are only part of the reason.
- **If Crick is right that a change of length destroys everything, none gets past two letters.** Three-letter words
  must then have been there from the start.
- **With the length held at three, four letters usually follow.** Part of this is built in: only the alphabet can
  vary, and four is the best alphabet for three-letter words in 11 of those 23 sets.
- **Your barrier was not really tested here.** Every population reached the best machine grade before it stored any
  information, because better copying alone selects for it, and three-letter words need only grade 2 to 3. With one
  grade for copier and reader, a good reader comes for free. See decision 4.

These are small numbers: enough to choose what to build, not to quote as results. The runs were also too short to be
final. Six of the 21 populations first stored information in the last 100,000 epochs, so longer runs would probably
see more of them leave the soup.

### Chirality and information

I re-ran the animated model with the optional link. The end state is the same (ζ ≈ 20.4), but the order changes.
Without the link, information has reached about 12 to 15 by the time one hand dominates (average ee beyond ±0.5, nine
runs). With a weak link (cη = 0.03) it has reached about 10. With a strong one (cη = 0.11) it waits near 1 until one
hand starts to win, and is about 5 when that hand dominates. The two linked cases are one run each.

## 9. Which model to build, and how it fits CLM

| step | model | answers | state |
|---|---|---|---|
| 1 | Landscape over A, L, M, g; no time | which code is best, and what that depends on | done in the throwaway version |
| **2** | **Dynamics over ζ, A, L, M, g (5 axes), η fixed** | does a population from the soup get to 4 × 3, and where does it lock | **build this first in CLM** |
| 3 | Add η and the chirality link (6 axes) | which comes first, hand or information | second |
| 4 | Rates that depend on the population: gene exchange between cells [38], a soup of compositions | why one code became universal | later |

**What already fits.** `SimpleEvolutionModel` in `Softellect.Math` takes any point type, any rate function and any
function that lists destinations, and it has 5D and 6D forms. `EeInfIntModel2` in CLM already wraps the 2D form, so
the new model would sit beside it. Steps 2 and 3 run on STL as it is. Step 4 can too, by rebuilding the rates every
epoch.

**What is missing, on the CLM side:**

1. **Unequal axes.** The ready-made mutation matrices give every axis the same size and step probability. Your TODO in
   `EeInfIntModel2.fs` (2025-03-25) already notes the second part. We need our own destination function.
2. **Tables from index to value**, because A, M and ζ are not evenly spaced.
3. **Moves that change ζ and the code together**, because changing the code spoils information.
4. **Parameters, statistics and charts.** Today's are written for the ee × information plane. The new model needs
   shares per code and a choice of 2D views for the animation.

**One small STL fix is advisable first.** The decay step in `SimpleEvolutionModel` does not limit losses to what a
cell holds, as the older CLM model does, so nearly empty cells can go negative. That falls on rare new codes, which
start with single members.

**"Tested up to 8 dimensions" is right for the parts, not for evolution.** Types, statistics and mutation matrices are
tested up to 8D. Full evolution runs exist in 2D and 3D only, so a short 5D evolution test should come first.

**Cost (an estimate).** A population from the soup filled up to about 19,000 grid points, and reaching 4 × 3 took
400,000 to 560,000 epochs. At the rate recorded for the 4D multiplication test, 600,000 epochs take about 9 hours per
run. The decay pass, the additions and the random draws come on top. Adding η multiplies this by the number of η
points covered: up to about 15 days with a 41-point axis. One random draw per destination point, instead of one per
flow, gives statistically the same process with about a tenth of the draws. That would be an STL change, and it is
worth making before step 3. Step 2 should also use only parameter sets in which the starting soup can sustain itself.

**Keep `ka` below about 2.** Above that, births in one epoch want more than the food plus the waste just recycled, and
the model falls into its food-shortage branch every second epoch. With Bmax = 10 the largest possible value is 1.65.

## 10. Decisions I need from you

1. **How does word length start?** (a) It grows 1 → 2 → 3 physically, as you propose, or (b) it is three from the
   start and only the meanings grow, as most of the literature argues. The test reaches 4 × 3 more often with (b), but
   there the length of three is put in by hand: (b) can explain the four letters, not the three. Only (a) can explain
   both. *I recommend building both. It is one model with two settings.*
2. **What pays for a machine until information does?** (a) Machines cost no replication time, only their description.
   (b) A copier speeds replication up, because it is a catalyst. (c) Cells with working copiers outgrow cells whose
   copiers have decayed, as in [5, 6]; this needs a level of cells holding many molecules, so it is a different and
   larger model. *I recommend (a) for step 2, because it is the only one I tested, and scanning cG through zero to
   small negative values to cover (b).*
3. **Is "meanings in use" its own axis, separate from word length?** *I recommend yes. Without it, a letter that is
   present but ignored cannot be expressed.*
4. **One machine grade, or separate grades for copier and reader?** You tied length 4 to the copier; here it loads the
   reader. *I recommend separate grades, although I have not tested them. With one grade, better copying makes the
   reader good for free, so your barrier never acts on the path. The price is one more axis.*
5. **May the hand-made limit on ζ go**, replaced by copying errors and a benefit that levels off? *I recommend yes.
   The cost is that new runs are not directly comparable with the old ones, and that Bmax becomes the new number set
   by hand. The main result depends on it: if the benefit never levels off, 4 × 3 is best in 15% of sets instead of
   29%, behind 2 × 5.*
6. **Should an alphabet with an unpaired letter be penalised?** This matters more than your barrier does: without it
   3 × 4 wins more often than 4 × 3. *I recommend yes, scanned from no penalty to a factor of 5.*
7. **How much does a machine gain from letters beyond four (r)?** There is no measurement to set it. *I recommend
   scanning 1 to 2 and reporting the result as a condition on r, not choosing a value.*
8. **Link chirality to information?** The evidence is mixed: wrong-handed monomers end strands in one system [25], but
   a ribozyme that copies across hands exists [27]. *I recommend off in step 2 and on in step 3.*

## 11. Sources

Each source was opened, or its abstract was (marked *abstract*). Full notes are in `specs/0047/.artifacts/research`;
the test tools are in `specs/0047/.manual/tools`.

1. Segré, Ben-Eli, Lancet (2000) PNAS 97:4112. *abstract*
2. Lancet, Zidovetzki, Markovitch (2018) J. R. Soc. Interface 15:20180159.
3. Vasas, Szathmáry, Santos (2010) PNAS 107:1470. *abstract*
4. Markovitch, Lancet (2012) Artificial Life 18:243. *abstract*
5. Takeuchi, Hogeweg, Kaneko (2017) Nature Communications 8:250.
6. Takeuchi, Hogeweg, Koonin (2011) PLoS Comput. Biol. 7:e1002024.
7. Wills, Carter (2018) BioSystems 164:155.
8. Kim et al. (2020) J. Am. Chem. Soc. 142:2317. *abstract*
9. Tupper, Shi, Higgs (2017) Life 7:41.
10. Crick (1968) J. Mol. Biol. 38:367.
11. Gardner et al. (2003) Proc. R. Soc. B 270:1177. *abstract*
12. Wu, Bagby, van den Elsen (2005) J. Mol. Evol. 61:54. *abstract*
13. Novozhilov, Koonin (2009) Biology Direct 4:44.
14. Travers (2006) Orig. Life Evol. Biosph. 36:549.
15. Higgs (2009) Biology Direct 4:16.
16. Butler, Goldenfeld (2009) Phys. Rev. E 80:032901. One proposed two-letter code is about 100 times less optimal.
17. Frank, Froese (2018) Orig. Life Evol. Biosph. 48:259. The code's expansion starts at the third letter. *abstract*
18. Baranov, Venin, Provan (2009) PLoS ONE 4:e5708.
19. Soto, Toha (1985) BioSystems 18:209. *abstract*; the 2.71 letters as given in Berryman (2006) arXiv:q-bio/0607039.
20. Tlusty (2007) J. Theor. Biol. 249:331.
21. Szathmáry (1991) Proc. R. Soc. B 245:91, *abstract*; review (2003) Nature Reviews Genetics 4:995.
22. Wills, Carter (2020) Int. J. Mol. Sci. 21:7392.
23. Genthon et al. (2025) Phys. Rev. Lett. 134:068402.
24. Murphy, Wallqvist, Levy (2000) Protein Engineering 13:149. *abstract*
25. Joyce et al. (1984) Nature 310:602. *abstract*
26. Kozlov, Pitsch, Orgel (1998) PNAS 95:13448. *abstract*
27. Sczepanski, Joyce (2014) Nature 515:440.
28. Rajamani et al. (2010) J. Am. Chem. Soc. 132:5880.
29. Duzdevich et al. (2021) Nucleic Acids Res. 49:3681.
30. Leu et al. (2011) Nucleic Acids Res. 39:8135.
31. Attwater et al. (2018) eLife 7:e35255.
32. Papastavrou, Horning, Joyce (2024) PNAS 121:e2321592121.
33. Ledbetter et al. (2020) J. Am. Chem. Soc. 142:2110.
34. Rogers, Joyce (2001) RNA 7:395. *abstract*
35. Jerome et al. (2022) PNAS 119:e2208261119.
36. Anderson, Magliery, Schultz (2002) Chemistry & Biology 9:237.
37. DeBenedictis, Söll, Esvelt (2022) eLife 11:e76941.
38. Vetsigian, Woese, Goldenfeld (2006) PNAS 103:10696.
