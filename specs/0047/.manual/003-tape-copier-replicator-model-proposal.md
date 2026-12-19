# From the soup to tape, copier and replicator: model proposal

Spec 0047, round 2. This is about models only; no F# until we agree on one. Round 1 (`002-…md` and `tools/`) is
unchanged and stays as history. The tools for this round are in `tools/02`. Section 10 lists the five decisions I need
from you.

Words used throughout: **4 × 3** means 4 kinds of letters in words of 3. A **part** is one building block of a machine.
**Meanings** are the kinds of parts that words can stand for. An **epoch** is one time step of CLM's evolution model.

## 1. In short

**Your setup holds up well against the literature,** with two corrections. A first copier that only *slightly* favours
its tape is not enough. And the first tape probably worked by its shape, with nothing reading it. Section 2 goes through
your points one by one.

**The first step out of the soup, in one sentence:** a short chain that speeds the soup up, made of letters that pair,
so that a catalyst already in the soup can copy it clearly better than it makes anything else. Pairing brings the
accuracy; the catalyst only has to bring speed.

**How large could the first ones be?** (sections 4 and 5)

- *Copier:* chance can find a given chain of about 30 to 50 parts if every part must be right, and up to 100 if 40%
  must. That is an upper limit. The smallest real RNA copier known has 45 letters.
- *Tape:* copying limits it before chance does. With four letters and the accuracy of plain base pairing, a tape can
  hold 3 to 11 letters that matter if it doubles growth, and 12 to 40 if it makes growth 11 times faster.

**The model** starts from a soup with no tape and no copier, and lets three sizes grow from zero: the copier, the
replicator, and everything else that is written on the tape. Alphabet and word length change along the way.

**What a throwaway version of it shows** (section 7). The populations below are 120 parameter sets chosen because
something can start in them. Over all sets, I estimate that about one in five would climb:

1. **The copier comes late.** In the 34 populations that ended with a copier written on the tape, it was never seen
   first. The tape's useful part and the replicator's parts usually appear together, before it.
2. **Most populations get stuck early,** at a tape of about 18 parts: 80 of 120. In 53 of them there was no path to a
   good code in small steps. The other 27 missed theirs. The main obstacle on the way is the copier: writing it down
   makes the tape longer, so it pays only once the rest of the tape is long enough.
3. **One ratio predicts well who gets through:** the length a tape can reach without a copier, divided by the length at
   which a copier pays. Above 1, 24 of 31 populations climbed; below 0.3, 5 of 55.
4. **4³ → 3⁴ is possible in the two steps you describe, but rare.** Going through 4 × 4 is the cheaper way round. From a
   finished 4 × 3 code, 3 to 34 of 120 populations ended at 3 × 4. The number depends on two things: whether a change of
   word length spoils what is already written, and whether an odd number of letters copies worse. Neither is known.
5. **Three first, then four letters, is possible.** With words of three from the start, 4 × 3 is the most common end of
   a climb (10 of 24), mostly by growing from 2 or 3 letters. But fewer populations climb at all: 24 instead of 40. And
   part of the result is built in: 3 × 3 has 27 words, but under the published limit only 13 meanings can be told apart,
   so four letters is the smallest alphabet that reaches 20. The model does not explain why words have three letters.
6. **Shrinking from N letters also works, but N = 12 is a hard place to start.** Fully developed 12 × 3 populations lose
   letters, and of those that keep words of three, none ends below four. But 76 of 120 populations that start with 12
   letters never leave the soup.

## 2. Your setup, step by step

| your step | what the literature says | in the model |
|---|---|---|
| The soup is a set of substances that, fed with energy, increases all its members | **This is a published definition**: "a set of species which all increase in number conditional on species in the set" [1]. It can be tested with one number (section 3). | The starting point, with nothing written |
| The copier copies the tape; something else must copy the copier | **Well known.** Von Neumann's machine has these parts: a tape, a copier B that copies only the tape, and a constructor A that builds from it, plus a small control unit that starts them in turn [2]. No part reproduces alone, only the whole does. | Three sizes that start at zero |
| The first replicator is the soup itself | **Plausible, contested.** Without a tape, a simulated soup hardly responds to selection [3]; others dispute this [4]. | At size zero, the soup does the building |
| The first copier is a better catalyst that slightly favours whatever is attached to it | **I found nobody who states this.** The nearest is a first copier that binds its tape only loosely [5]. A copier with no preference at all is not selected in a mixed pot [6]. | One number b: the preference. "Slightly" turns out not to be enough (section 5) |
| Chance and time limit the first sizes | **Done for RNA**: 21 letters if one star is searched, 32 for the observable universe [7] | Repeated for amino acids (section 4) |
| The first tape helped to build the replicator | **Supported in one form.** RNA strands of 67 letters, working in pairs, join amino acids [8]. They work by their *shape*; nothing is read. Another proposal: the first tRNA-like pieces marked strands for copying [9]. | A tape first works by its shape and is read in words only later |
| The three parts improve each other step by step | **Partly shown.** Simple peptides of ten lysines help an RNA copier work, without improving its accuracy [10]. In a well-stirred mixture the full loop dies out; it needs space or compartments [11]. | Compartments are assumed, as you say |
| 4×3 → 3×4 takes two steps | **Right, and both steps have a known obstacle.** A change of word length makes every existing message "unreadable and hence useless" [12]. And if letters pair up, their number "must be even" [14], which speaks against stopping at three. | Word length and alphabet are separate steps with separate losses |
| Three came first, then N letters shrank to 4 | **Three first: supported. Letters shrinking: only speculation** [13]. The better-known proposals have 2 letters growing to 4 [12, 14]. In one simulation the *words* shrank to three from longer ones [32]. | Both directions are possible; the model decides |
| Letters can be replaced and the copier copies them | **Right.** See below. | Changing letters is cheap, changing word length is not |

**On your word "replicator".** In this literature the replicator is usually the thing that gets copied. I keep your
meaning: the part that builds the copier and itself, today the ribosome with its tRNAs and the enzymes that load them.

**The replacement experiments.** You remembered correctly:

- A virus of cyanobacteria uses another base in place of *all* its A. Its copier "cannot discriminate" between the two;
  A is kept out by a separate enzyme that destroys its building block [15].
- *E. coli* was grown until up to 99% of its T was 5-chlorouracil (I could only read secondary reports) [16].
- *E. coli* has carried one extra pair of letters on a plasmid, copied by its own copiers, unchanged. When the supply of
  the pair stopped, its share fell to about 45% in three days and 15% in six, through ordinary copying errors, in cells
  that had mostly stopped growing [17].
- The ribosome reads three-letter words that contain a new letter about as well as natural ones [18].

They show that letters are exchangeable and that an unsupported letter disappears by itself. They do not show that life
once had more than four.

## 3. The soup and the three directions, as measurable quantities

**Soup.** Near zero concentration the amounts x follow `dx/dt = (K − γ)·x`, where `K_ij` is how fast substance j helps
to make substance i from food, and γ is how fast things are lost. The set is a soup in your sense exactly when the
largest eigenvalue of `K − γ` is positive and the mixture that belongs to it contains every member: then all of them
grow together [19]. The original CLM reactions (synthesis, catalytic ligation, activation with energy use, decay) are of
this form, so any CLM reaction set can be tested for being a soup.

**The three directions** leave the soup along three quantities, each of which starts at a natural zero:

| direction | quantity | in the soup | today |
|---|---|---|---|
| **tape** | letters that matter | 0 | 10⁶ and more |
| **copier** | preference b for the right letter over any one wrong letter; the odds of an error are (A − 1)/b | b = 1: an ordinary catalyst | about 10⁵ for a bare protein copier, 10¹⁰ with proofreading and repair [20] |
| **replicator** | parts of the builder that are written on the tape | 0: the soup builds | the largest share of the tape: in a minimal cell 41% of genes serve reading and building, 7% serve keeping and copying the tape [21] |

In these terms nothing has to appear overnight: every catalyst has some b, and the question is only how large it must
be. **This gradual route is an assumption, yours and mine.** Most published models of this step have a threshold with
two stable states, one dead and one alive. A gradual one exists when chains grow fast enough on their own, though its
authors call such a regime unrealistic [33]. For a related step, chains becoming uniform, the change is gradual unless
the starting materials are exactly symmetric [34].

## 4. What chance can find

Trying random chains, the longest one that turns up once is

```
m = log10(tries) / cost        cost of one part = f·(H + hand)/ln 10 + log10(1/g)
```

H is the variety of the building blocks, "hand" the price of one-handedness, f the share of parts that must be exactly
right, and g the chance that a growing chain gets one more block instead of stopping.

- **Amino acids are a poor alphabet.** Ten kinds were available early, but half of the mix was glycine and a quarter
  alanine [22]. That is worth only **4.1 equally common kinds**, or 5.8 with both hands present. So amino acids and four
  nucleotides give nearly the same answer.
- **Time hardly matters.** Life had somewhere between 70 and 800 million years [23, 24], but ten times more time, or ten
  times more ocean, adds only **1 to 2.5 parts**. Chain length matters far more.

| amino acids, both hands present | 10³⁰ tries | 10⁴⁰ tries | 10⁵⁰ tries |
|---|---|---|---|
| every part must be right, average chain of 2 | 24 | 32 | 40 |
| every part must be right, average chain of 10 | 35 | 47 | 59 |
| 40% of the parts must be right, average chain of 10 | 76 | 102 | 127 |

**Which column applies is my estimate, not a measurement.** I use 10⁴⁰. One published calculation works out at 1.5 ×
10⁴⁰ per planet over 10 billion years, far longer than life had, and its author calls the production rate in it "a gross
overestimate" [35]. Another, for peptides, fills the whole ocean with working sites and gets 10⁵⁶ [25]. So read the
middle column as an upper limit: **about 30 to 50 parts if every part must be right, 100 if 40% must.**

**A real copier of that size was published this year.** It has 45 RNA letters. It descends from a strand found in random
pools, improved by further rounds of mutation and selection. It copies RNA from ready-made blocks of three letters, with
94.1% accuracy per letter [26]. It is very slow (0.2% yield in 72 days), and its own complement and itself were made in
separate reactions. The authors estimate that this fold makes up 9.5 × 10⁻¹⁷ of random sequences. By my arithmetic that
is one molecule in a quarter of a milligram of random 45-letter RNA. The obstacle is not the number of sequences but
getting chains that long: without enzymes, only about 10 letters are beyond dispute [7].

**The first tape needs no luck.** A copier copies whatever is attached, so the tape need not match it. Tapes of 5 to 10
parts are everywhere: any given one turns up within 10⁶ to 10¹² tries for amino acids, and 10⁷ to 10¹⁴ for nucleotides.

**One-handed blocks help.** In a one-handed pool the longest chain found is 1.2 times longer for amino acids and 1.4
times for nucleotides. This is a direct link to CLM: breaking the symmetry first makes the first copier easier to find.

## 5. How slight may the first preference be?

A tape with n letters that matter stays only if what it brings outweighs the copies that go wrong. If a compartment with
the tape grows (1 + s) times as fast as one without it, the copier must prefer the right letter by at least

```
b  >  (A − 1) / ( (1 + s)^(1/n) − 1 )
```

| smallest b, for a tape of 5 letters that matter | 2 letters | 4 letters | 12 letters |
|---|---|---|---|
| tape makes growth 10% faster | 52 | 156 | 572 |
| twice as fast | 7 | 20 | 74 |
| 4 times as fast | 3 | 9 | 34 |
| 11 times as fast | 1.6 | 5 | 18 |

- **"Slightly" is not enough**, unless the first tape is worth a great deal or has only two letters.
- **Pairing of nucleotides supplies enough for a valuable tape.** RNA and DNA copied with no catalyst at all make 6% to
  18% errors [27–29], which is b = 14 to 49. That keeps a tape of 5 letters out of four kinds if it makes growth at
  least 1.35 to 2.7 times faster, but not if it adds only 10%. For amino acids I found no such pairing; the nearest is a
  short peptide fibril that selects which amino acids are added to it [30]. So the tape was probably made of pairing
  letters even if the machines were not.
- **The first tape must be short and valuable, and few letters help.** This already works against a soup-like tape of 12
  letters.

Several tapes per compartment relax this only if one right tape is enough for the full gain. I solved both cases
exactly, with decay of the tape. If the gain grows with the share of right tapes, the copier has to be about as good or
better.

**The largest first tape** follows from the same formula, solved for n. For four letters:

| the first tape makes growth | b = 14 (poor pairing) | b = 49 (good pairing) |
|---|---|---|
| twice as fast | 3 letters that matter | 11 |
| 4 times as fast | 7 | 23 |
| 11 times as fast | 12 | 40 |

If only 40% of the letters matter, the whole tape can be 2.5 times as long. At the upper end this meets the limit of
chance, 29 to 40 nucleotides at 10⁴⁰ tries. With two letters instead of four, the limits are about three times higher.

## 6. The model

**State.** Five numbers describe a compartment's written tape. The existing axis η (the excess of one hand over the
other) is in the formula for later and is held at 0 here:

| axis | meaning | in the soup | range tested |
|---|---|---|---|
| **c** | parts of the copier that are written on the tape | 0 | 0 … 675 |
| **r** | parts of the replicator (reader and builder) written on it | 0 | 0 … 675 |
| **z** | everything else on it that speeds up growth | 0 | 0 … 1500 |
| **A** | kinds of letters | any | 2, 3, 4, 5, 6, 8, 10, 12 |
| **L** | letters per word; **L = 1: the tape works by its own shape and nothing is read** | 1 | 1 … 5 |

The start is c = r = z = 0: nothing is written, and the soup does all the work at its own rate k0. So there is no tape
and no copier at the beginning, and the soup cannot die out, because k0 is its own measured growth.

**Rates.** With P = c + r + z and G the net growth of a line that is copied correctly:

```
G  = (ka / k0) · Q
ka / k0 = (1 + η²/2) · B / (1 + μ·(c/ok(c) + r/ok(r) + z/ok(z)) + τ·L·P·10^(−c*/δs))
B  = 1 + q / (1 + q/Bmax)          q = s1 · (z/5) · φ(M)/φ(4) · [d if L = 1] · y · ok(z)
Q  = (1 + ω)^(−κ·P·log_A M)        ω = (ω0·10^(−c*/δ) + 10⁻⁶) · ((A − 1)/3)^k · [penalty if A is odd]
ok(m) = (1 + ωr)^(−κ·min(m, m1))   ωr = 0 if L = 1, else e0·(e^(−g(L−1)) + h(L−1)^j)·10^(−r*/δr) + 10⁻⁶
y  = 1 + (Y − 1)·r*/(r* + r1)      φ(n) = n^u / (n^u + n0^u)
M  = A if L = 1, else min(limit of the code A × L, 20, M0 + r/ρ)
c* = c·φ(M)/φ(20)                  r* = r·φ(M)/φ(20)
```

In words:

- **Q, the chance of a good copy,** falls with the length of the tape and rises with the size of the copier. More
  letters make copying harder: this is the load on the copier.
- **B, the benefit,** comes from what is written, and levels off. The replicator multiplies it (y), and adds meanings
  (M).
- **ok, the share of products that work,** depends on reading errors. Short words pair weakly and long words are hard to
  handle: this is the load on the replicator, and it is where your barrier for longer words sits.
- **Every part costs** material (μ) and copying time (τ).
- **Parts and letters.** A part takes log_A M letters on the tape, and only a share κ of them matters. So the letters
  that matter, which section 5 counts, are κ · P · log_A M.
- **The machines obey the same code.** With few meanings, copier and replicator are built from poor parts and do less
  (c*, r*).

**Moves.** A correct copy stays. Otherwise the copy loses one step of c, r or z, whichever was hit. Rare changes add or
remove one step of c, r or z, or move A or L to the next value in the table:

- *Dropping a letter* keeps 50% to 100% of what the smaller alphabet can still say.
- *Changing the word length* keeps a random share, from nothing to everything.
- *Starting to read* loses nothing, because no words are written yet. At that moment any word length can be chosen.

**What the parameters rest on.** There are 26. I drew them at random over wide ranges instead of choosing values. A
first tape of 5 parts then multiplies growth by 0.9 to 3.6 (middle 80% of the sets), typically 1.4, after its own cost.

| basis | parameters |
|---|---|
| measured | error without a copier ω0 (6% to 20% at four letters) [27–29] |
| published formula | limit on meanings for a code A × L (round 1); not one of the 26 |
| loosely guided by data | price of more letters k, reading errors e0, benefit of more meanings n0 and u, share of parts that matter κ |
| **assumed, and the result depends on them most** | **cost of copying time τ; value of the first tape s1; parts needed for ten times better copying δ (15 to 300); penalty for an odd number of letters (1 to 5 times more errors)** |
| assumed | the same for speed δs and reading δr; the replicator's help r1 and Y; reading of short and long words g, h, j; size limits m1, M0, ρ, Bmax; discount d for working by shape; cost of material μ; what a changed letter or word length spares; mutation rate ν |

The formulas were coded a second time from this page and agree with the first version to 12 digits.

## 7. What the throwaway version shows

Two kinds of test: a scan of 1000 random parameter sets with no time in it, and full populations of 10¹⁸ over 1,000,000
epochs. In both, a population has **climbed** when it reaches at least half of the best growth that any code could give.

### 7.1 Is there a path in small steps?

For each set I looked for the best route from the soup to a code that counts as climbed, and asked how many parts must
appear *at once* along it.

| what is assumed | open in steps of up to 5 parts | open if chance supplies up to 40 parts |
|---|---|---|
| **all ranges of section 6** | **34%** | **56%** |
| copier prefers the right letter 3 times | 1% | 4% |
| 10 times | 3% | 18% |
| 50 times | 29% | 67% |
| first tape worth little (s1 = 0.1: growth typically +2%) | 11% | 23% |
| first tape worth much (s1 = 3: typically 2.4 times) | 43% | 73% |
| copying gets ten times better every 15 parts | 46% | 77% |
| every 150 parts | 32% | 48% |

- **A strong preference and a valuable first tape open the path.** This repeats section 5 for the whole climb.
- **Larger jumps would help, but mostly not at the start.** Jumps of up to 40 parts open another 22% of the sets. In
  most of these the large jump comes later, in a population that already has a tape, so one lucky find in the soup does
  not do it (section 7.2).

### 7.2 Full populations

I ran the first 120 sets in which at least one code, good or poor, can be reached in small steps. In 67 of the 120 a
good code can be reached that way, one that counts as climbed. These numbers therefore describe a favourable selection,
not all sets.

| start and rules | left the soup | read words | copier on the tape | climbed |
|---|---|---|---|---|
| **from the soup, word length free** | 120 | 56 | 34 | **40** |
| word length grows 1 → 2 → 3 one by one | 120 | 47 | 25 | 29 |
| words of three from the first word on | 120 | 41 | 19 | 24 |
| chance supplies the best tape of up to 45 parts at the start | 120 | 57 | 47 | **54** |
| the first tape has 12 letters (your 12 × 1) | 44 | 8 | 4 | 7 |
| words can be read only with a written replicator of 27 parts or more | 119 | 29 | 31 | 36 |
| the same, 60 parts or more | 119 | 25 | 28 | 35 |

- **An open path is necessary but not sufficient.** All 40 climbs came from the 67 sets that have one, none from the
  other 53. The remaining 27 had a path and missed it.
- **A lucky start helps mainly where a path exists.** It raises the climbs there from 40 to 52 of 67. Of the 53 sets
  without a path, only 2 climbed.
- **Populations get stuck early and for good,** typically within 20,000 epochs, at a tape of about 18 parts and a tenth
  of the best growth. In none of the 80 was there a better state within two moves.

### 7.3 Where they get stuck

**In a code without a future.** In 42 of the 80 stuck populations, even the best state of their own code is below half
of the best growth. In 37 of these 42 the tape works by its shape. Mostly there was no better way out: 36 of the 42 had
no path to a good code. The other 6 took the code that paid most at once and passed the better one.

**Before the copier.** A copier of c parts lowers the error, but makes the tape c parts longer. Its first part pays only
if the rest of the tape is longer than

```
P2 = δ* / 2.3        δ* = parts needed for ten times better copying, with the meanings in use
```

Without a copier, a tape can grow to at most about `P1 = 1/(κ·a·ln(1 + ω))`, where a = log_A M is the number of letters
needed per part and ω is the odds of a wrong letter. In practice it reaches about half of that. **So a climb is likely
when P1 is larger than P2.** Both follow from the parameters and the code of the first tape:

| P1 / P2 | populations | climbed | ended with a copier on the tape |
|---|---|---|---|
| below 0.1 | 29 | 2 | 1 |
| 0.1 to 0.3 | 26 | 3 | 0 |
| 0.3 to 1 | 34 | 11 | 10 |
| above 1 | 31 | **24** | **23** |

- **It is a strong tendency, not a law.** 16 of the 40 climbs had P1 below P2, and 7 of the 40 never wrote a copier. P1
  does most of the predicting, and P2 adds to it.
- Of the 79 populations that got stuck without a copier, 77 have a tape shorter than P2, typically 12% of it.
- Where a copier did appear, the rest of the tape was typically 110 parts long (middle half: 54 to 195). This length
  scales with δ, which is assumed. Until then the copier stays what you called it, a better catalyst supplied by the
  soup.

### 7.4 Which part comes first

In the 34 populations with a copier on the tape, it was never seen first. In 9 the order was clearly useful part, then
replicator, then copier. In 21 the first two appeared together, and in 2 all three did. In the last 2 the copier came
before the replicator or together with it. I looked every 10,000 epochs, so "together" means within that time.

**The model does not show what the first tape did.** The replicator's parts cannot come before the useful ones here *by
construction*, because they only multiply what those do. So your guess that the first tape helped the replicator rests
on the experiment in section 2 [8], not on this model.

### 7.5 Letters and word length

**From the soup.** When first seen, 78 of the 120 tapes work by shape and 42 already use words, mostly with fewer than
40 parts in all. How a climb ends depends on how word length may change:

| word length | codes at the end of successful climbs |
|---|---|
| free | 3 × 5 (10), 2 × 5 (8), 4 × 5 (5), 3 × 4 (3), other codes once or twice |
| one step at a time | 6 × 2 (4), then 3 × 5, 3 × 4, 4 × 3 and 2 × 5 (3 each) |
| **three from the first word on** | **4 × 3 (10)**, no other code more than twice |

- **4 × 3 after "three first" does not need the penalty for odd letter numbers.** Without it, 4 × 3 is still the most
  common end, 14 of 32 climbs, ahead of 3 × 3 with 6.
- **But it is partly built in.** 3 × 3 has 27 words, but words that are easily confused must share a meaning. The
  published limit leaves 4 meanings for two letters, 13 for three and 25 for four. So four is the smallest alphabet that
  reaches 20. What the model adds is that populations can get there step by step.
- **Once words are read, their length mostly stays:** in 46 of 57 populations with free length. That supports "the
  length froze early", not "it froze at three": only 3 of the 57 started with three.
- **Five letters per word are the edge of my range,** and 24 of 40 free climbs end there. Read it as "few letters in
  long words, if nothing stops it", not as a result about five.
- **Requiring a reader changes little in how many climb.** If words can be read only once 27 or 60 parts of the
  replicator are written, every tape starts by its shape and only 29 or 25 populations ever read words, instead of 56.
  But 36 or 35 still climb, instead of 40, and about half of those still end at five letters per word.

**4³ → 3⁴.** You are right that it takes two steps, and 4 × 4 is the natural middle. The model changes one thing at a
time, so it needs two steps as well. I started 120 populations at their best 4 × 3 state:

| | 3 × 4 is the better code in | ended at 3 × 4, if a change of word length spoils part of what is written | ended at 3 × 4, if it spoils nothing |
|---|---|---|---|
| with the penalty for odd letter numbers | 49 of 120 sets, 18 by more than 1% | 3 (111 stayed at 4 × 3) | 12 (89 stayed) |
| without it | 94 of 120 sets, 38 by more than 1% | 12 (99 stayed) | 34 (68 stayed) |

- **The two steps can be taken, and your order is the cheaper one.** If a change of word length spoils nothing, the
  middle state 4 × 4 typically keeps 99.9% of the growth. Dropping a letter first, through 3 × 3, keeps only 38% (58%
  without the penalty), because up to half of the meanings are lost with it. 4 × 4 was never the leading code in any
  record on the way to 3 × 4, so it is a short passage. I record only every 10,000 epochs and can miss short stays.
- **What blocks the change is the rewriting.** If changing the word length spoils part of the tape, the middle state
  typically keeps only about half of the growth, whichever way round. Then even a better 3 × 4 is rarely reached.
- **The gain is small.** With the penalty, the two codes typically differ by half a percent. Where 3 × 4 is more than 1%
  better and nothing is spoiled, about half of the populations get there with the penalty (9 of 18) and two thirds
  without it (25 of 38).
- **Whether 3 × 4 is better at all depends on the penalty,** which is my assumption. Without it, 3 × 4 is the best of
  all 40 codes in 76 of 120 sets, which agrees with your point in round 1 that 3⁴ is the most compact.

**Three first, then N shrinks to 4.** I started 120 populations from their best 12 × 3 state; in 10 of them that state
is the bare soup. Of the 120, 91 ended with words of three, and 74 of those had lost letters: 28 ended at 4, 34 at 6, 8
at 8 and 4 at 10. **None of them ended below four.** The others stopped early for two reasons: going from 12 to 4
letters typically makes growth only 6% faster, and from 6 the way down leads through five letters, which carries the
penalty for an odd number.

So your alternative works as a mechanism. Its weak spot is the start, because a first tape of 12 letters needs a far
better copier (section 5).

## 8. Weak points

1. **The 120 populations are a favourable selection.** Over all sets, 34% have a path to a good code, and 40 of 67 such
   sets climbed. So I expect about one in five to climb, but I did not simulate all sets.
2. **The value of the first tape (s1) is not measured,** and the result depends on it: 11% of sets are open if it is
   worth little, 43% if much.
3. **The penalty for an odd number of letters is assumed.** It decides which of 3 × 4 and 4 × 3 is the better code: with
   it, 3 × 4 is ahead in 49 of 120 sets, without it in 94 (section 7.5). The argument behind it is that letters pair up.
4. **"A bigger copier copies better" is assumed.** Today's RNA copiers do not show it (decision 5 in section 10).
5. **Gradual growth out of the soup is assumed** (section 3). If that step has a threshold, a population needs luck
   there too.
6. **Large steps are too easy.** The size axes get coarser upwards: near 200 parts one step adds 100 parts, as often as
   one step near the start adds 5. Only the first steps are in the fine part. At the length where a copier appears, one
   step is already 30 to 65 parts.
7. **Reading starts for free** in the main version, with whatever replicator there is, often 12 parts or fewer.
   Requiring a replicator of 27 or 60 parts first changes little in how many climb (section 7.5).
8. **Compartments are assumed, not modelled.** In a well-stirred mixture the loop would die out [11].
9. **More than 4 letters rests on no experiment with a first copier.** How fast copying gets worse with more letters is
   a scanned number (k).

Stepwise growth of a copier has been simulated before: on a surface, strands grew from 5 to about 35 letters while
copying became more accurate [31]. Here the copier also has to pay for its own description, next to a replicator.

## 9. Which models to build, and how they fit CLM

| step | model | answers | effort in CLM |
|---|---|---|---|
| 1 | **Soup test.** Largest eigenvalue of `K − γ` for an existing CLM reaction set | is this set a soup in your sense, and what is its k0 | small: the reactions exist, only the matrix and the eigenvalue are new |
| 2 | **First tape in the soup.** Add to that set one chain that others attach to, with preference b | what b a catalyst needs, and what the first tape is worth (s1) | moderate: one new reaction type, a copying version of catalytic ligation |
| **3** | **The ladder** of section 6: c, r, z, A, L with η fixed | which part grows first, where it stops, which code it ends with | moderate: `SimpleEvolutionModel` in 5D, as planned in round 1 |
| 4 | Add η | whether the hand or the tape comes first | later |

**Step 2 matters most**, because it replaces two numbers the result depends on strongly, the preference b of a plain
catalyst and the value s1 of a first tape, by a calculation in CLM's own terms. I found no measurement of either.
Peptides up to length 5 already exist there, and 5 is also the length of the first tape here.

What I wrote in round 1 about unequal axes, tables from index to value, moves that change several axes, and the decay
step in `SimpleEvolutionModel` applies unchanged to step 3.

## 10. Decisions I need from you

1. **Are the three parts right?** Copier, replicator, and everything else that helps growth, all written on one tape,
   with the soup doing whatever is not written yet. *I recommend yes.*
2. **May the first tape work by its shape, with reading starting later?** It is the role with the clearest experiment
   behind it [8]. It also makes your "soup = 12 × 1" a special case, L = 1. *I recommend yes.*
3. **One material at first, or two?** Chance can find a protein chain of 30 to 50 parts as easily as an RNA one,
   although no protein of that size that copies is known. But its sequence cannot be written back onto a tape, so it
   would have to be found again and again. *I recommend one material for the first tape and copier (the copier is its
   own tape), with proteins coming in when reading starts.*
4. **Where do s1 and b come from?** (a) Scanned, as here, or (b) calculated from CLM reactions, step 2 above. *I
   recommend (b).*
5. **Does a bigger copier copy better?** The model assumes so. Among today's RNA copiers it does not hold: one of 45
   letters copies about as well as one of 182, under different conditions [26, 36]. What did help was an added module,
   which halved the errors [37]. *I recommend keeping the assumption for now, scanning δ, and reporting every result as
   a condition on it.*

## 11. Sources

Each was opened, or its abstract was (marked *abstract*), unless noted. Notes are in
`specs/0047/.artifacts/02/research`.

1. Blokhuis, Lacoste, Nghe (2020) PNAS 117:25230.
2. von Neumann (1966) Theory of Self-Reproducing Automata, pp. 84–86.
3. Vasas, Szathmáry, Santos (2010) PNAS 107:1470.
4. Markovitch, Lancet (2012) Artificial Life 18:243. *abstract*
5. Ma et al. (2010) Astrobiology 10:437. *abstract*
6. Bianconi et al. (2013) PLoS Comput. Biol. 9:e1003051.
7. Totani (2020) Scientific Reports 10:1671.
8. Bose et al. (2022) Nucleic Acids Res. 50:1815.
9. Weiner, Maizels (1987) PNAS 84:7383. *abstract*
10. Tagami, Attwater, Holliger (2017) Nature Chemistry 9:325.
11. Wills, Carter (2018) BioSystems 164:155, reporting Füchslin, McCaskill (2001) PNAS 98:9185.
12. Frank, Froese (2018) Orig. Life Evol. Biosph. 48:259.
13. Rios, Tor (2013) Israel J. Chem. 53:469.
14. Crick (1968) J. Mol. Biol. 38:367; Levy, Miller (1998) PNAS 95:7933, *abstract*.
15. Czernecki et al. (2021) Nature Communications 12:2420.
16. Marlière et al. (2011) Angew. Chem. Int. Ed. 50:7109. Read only through later papers.
17. Malyshev et al. (2014) Nature 509:385.
18. Zhang et al. (2017) Nature 551:644.
19. Unterberger, Nghe (2022) J. Math. Biol. 85:26.
20. Bebenek et al. (1990) J. Biol. Chem. 265:13878, *abstract*; Lee et al. (2012) PNAS 109:E2774.
21. Hutchison et al. (2016) Science 351:aad6253.
22. Higgs, Pudritz (2009) Astrobiology 9:483.
23. Moody et al. (2024) Nature Ecology & Evolution 8:1654.
24. Pearce et al. (2018) Astrobiology 18:343.
25. Mosqueira (1988) Orig. Life Evol. Biosph. 18:143.
26. Gianni et al. (2026) Science 391:1022.
27. Rajamani et al. (2010) J. Am. Chem. Soc. 132:5880.
28. Leu et al. (2011) Nucleic Acids Res. 39:8135.
29. Duzdevich et al. (2021) Nucleic Acids Res. 49:3681.
30. Rout et al. (2018) Nature Communications 9:234.
31. Scheuring et al. (2003) Orig. Life Evol. Biosph. 33:319, reviewing Szabó et al. (2002) Nature 420:340.
32. Baranov, Venin, Provan (2009) PLoS ONE 4:e5708.
33. Wu, Higgs (2012) Biology Direct 7:42.
34. Tupper, Shi, Higgs (2017) Life 7:41.
35. Koonin (2007) Biology Direct 2:15. The figure per planet is my arithmetic from its numbers.
36. Papastavrou, Horning, Joyce (2024) PNAS 121:e2321592121.
37. McRae et al. (2024) PNAS 121:e2313332121.
