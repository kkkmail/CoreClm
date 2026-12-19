# The soup test, and a second look at tape, copier and replicator

Spec 0047, round 3. You agreed to the five recommendations of `003`, asked for the soup test (step 1 of its section 9),
and asked to check on the web whether the tape, copier and replicator hypothesis is the right one. This is both. Rounds
1 and 2 are unchanged. The tools are in `tools/03`.

Words used throughout: a **set** is one CLM reaction set, made by CLM's own generator from a default id and a seed. A
**letter** is an amino acid of one hand, so 20 amino acids are 40 letters. **Uncatalysed synthesis** is the slow plain
reaction `food → letter` (rate 0.001 in all these sets). **Flow** is explained in section 2.

## 1. In short

**The CLM sets you ran are soups.** I tested 100 sets each of `1000016002` and `1000018001`, with n = 20, m = 3 and y0 =
10 as in your command files. All 200 start from food alone and then keep remaking themselves.

1. **How fast they grow, k0:** typically about 1 per unit of CLM time, so they double in 0.7 units. A letter left alone
   lives about 1000 units.
2. **The test I proposed in `003` was wrong for CLM.** It looks at the set near zero concentration. There it says "not a
   soup" for every CLM set, whatever the rates are. I replaced it (section 2).
3. **Whether a set can make itself at all has a sharp limit: about 3 catalysts of synthesis per amino acid.** Below that
   the chain of who-makes-whom has gaps. Your sets have 8 to 9.
4. **Growing out of nothing can need a push.** In 126 of the 200 sets there is a threshold: the set stays at flows at
   which it would not have started. Your uncatalysed synthesis is strong enough to push it over at slow flows.
5. **A soup can fall apart by itself.** In 3 of the 200 sets, letters compete until a slow one that the others need is
   gone, and then everything collapses. A trickle of uncatalysed synthesis, 4% to 8% of CLM's, prevents it.
6. **Some soups choose a hand on their own,** 24 of the 200. Those typically grow about twice as fast as the same set
   with both hands equal.

**Is the tape, copier and replicator hypothesis the correct one?** Nobody can say today. It is one of several serious
views, not the mainstream one. The three parts are right for life today. The weakest claim is that the first tape helped
the *replicator*. Section 4 goes through it and says what I would change.

Three decisions for you are in section 5.

## 2. The test

**Your definition:** a set of substances that, with energy flowing in and entropy flowing out, can increase the amount
of all its members.

**As a test.** Put the set in a flow. Fresh food comes in, and everything, food included, leaves at rate g. If the
amounts stay constant although a share g of everything leaves per unit of time, then every member is being remade at
rate g. So:

> **k0 is the largest flow g at which the set keeps itself.** It is a soup if k0 is above zero.

A growing compartment does the same to its contents: growth dilutes them. So k0 is also the fastest growth that the set
can support. The equations are CLM's own, with one term added, and the total stays y0, as in CLM:

```
dx/dt = (CLM's reactions) + g · (inflow − x)          inflow: food at y0 = 10, nothing else
```

I ask it twice, because the answers differ:

- **with the uncatalysed synthesis on,** as in CLM: does catalysis take over, so that it makes more than half of the new
  letters? Up to which flow does that *start* from food alone, and up to which flow does it *stay*?
- **with it switched off:** does the set hold *by itself*? This is the strict form of your definition.

**What was wrong in `003`.** Section 3 there said that any CLM set can be tested with the largest eigenvalue of `K − γ`
near zero concentration. That works if one made molecule can make another one from food. In CLM the catalysts are chains
of three, and a chain needs other *made* molecules to meet. Near zero that never happens, so the loop does not show up.
I checked all 520 sets: none has a closed loop near zero. The soup exists only at finite amounts, and this is also why
there can be a threshold.

## 3. Results

Flows are medians over the sets of a family. The two families you ran are in bold, the others vary one thing at a time.
Three more families, left out here, fit in between.

| default id | what it is | catalysts per amino acid | sets | can make itself | starts up to | stays up to | holds by itself |
|---|---|---|---|---|---|---|---|
| 1000021002 | catalysed destruction only | 0 | 30 | 0 | – | – | 0 |
| 1000016000 | each catalyst makes one amino acid | 1.6 | 30 | 0 | 0.32 | 0.32 | 0 |
| 1000017002 | fewer catalysts | 2.9 | 30 | 28 | 0.48 | 0.48 | 24 sets, up to 0.24 |
| **1000016002** | | **7.7** | **100** | **100** | **0.85** | **0.95** | **100 sets, up to 0.87** |
| 1000022002 | no catalysed destruction | 7.7 | 30 | 30 | 0.81 | 0.86 | 30 sets, up to 0.80 |
| 3000016002 | waste recycled 100 times faster | 7.7 | 30 | 30 | 0.84 | 0.88 | 30 sets, up to 0.82 |
| **1000018001** | | **9.3** | **100** | **100** | **0.92** | **1.04** | **100 sets, up to 0.93** |
| 1000018002 | more catalysts | 15.4 | 30 | 30 | 1.15 | 1.49 | 30 sets, up to 1.43 |
| 1000016010 | each catalyst makes all amino acids | 32 | 30 | 30 | 1.52 | 2.48 | 30 sets, up to 2.42 |

### 3.1 Can it make itself?

This needs no rates. Keep only the letters that some catalyst makes and whose catalyst consists of kept letters, and
repeat. With catalysts of three random letters, theory gives a limit of 3.09 catalysts per amino acid for many letters.
With 20 amino acids it is a transition: 21% of random sets can make themselves at 2, 86% at 3, all at 4.

The CLM sets follow it: none of 30 at 1.6, 28 of 30 at 2.9, all from 7.7 on. That self-making appears suddenly once
catalysis is dense enough is an old result for random networks [1, 2]. What is new here is the number for CLM.

**Catalysis alone does not make a soup.** In family 1000016000 catalysis makes most of the letters in all 30 sets, as
long as the uncatalysed synthesis supplies the missing ones. Switch that off, and all of them die.

### 3.2 How fast does it grow?

- **It depends mainly on how many catalysts there are,** because food enters only through them. Twice as many catalysts
  give about 1.6 times the k0.
- **Catalysed destruction and waste recycling hardly matter.** At such flows waste leaves before it is recycled.
- **The spread between sets is large** within one family: 10% of the 200 sets stay beyond a flow of 2.9, and the best
  one up to 10.8. The fastest ones are small teams of 4 to 20 letters, about half of them mostly of one hand (section
  3.5).

### 3.3 Does it need a push?

The loop needs three letters to meet in a catalyst, so below a certain amount it cannot close.

- **With the uncatalysed synthesis off, the set needs a seed** of about 8% of its settled amount (at half of k0).
  Anything less dies out.
- **With it on, the flow decides.** 126 of the 200 sets stay at flows more than 5% above the fastest one at which they
  start, and 35 at more than twice that flow. In the other 74 there is no such difference.
- **At slow flows the start is safe.** At a tenth of the largest flow, 199 of the 200 sets start from food alone, and
  would still do so if the uncatalysed synthesis were typically 80 times slower. At half of it, 166 start, and the
  margin is only 4 times.

So the soup itself can have the threshold that `003` listed as weak point 5. In your sets it matters only when dilution
is fast.

### 3.4 What makes it fall apart?

All letters use the same food. A letter with poor catalysts is squeezed out slowly. If the others do not need it, the
set goes on with fewer letters. If they do, everything collapses.

- In 197 of the 200 sets the soup still holds by itself at more than half of the largest flow, typically at 92% of it.
- In the other 3 the set holds by itself only at much slower flows, if the uncatalysed synthesis is off. With 4% to 8%
  of the normal rate it stays together.
- Near the limit of 3 catalysts it is common: 16 of the 28 sets that can make themselves.

So the strict form of your definition is stricter than it looks: "all its members" includes the slowest one that the
others need. This suggests a job for the first tape: to keep a member that the soup would lose. That is my idea, not
something I found in the literature.

### 3.5 One hand, several states

- **24 of the 200 sets choose a hand at k0,** letter by letter, although their reactions are exactly symmetric. They
  then typically grow 2.2 times as fast as the same set with both hands equal, and often with only 6 to 18 letters. It
  is the symmetry breaking CLM was built for, seen here as faster growth.
- **45 of the 200 have more than one way to be a soup:** different starts end in different self-making states with
  different k0. So a soup has something that could be selected, without any tape. A 2026 model of two such networks
  reports the same: alternative stable states which, in compartments that divide, give "an analog of genetic adaptation
  before template-based replication" [3]. My test has no selection in it.
- **10 of the 200 never settle** at some of the flows tested, but swing between high and low.

### 3.6 Sets with activated catalysts

In the family 4005000005 a catalyst first has to be charged with a sugar, and ligation is 1000 times slower. I tested 10
sets with the full equations, because the shortcut of section 6 does not hold there.

- **The uncatalysed synthesis fills the box by itself.** It is reversible with an equilibrium constant of 1 for each of
  40 letters, so 65% to 96% of the material becomes letters, and catalysis makes typically 39% of the new ones. The
  first question of section 2 says little here.
- **Switched off, 8 of 10 sets hold by themselves,** up to a flow of 0.002 to 0.009. They grow more than 100 times more
  slowly than the families above, because ligation is slow.
- **5 of these 8 hold only in a window:** at a flow of 0.0001 they collapse. With too little fresh food they destroy
  themselves, which fits your "under inflow of energy".

`4005000000` has no catalysed synthesis at all. It is not a soup: it makes sugars, and letters come only from the
uncatalysed reaction.

## 4. Is the hypothesis right?

Two independent searches, one of them told to find the strongest case *against* it, came to the same overall answer. I
then checked the decisive quotes in the original texts.

| claim | verdict | why |
|---|---|---|
| First a soup without a tape | **Plausible, contested** | Such sets exist in the lab. But "we cannot confirm previous claims that autocatalytic sets of organic polymer molecules could undergo evolution in any interesting sense by themselves"; it takes many independent cores and compartments [4]. I found no experiment in which a soup without a tape evolves beyond first signs. |
| Three parts: tape, copier, replicator | **Right for life today; as the beginning, unproven** | The closest published split is gene, replicase, translatase [5, 6]. By one argument it is needed for *accurate* self-reproduction, but "natural selection, to get started, does not require accurate self-reproducers" [7]. In one model, tape and catalyst split off from a single kind of molecule that was both [8]. |
| Something must copy the copier | **Half right** | A copier's *sequence* can be copied by another copy of the same copier. "A single polymerase cannot copy itself – it needs other polymerases …" [9]. The third part is needed only once machines are *built* from the tape instead of being copies of it. |
| The first copier was a better catalyst | **Plausible, open** | The smallest RNA copier, 45 letters found in random pools, copies at 94.1% accuracy per letter, with yields of about 0.2% in 72 days [10]. Accuracy is the problem, as section 5 of `003` found. |
| The first tape worked by its shape, reading came later | **Well supported, with serious dissent** | Dissent: coding arose together with the first proteins, "eliminating the epistemological utility of a prior RNA world" [6]. |
| The first tape helped the replicator | **The weakest claim** | "Evolution having no foresight, protein synthesis could not be the selective advantage that fuelled the initial evolution of the translation system" [11]. A 2026 proposal turns it round: the early ribosome helped the *copier*, "supplying peptides that enhanced replication" [12, not peer reviewed]. |
| All three grew step by step and helped each other | **Plausible, but only with compartments** | "In a well-mixed system, parasites increase in frequency until the polymerases are eliminated" [9]. For a system of gene, replicase and translatase, structure in space was found "essential for evolutionary stability" [5]. |

**The mainstream view** differs in one main point: first RNA that copies RNA, and only later a machine that builds
proteins. The other strong rivals are RNA and peptides together from the start, and metabolism first. That this is the
balance of the field is a judgement from reviews; I found no survey.

**What I would change:**

1. **Keep the three parts,** but let tape and copier start as one kind of molecule. You already agreed to this (one
   material, the copier is its own tape).
2. **Change "the first tape helped the replicator" to "the first tape helped the soup or the copier; the replicator came
   later and first had another use".** The model of `003` already behaves this way: there the replicator's parts cannot
   come before the useful ones.
3. **Say "not translated" instead of "nothing is read".** My wording in `003` was wrong: copying a tape is reading it
   letter by letter. Only reading in *words* comes later.
4. **Make compartments part of the model.** `003` only assumed them. This is the largest gap.

## 5. What it changes, and three decisions

**For the model of `003`.** Its starting point holds: the soup exists and has a growth rate of its own. One sentence in
its section 6 goes too far, that the soup "cannot die out". It can: when it is diluted faster than it starts, or when it
loses a letter it needs.

**For step 2, the first tape in the soup.** This test gives the yardstick. Add one chain that gets copied, and see by
how much the largest flow rises. That rise is s1, the value of a first tape, in CLM's own terms. The flow at which
copying is too weak to pay gives the preference b.

Decisions:

1. **Which k0 goes into the model: with the uncatalysed synthesis on, or off?** *I recommend on* ("stays up to"). It is
   what CLM has, and it can be found reliably. "By itself" remains the strict check.
2. **Which sets for step 2?** *I recommend 1000016002 and 1000018001.* They are the ones you ran, one set takes seconds,
   and the shortcut stays exact as long as the new chain does not take part in ligation. The activated family can
   follow.
3. **Compartments in step 3: modelled or assumed?** *I recommend modelled,* in the simplest form: a compartment grows at
   its own rate, splits, and its parts are shared out at random.

## 6. How it was checked, and what it does not show

**The sets are CLM's own.** They come from the generator in the built assemblies. My reading of them agrees with CLM's
own derivative at a random point to 12 digits, in 42 sets from all 14 families.

**The shortcut.** Where all ligations have the same rates and peptides are only catalysts, a chain at a steady state is
a product of its letters. So 65,642 substances reduce exactly to 40 letters, food and waste.

**Against the full equations,** with every substance and nothing reduced:

- 9 sets hold 3% below k0 and are washed out 3% above it, with the same amounts to 10 digits.
- The start from food alone agrees in 8 of the 9. In the ninth the soup also takes over, but ends in another of its
  states.
- All 6 collapses I repeated happen there as well.

**What it does not show:**

- **The rates are CLM's chosen numbers,** not measured chemistry. k0 is in CLM's units of time.
- **"Holds by itself" is a lower limit.** It is a search over many starts. In one of the 3 sets that fall apart, an
  earlier search had met a rare state that holds up to 0.58. The final search did not find it again.
- **Catalysts have exactly three letters here** (m = 3). The limit of 3 catalysts per amino acid belongs to that length.
- **Only 10 activated sets,** with one kind of start each.
- **No selection and no compartments.** The test says what a soup can do, not what would win.

## 7. Sources

Quotes were checked in the original text or abstract. *Abstract* means that I read only that. The two full reports, with
about 100 sources, are in `specs/0047/.artifacts/03/research` (`facts.md`, `against.md`).

1. Kauffman (1986) J. Theor. Biol. 119:1. Second-hand, through [2].
2. Hordijk, Steel (2004) J. Theor. Biol. 227:451. *abstract*
3. Iván, Szilágyi, Szathmáry (2026) PNAS, doi:10.1073/pnas.2621400123. *abstract*
4. Vasas et al. (2012) Biology Direct 7:1.
5. Füchslin, McCaskill (2001) PNAS 98:9185. *abstract*
6. Carter, Wills (2018) Mol. Biol. Evol. 35:269. *abstract*
7. Marletto (2015) J. R. Soc. Interface 12:20141226.
8. Takeuchi, Hogeweg, Kaneko (2017) Nature Communications 8:250. *abstract*
9. Higgs (2026) Life, doi:10.3390/life16101633.
10. Gianni et al. (2026) Science 391:1022.
11. Wolf, Koonin (2007) Biology Direct 2:14.
12. Krupovic, Koonin (2026) arXiv:2602.23268, preprint. *abstract*
