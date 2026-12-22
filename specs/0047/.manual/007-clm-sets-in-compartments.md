# CLM sets in compartments

Spec 0047, round 5. You agreed to the three recommendations of `006` and asked to put the CLM sets into compartments
next. Earlier rounds are unchanged. The tools are in `tools/05`.

Words used throughout:

- A **set** is one CLM reaction set from your generator. A **letter** is an amino acid of one hand, so there are 40.
- A **state** is a mixture into which a set settles and to which it returns after a small push. A set with two states
  can hold 1 bit, with four states 2 bits.
- **Organic share** is the part of the material that is letters, alone or in chains. The rest is food and waste.
- The **size** N of a compartment is the number of molecules in it right after it was formed or split. Food and waste
  count too, and a chain counts as its letters.
- The **soup** is the open water around the compartments. Its **flow** is the share that is replaced by fresh food per
  unit of time. One **turnover** is the time in which it is replaced once.

## 1. In short

1. **Yes, the 1 to 2 bits are passed on and selected, without any tape.** This answers decision 3(a) of `006`. It holds
   for the 45 of 200 sets that have several states; in 35 of them the states grow at different speeds.
2. **The compartment must be large enough.** Half of these 45 sets keep at least half of their bits over ten splittings
   with about 12,000 molecules, nine of ten with about 94,000. With 300 molecules hardly any does.
3. **The memory is the number of each letter, not the order in the chains.** If all chains are broken, the state comes
   back. At any moment such a compartment has only one or two catalysts.
4. **Selection works.** With competition the fastest state goes from half to 82% of the compartments (93% in the largest
   ones), without it stays near half, and with the advantage reversed it falls to 20%.
5. **Compartments start soups that cannot start alone,** in 69% of 91 cases with 10% of the volume. This needs your rule
   that their content goes back into the soup. If it is lost, it is 1%.
6. **All in one run it works in 61% of the runs,** from a poor soup in which catalysis does almost nothing yet. Some
   compartments find the fastest state, and their burst content starts the soup, because this state can also live
   outside. Without competition between the compartments it is 38%.
7. **Splitting matters.** If compartments only burst and form anew, it is 25%, because better states that are still rare
   get lost in the mixture.
8. **It can break the symmetry:** about half of the soups that started this way ended one-handed, although they began
   with equal hands.
9. **This evolution ends after one step.** The states are there from the beginning and are only sorted. Nothing collects
   new bits. That is the job that is left for a tape.

Three decisions for you are in section 11.

## 2. The model

I took the 200 sets of `004` (`1000016002` and `1000018001`, 100 seeds each) with all their reactions and rates, the
slow uncatalysed synthesis included. Every molecule is counted one by one: 40 letters, 1,600 pairs and 64,000 chains of
three. Nothing is copied from a chain.

- **Wall.** Food and waste pass in both directions, at rate P = 1. Letters and chains stay in, except where I say
  "leak".
- **Growth** follows from the wall. Food comes in, is turned into letters, and these cannot leave. So with pure food
  outside, a compartment grows at rate P × (its organic share).
- **Splitting.** At twice the starting size it splits, and chance sends every molecule to one of the halves.
- **Bursting.** The number of compartments is fixed. When one splits, another one, chosen by chance, bursts. Its content
  goes back into the soup, as you asked, or is lost, as if it sank.
- **Forming.** Instead of splitting, a compartment can burst at twice its size, and a new one encloses some of the soup
  as it is.

**What this puts in, so that nobody takes it for a result:**

- *Richer means faster.* This follows from the wall rule. So if a state is passed on, it is no surprise that the richest
  one wins. The open questions are whether states are passed on, and whether chance spoils it.
- *A compartment grows only as long as it is richer than the soup around it.* In a rich soup it nearly stands still.
- There is always enough wall material, and every compartment splits into two halves of about the same size.

## 3. What there is to inherit

| a growing compartment of the set has | sets of 200 |
|---|---|
| one state | 154 |
| two states | 28 |
| three to five states | 17 |
| did not settle | 1 |

1. **45 sets can hold 1 to 2.3 bits.** In 10 of them the states are only the left-handed and the right-handed version,
   which grow equally fast. In the other 35 the states grow at different speeds. The fastest is typically 1.27 times, at
   most 1.6 times, as fast as the slowest.
2. **The fast state is usually a small team.** It typically uses 19 of the 40 letters, in eight sets only 6 to 8. The
   slow state mostly uses all 40. In a small team the food goes only into letters that help to make each other.
3. **Chance rarely finds the fast state.** Of random starts typically 7% end in it.
4. No state is "dead": the poorest one still has 42% organic share.
5. **The wall decides how much there is to select.** With a wall three times faster only 32 sets have several states,
   but where their speeds differ, the fast one is typically 2.2 times as fast. With a wall three times slower it is 52
   sets, and 1.1 times.

## 4. Is the state passed on?

**Yes, if the compartment is large enough.** The compartments sit in pure food. I followed each through 20 splittings
and kept one half every time:

| size N | share of the bits left after 1 | 3 | 10 | 20 splittings | sets that keep half of their bits for 10 splittings |
|---|---|---|---|---|---|
| 300 | 0.86 | 0.45 | 0.09 | 0.06 | 2 of 45 |
| 1,000 | 0.88 | 0.56 | 0.23 | 0.17 | 9 |
| 3,000 | 0.88 | 0.62 | 0.33 | 0.25 | 14 |
| 10,000 | 0.92 | 0.76 | 0.47 | 0.36 | 20 |
| 30,000 | 0.97 | 0.88 | 0.66 | 0.53 | 33 |
| 100,000 | 0.99 | 0.96 | 0.85 | 0.78 | 41 |
| 300,000 | 0.99 | 0.99 | 0.94 | 0.89 | 44 |

1. **Half of the sets need fewer than 12,000 molecules, nine of ten fewer than 94,000.** At 0.01 mol per litre these are
   balls 0.16 and 0.31 micrometres across, at 0.001 mol per litre 0.34 and 0.67. Compartments of fatty acids are 0.1 to
   tens of micrometres across, so this is no obstacle.
2. **The memory is the number of each letter, not the order in the chains.** I broke every chain in compartments of
   100,000 molecules, all catalysts included. Three splittings later 98% were in their old state, as many as without
   breaking. When I put in the chains of another state instead, only 7% were, because the chains hold three quarters of
   the letters. With 30,000 molecules it is the same (95%, 95% and 11%).
3. **So rare catalysts need not be present all the time.** At the size that a set needs, a compartment contains only 1.4
   catalysts of synthesis at any moment (median, in the state with the fewest). They fall apart and form again by chance
   from the same letters. In a published model with three substances the active state held 10 to 20 catalyst molecules
   [1].
4. **A slow wall helps the memory, a fast one harms it.** With 30,000 molecules 43 of 52 sets keep half of their bits
   for 10 splittings if the wall is three times slower, 33 of 45 with the normal wall, and 18 of 32 if it is three times
   faster.

Point 2 belongs to these sets. In them all chains form at the same rate, whatever their letters are. If some chains
formed more easily than others, their order could matter too.

You wrote that a compartment keeps rare catalysts together. Here it keeps together the *letters* from which the rare
catalysts keep forming.

## 5. Does selection work?

**Yes.** I took the 35 sets whose states grow at different speeds and let 60 compartments compete (40 of the largest
size). In this section there is no soup yet: the compartments sit in pure food, and what bursts is lost. In the control
nothing competes: one half of every split is thrown away, so the shares change only when compartments change their
state. Share of the compartments in the fastest state, mean over the 35 sets, after 30 splittings per compartment:

| start | size N | at the start | no competition | **competition** | sets with more than 90% in the fastest state |
|---|---|---|---|---|---|
| all states equally often | 3,000 | 0.52 | 0.39 | **0.68** | 16 of 35 |
| | 10,000 | 0.52 | 0.48 | **0.74** | 16 |
| | 30,000 | 0.52 | 0.52 | **0.82** | 22 |
| | 100,000 | 0.52 | 0.56 | **0.93** | 26 |
| 10% in the fastest state | 30,000 | 0.10 | | **0.77** | 20 |
| **pure food inside** | 30,000 | 0.11 | 0.34 | **0.65** | 19 |
| advantage reversed | 30,000 | 0.52 | 0.52 | **0.20** | 1 |

(A state and its mirror image count as one.)

1. **The last row is the test that matters.** There I favour the poorer ones: of two random compartments the one with
   *more* organic content bursts. The share of the fastest state then falls from 0.52 to 0.20. So the shares follow
   selection, and not only the inner dynamics. A paper of 2012 did not find this in networks with inhibition, although
   they had several states [2]. Why my sets differ from theirs I do not know.
2. **From pure food, chance does part of the work and selection the rest.** The mean growth rises from 79% of what the
   best state can do to 87% without competition, and to 95% with it.
3. **Selection can spread one-handedness.** In 11 sets the fast state prefers one hand, amino acid by amino acid, and
   the slow one has equal hands. Single compartments choose a hand by chance. From pure food 46% of them reach the
   one-handed fast state without competition, and 82% with it. In 5 of the 11 sets one and the same hand then has more
   than 90% of the pond. Left and right grow equally fast, so this is chance, and in a large pond both would live side
   by side.
4. **It also works the other way.** In 4 other sets the fast state has equal hands and the slow one is one-handed. There
   selection works against one hand.
5. **After that, selection has nothing left to choose from.** The gain is at most 1.6 times faster growth.

## 6. What if compartments burst into the soup and form anew?

Now there is a soup, and everything that bursts goes back into it. It flows so fast here that it cannot hold a state by
itself. The soup alone would forget it; only the compartments keep it going. Share of the compartments in the fastest
state after 15 life cycles, 30 compartments of 30,000 molecules, mean over the 35 sets:

| start | all split | half split, half burst | all burst and form anew |
|---|---|---|---|
| all in the fastest state | 0.93 | 0.94 | 0.96 |
| half of them | 0.89 | 0.67 | 0.61 |
| **20% of them** | **0.79** | 0.50 | **0.43** |
| none (all in the slowest) | 0.36 | 0.32 | 0.32 |
| *start 20%: the fastest state has nearly vanished (below 10%)* | *6% of the sets* | *40%* | *57%* |
| *start 20%: both kinds are still there (the fastest has 10% to 90%)* | *37% of the sets* | *20%* | *3%* |

(In the first column the place for each new half is made by bursting another compartment, chosen by chance.)

1. **Selection also works with the soup around,** if compartments split: 20% become 79%.
2. **The pond as a whole remembers, even if nothing splits.** A pond that starts in the fastest state stays there in 34
   of the 35 sets, one that starts in the slowest in 24.
3. **But without splitting the differences between compartments are lost.** All new compartments start from the same
   mixture, so one state wins everywhere. Then a better state that is still rare mostly disappears.

## 7. Can compartments start the soup?

**Yes, if they split and their content goes back, as you said.** `004` found sets that stay at a flow at which they
cannot start. I took all cases in which the set has a rich state that the soup alone does not reach: 91 cases from 40
sets, at 1.25, 1.6 and 2.5 times the flow at which the soup still starts alone. The soup begins poor, and the
compartments are filled with this poor soup. After 60 turnovers I took them away and checked whether the soup stayed
rich for another 30. Share of the cases in which it did:

| compartments of 3,000 molecules | 3% of the volume | 10% | 30% |
|---|---|---|---|
| **they split, what bursts goes back into the soup** | **38%** | **69%** | **89%** |
| they only burst at twice their size, new ones form from the soup | 8% | 16% | 33% |
| they split, what bursts is lost | | 1% | |
| they split, what bursts is lost, but free letters leak out at rate 0.3 | | 2% | |
| they split, what bursts goes back, and free letters leak | | 58% | |

(Without compartments only one more case started, by chance. It is left out.)

1. **It takes both: compartments that split, and content that goes back.** Either alone does little.
2. **Why it works:** in a compartment nothing is washed out. So the slow uncatalysed synthesis fills it until catalysis
   takes over, even where the flowing soup stays poor. Then it multiplies and delivers rich content.
3. **Size:** 3,000 and 10,000 molecules do equally well (69% and 68%), 1,000 clearly worse (46%).
4. **Wall:** with a wall three times slower 38% start, with one three times faster 63%.
5. **The soup was small, only a million molecules.** I repeated ten of the cases, 6 times with one million and 2 times
   with ten million. The share that starts is the same, 65%. Five of the ten cases start every time, one never, and four
   sometimes.
6. **A correction to `006`.** There, in a model with one substance, a slow leak was better than bursting. Here it is
   not: 2% against 69%. In these sets only free letters leak, not the chains. I tested one leak rate only.

## 8. All in one run

Sections 4 to 7 test one thing at a time, and with different compartments. So I put everything into one run. I took the
21 sets that have states of different speed *and* a flow at which the soup cannot start alone (in 20 of them 1.25 times
the flow at which it still starts, in one 1.6 times). The soup begins poor. 30 compartments of 30,000 molecules form
from it and have 30% of the volume. They grow, split and burst into the soup, up to 30 splittings per compartment or 200
units of time. Then I took them away. In the control nothing competes: one half of every split bursts at once, so the
soup gets the same kind of content, but no compartment can replace another.

| | all split | all split, no competition | all burst and form anew |
|---|---|---|---|
| runs (21 sets) | 105 | 63 | 63 |
| **the soup started and stayed rich** | **61%** | 38% | 25% |
| sets in which it always / sometimes / never started | 9 / 10 / 2 | 8 / 0 / 13 | 5 / 1 / 15 |

1. **Yes, it works in one run, but not every time.** Chance has a large part: in 10 of the 21 sets the soup started in
   some runs and not in others.
2. **Selection does part of the work.** With competition the soup started more often in 11 sets and less often in none.
   The gain is 23 points, with a 95% range of 11 to 36 points.
3. **What decides is whether some compartments find the fastest state early.** If any were in it after three life
   cycles, the soup started in 57 of 59 runs. If none was, in 7 of 46.
4. **The reason:** a state that can grow fast can also stand a fast flow, because growth dilutes a compartment in the
   same way as the flow dilutes the soup. At the flow of these runs the fastest state keeps itself in the open soup in
   all 21 sets, the slowest in only 1. (That *some* state can live there follows from the choice of the sets. That it is
   the fastest does not.) In 59 of the 64 runs that started, the soup ended in the fastest state.
5. **Of the 64 soups that started, 34 ended one-handed,** although they began with equal hands. Chance chose the hand.
   In 20 of them nearly all compartments had the same hand too, in the other 14 both hands were still there.
6. **A rich soup slows the compartments down.** When the soup is nearly as rich as they are, they hardly grow any more.
   In the richest pond they split only 6 to 7 times in 200 units of time, in the poorest ones 30 times in about 75. This
   is the point that Higgs and others make (section 10).

I cannot say whether the compartments or the soup changed first, because I looked only after 1, 3, 10, 20 and 30 life
cycles. At the first look at which the soup was half rich, typically 82% of the compartments were in the fastest state.

## 9. The measure of `006`, applied

- **No single substance has a score as tape, copier or replicator,** in or out of a compartment. Nothing is copied.
- **What is passed on is the separate number of `006`:** the memory of the soup as a whole, here of the content of one
  compartment. The test *wait* gives it directly: it is the table in section 4.
- **One can also treat the whole compartment as the "substance".** Then it makes another one of its own kind, and the
  variant decides what comes out. This is the Soai case of `006`, section 5.3, with up to 2.3 bits instead of 1. But
  these bits cannot grow. That is the difference to a tape.

## 10. Has this been done before?

| question | published |
|---|---|
| a state is passed on when compartments split | yes, with 2 states and 2 or 3 kinds of molecules [1, 3], and for two networks that help each other a little [4] |
| the faster state wins | yes; in [1] its share ends at 0.94, and the slower one never dies out. They also call it "only one step of evolution" |
| selection fails although there are several states | yes, in networks with inhibition [2] |
| how many states | 1 to 6 in a model of fat droplets that take up and lose molecules but make none [5] |
| inheritance through a common soup | for copied RNA; there full mixing means that "compositional memory is erased" [6] |
| a start spreads from one place | on a surface, without walls: it "occurs in one local region and then spreads across the rest of the surface" [7] |
| **a network of tens of thousands of substances that passes on its state without a template** | **not found** |
| **compartments that start a soup that cannot start alone** | **not found** |

**There is a serious counter-argument.** Higgs and others say that leaks and bursting must *not* start the soup:
otherwise "there would no longer be any difference" between inside and outside [8]. They find that with catalysis that
needs two molecules to meet, a little catalyst outside does not start the soup [9]. My sets agree that a little is not
enough: at 3% of the volume most soups do not start. At 10% most do, and then the compartments do lose much of their
advantage: they grow slowly (section 8).

**The idea is not new, then.** [4] says that the first inheritance could have been "attractor-based, collective, and
chemical, rather than sequence-based". As far as I found, new here are the large network, the size that it needs, and
the way back into the soup.

**In the laboratory** nobody has shown it. The closest are vesicles that were selected for cloudiness over at least 10
generations. They did respond, but the effect was "immediate and short-lived" [10].

## 11. What it changes, and three decisions

- **The third step of your order works,** also in one run, though not every time: from a poor soup to compartments that
  pass on a state, are selected and start the soup, without a tape, a copier or a replicator.
- **Your rule "the content goes back into the soup" is essential,** not a detail. Without it the soup does not start.
- **It ends after one step.** Nothing collects new bits. This is the gap that a tape has to fill, and it must work in
  compartments of about 30,000 molecules.
- **In a rich soup everything slows down.** The compartments then grow only by what they hold more than the soup.
  Selection goes on, but it takes many times longer.

**Next is what you already agreed to:** the same sets and compartments, plus one chain that is copied letter by letter
with a preference that starts at zero. Three points are open:

1. **What is the copied chain good for?** (a) It works by its shape as one more catalyst for a letter of the set, with
   rates drawn the way CLM draws them. (b) It does nothing, which only tests whether copying can last. (c) It makes the
   wall let in food faster. *I recommend (a), with (b) as the control,* because it needs no new chemistry and gives the
   value of a first tape in CLM's own numbers.
2. **How large are the compartments?** (a) 30,000 molecules. (b) 100,000. (c) 3,000. *I recommend (a):* 33 of 45 sets
   keep at least half of their bits there, and the runs stay affordable.
3. **Catalysts that use up energy:** (a) as a side test in the next round, with the activated family `4005000005`, or
   (b) first, before the copied chain. *I recommend (a).* These sets grow more than 100 times more slowly (`004`), so
   only a few can be tested.

## 12. How it was checked, and what it does not show

**Checked:**

- **A separate AI agent wrote its own program** from the description, without seeing mine or my results. Inheritance in
  four sets at three sizes: in 33 comparisons of how many compartments kept their state, all differences are small
  enough to be chance. With 40 compartments each, only large differences would show.
- It also confirmed, with all 65,642 substances, that the 11 states of these four sets are steady and come back after a
  push. It took the states from my list, so the *search* for states was not repeated.
- **Starting a soup, two sets.** With compartments the first set started in 6 of 8 of my repeats and in 18 of 24 of the
  other program, the second one in 8 of 8 in both. Without compartments neither started in any of 16 repeats each.
- **Counting against smooth equations:** with a million molecules the amounts in an open soup agree within 2% to 7%, and
  the difference shrinks with size.
- **A review of the text against the data** found claims of mine that went too far. They are corrected here, and section
  8 was added because of it.
- **The combined run of section 8, six sets.** The other program started the soup in 4 of 12 runs, mine in 12 of 30.
  This agrees. It also showed that my first table, with one run per set, was not reliable. So I repeated every case 3 or
  5 times. It confirmed which states can live in the open soup in these sets.
- Sections 5 and 6 were not repeated independently.

**What it does not show:**

- **The walls are simple.** Wall material is free, and food passes at one fixed rate. In reality a larger ball takes up
  less food per volume, and the wall has to be made too.
- **Amino acids pass walls of the modern kind very slowly:** by my calculation from [11] it takes weeks to years to fill
  a small ball. Faster growth needs leakier walls or smaller food.
- **The rates are CLM's chosen numbers,** and so are the states that follow from them.
- **States can be missing.** I used 60 random starts per set, and the fast states are the rare ones. Starting from the
  states of `004` and of other walls, I found 5 sets with a state that I had missed. So at least 49 of the 200 sets have
  several states, not 45.
- **60 compartments are few.** In such a small number chance removes states that would stay in a real pond.
- **Catalysts that use up energy are still not tested.** This gap from `006` remains.

## 13. Sources

The full report with 53 sources is in `specs/0047/.artifacts/05/research/heredity.md`. *Abstract* means that only the
abstract was read.

1. Singh, Jain (2023) Life 13:2327.
2. Vasas et al. (2012) Biology Direct 7:1.
3. Matsubara et al. (2026) arXiv:2211.03155, version 2, preprint.
4. Iván, Szilágyi, Szathmáry (2026) PNAS, doi:10.1073/pnas.2621400123. *abstract*
5. Markovitch, Krasnogor (2018) PLoS ONE 13:e0192871.
6. Ledoux et al. (2026) PNAS, doi:10.1073/pnas.2537522123.
7. Wu, Higgs (2012) Biology Direct 7:42.
8. Higgs (2021) Life 11:966.
9. Sanders, Verbeem, Higgs (2025) Phys. Rev. E 111:014424. *abstract*
10. Sokolskyi, Baum (2026) Langmuir, doi:10.1021/acs.langmuir.6c00275.
11. Chakrabarti (1994) Amino Acids, doi:10.1007/bf00813743. *abstract*
