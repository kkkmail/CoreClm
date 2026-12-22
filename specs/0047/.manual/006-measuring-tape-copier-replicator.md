# How to measure a tape, a copier and a replicator

Spec 0047, round 4, the answer to `005-comments.txt`. Rounds 1 to 3 are unchanged. The tools are in `tools/04`.

Words used throughout:

- A **helper** must be there for a reaction and comes out of it unchanged. **Variants** are substances that can be
  swapped for each other, such as the two hands of a molecule or all chains of one length.
- A **letter** is one building block of a chain: one of the 4 RNA letters, or in CLM an amino acid of one hand (40
  letters).
- One **bit** is one yes/no choice. A letter out of four holds 2 bits.
- **Flow** is the share of everything that is replaced by fresh food per unit of time (`004`). A **lifetime** is the
  time after which a molecule is typically gone.
- A **machine** is a substance that helps to make something without deciding what is made, or that works alone.
- **Replicator** keeps your meaning, the part that builds the copier and itself. In most papers the word means the thing
  that is copied, which is our tape.

## 1. In short

1. **Chance alone supplies one needed chain of about 20 RNA letters, or 26 amino acids, in one pond** (13 to 27, or 16
   to 38, depending on my guesses about the pond). *All* variants of a length can be tried only up to 19 RNA letters or
   7 amino acids. What needs longer chains must be collected step by step.
2. **More organic content first:** with the catalysts of a typical CLM set more than 80% of the material stays organic
   up to a flow of 0.3, where the uncatalysed synthesis alone gives 12%. In the laboratory I found no organic content
   that grows by itself from simple gases.
3. **Compartments form by themselves. In a model with one substance they also help to start a soup that cannot start
   alone,** if the wall keeps the product in, something comes back into the soup, and they fill 10% of the volume or
   more. Bursting does it, a slow leak does it better.
4. **The measure:** swap a substance for a variant and see whether the product follows. Who decides what is made is the
   *tape*. Who helps without deciding is the *copier* if a copy is made, and the *replicator* if a machine is made. Each
   score is two numbers: how often, and how many bits.
5. **The scale starts at zero and has no jump.** A self-maker with one variant has all three roles and 0 bits. The Soai
   reaction has 1 bit. Between an ordinary catalyst and a copier there is no step.
6. **CLM has no tape yet, in numbers.** In most sets, what a catalyst "says" is forgotten after three generations. Only
   the soup as a whole remembers 1 to 2 bits, in 50 of 200 sets.
7. **Specialists do appear by themselves,** in a simulation that starts from three scores near zero. First the tape
   separates from the machine, if the two jobs conflict. Then, more rarely and late, the machine splits into a copier
   and a replicator. Compartments must not be too small and, unless the conflict is very strong, not too large.
8. **Is it published?** The parts are. I did not find three scores for every substance, a replicator score for a single
   molecule, or three roles that grow out of one weak molecule.
9. **Two points where I disagree with your comment** (section 4.2): O₂ was probably not among the first wastes. And a
   compartment carries entropy away only if it leaves, or if its wall lets the waste out and keeps the catalyst in.

Three decisions for you are in section 8.

## 2. How long a chain can chance supply?

Only counting. A given chain of n letters is made `N = U · C · (1 − p)² · pⁿ⁻¹ / Aⁿ` times, with U building blocks in
the place, C cycles in which all chains are made anew, p the chance that a chain gets one more letter, and A kinds of
letters. The table gives the longest n with N of at least 3. Then the chain turns up with 95% certainty.

| place | RNA, ideal | RNA, real mixture | early amino acids | *all* chains: RNA, real mixture | *all* chains: amino acids |
|---|---|---|---|---|---|
| one pond of 3 m³, 10,000 yearly cycles, very thin soup | 18 | 13 | 16 | 12 | 5 |
| **one pond, a million yearly cycles** | **31** | **20** | **26** | **19** | **7** |
| one pond, 100 million daily cycles, rich soup | 47 | 27 | 38 | 26 | 8 |
| all ponds of the early Earth, 100 million yearly cycles | 42 | 27 | 36 | 26 | 9 |
| all ponds, 50 billion daily cycles, rich soup | 64 | 36 | 51 | 35 | 10 |
| the open ocean, 200,000 cycles of 500 years | 6 | 6 | 6 | 6 | 4 |

- *Ideal*, A = 4: one hand, and only bonds of the kind that a normal RNA chain has. *Real mixture*, A = 12: both hands,
  and 67% of the bonds of the right kind. On clay 61% to 74% were right with the better of two methods, but in one case
  only 20% [1]; that would shorten the 20 letters to about 15.
- Very thin, normal and rich soup: 5 × 10⁻⁸, 10⁻⁴ and 10⁻² mol per litre, with p = 0.2, 0.5 and 0.9. Ocean: 10⁻⁷ for
  both. All ponds hold 3.3 × 10¹¹ litres, the ocean 1.2 × 10²¹. These inputs are my guesses.
- The amino acid column, A = 5.8, has both hands and holds for a chain with the typical mix of the soup, in which half
  is glycine.

What follows:

- **My estimate is the second row: 20 RNA letters or 26 amino acids.** I do not trust the last two pond rows, because
  they need a good soup in all ponds for 100 million years. This replaces the "30 to 50 parts" of `003`, where I had
  left out the wrong bonds and assumed more tries.
- **Your rule, trying *all* chains of a length,** is the last two columns. For RNA it costs one letter. For amino acids
  it leaves only 7, because some of them are very rare and the rarest chains decide.
- **Time is a weak lever.** In the fourth row a thousand times more tries adds 2 letters. One hand adds 8, and the right
  bonds add 7 more. The 8 are a direct link to CLM: breaking the symmetry brings longer chains within reach of chance.
- **If 1000 copies must be in the same pond at the same moment,** a real mixture gives only 9 to 18 letters, however
  long one waits.
- **The laboratory is stricter still.** Chains of 40 to 50 letters of one kind were reported on clay [1], but a later
  paper says that this could not be repeated and accepts only about 10 [2]. The same paper counts in another way and
  also finds about 20 letters for one planet.

**One correction to your rule.** "Cannot be tried exhaustively, so it cannot be counted on" is right for *one needed
chain*. It is too strict for *a job* that many chains can do. What counts is the share of chains that work, best given
in bits: a job that one chain in 2^I can do needs I bits of luck.

| job | share that works | bits |
|---|---|---|
| weak RNA catalyst: 21 free letters inside a chain of 71, nearly all 4.4 × 10¹² tried [3] | 1 in 44 million | 25 |
| program that copies itself, 8 instructions, all 209 billion tried [4] | 914 of them | 28 |
| fold of the 45-letter RNA copier; versions of 40 and 35 letters work more weakly [5] | 1 in 10¹⁶, estimated, this fold only | 53 |

- The pond of the second row makes 2⁴⁴ chains of 21 letters with one hand and the right bonds. So luck can pay for a job
  of 25 bits.
- All ponds of the fourth row make 2¹⁵ such chains of 45 letters. So the 45-letter RNA copier does not come by luck
  there, and only the most generous row, with 2⁶³, would reach it. The copier's job may be easier than this one fold,
  about 42 bits by my estimate from the same paper, but that does not change the result. In a one-handed soup with the
  right bonds the fourth row is enough: 2⁸⁵ chains.
- Ten times better costs about 10 bits more, give or take 5 [6]. So chance gives poor helpers, hardly ever good ones.

One RNA letter that must be right costs 2 bits, so 20 and 27 letters are 40 and 54 bits. **An RNA job that needs more
than about 40 bits, 54 at the outside, must have been collected step by step, and only something that is copied can
collect.** That is the job of the tape.

## 3. The first step: more organic content

You are right that the old experiments show organics forming from simple gases: 1.2% to 4.7% of the carbon of methane
ends up in amino acids, and about 2% from CO₂ with enough hydrogen [7]. What they do *not* show is organic content that
grows **by itself**. The best-known self-amplifying case, the formose reaction, starts from formaldehyde, which is
already organic, and ends mostly in acids and alcohols [8]. And in metabolism without enzymes no network that amplifies
itself had been found by 2020 [9].

In a steady state the content is simply (made per year) × (lifetime). A plain catalyst raises it by the factor by which
it speeds up the making. A set that makes itself jumps to a level that only the food limits.

**In CLM this step is there.** Median over the 200 sets of round 3, starting from food alone, share of the material that
is organic:

| flow | 0.001 | 0.01 | 0.03 | 0.1 | 0.3 | 1 |
|---|---|---|---|---|---|---|
| uncatalysed synthesis only | 0.97 | 0.80 | 0.57 | 0.29 | 0.12 | 0.04 |
| with the catalysts of the set | 0.97 | 0.95 | 0.94 | 0.92 | 0.83 | 0.05 |

The first row is an input: it follows from the rate 0.001 of the uncatalysed synthesis. The second follows from the
catalysts that CLM was given. Their speeds are chosen numbers, not measured chemistry. In a slow flow there is nothing
to gain, and in a fast one most sets do not start.

## 4. Compartments, and the ways out for entropy

### 4.1 What is known

- **They do form by themselves,** and fatty acids are enough, small molecules with 8 to 18 carbon atoms. They need 0.1
  to more than 150 thousandths of a mole per litre, the shorter the more [10, 11]. But the water must be right: not too
  acid or alkaline, and with little magnesium, which RNA catalysts need.
- **They also formed from an extract of the Murchison meteorite,** when it was dried and wetted again [12].
- **Bursting and returning the content has been shown.** Compartments of fatty acids that were heated once released
  96.8% of their content. On cooling, new ones closed around what was there, with about 3% of it inside again [13].
- **Some leak, some do not.** Droplets without a skin exchange short RNA within seconds to minutes. A skin of fatty
  acids held it for as long as it was watched, 10 minutes [14].

### 4.2 The ways out, and O₂

I agree with gas and sediment, with two changes.

1. **Heat is missing in your list.** Most of the energy that drives the soup ends as heat.
2. **I found nobody who calls a compartment itself a way out, and as book-keeping it holds only in part.** What bursts
   in place has carried nothing away. A compartment disposes of entropy when it *leaves* (it sinks or is washed out,
   like sediment), or when its wall *sorts*: heat, gas and small waste pass, the catalyst stays.

For the model this means four exits with their own rates (heat, gas, sediment, outflow). A compartment gets a leak rate
for each substance, a chance to burst with the content going back, and a chance to sink with everything in it.

**On O₂, the evidence is against it as one of the first wastes.** The strongest point is the common ancestor of all
life, about 4.2 billion years ago: its genes point to a life without O₂ that made acetate as waste [15]. The rocks are
read as putting the first O₂-making bacteria at 3.7 to 2.4 billion years ago [16]. And it was not animals that balanced
it. At first volcanic gases and dissolved iron consumed it [17]. Today breathing and decay use up 99.9% of the new O₂,
and how much stays in the air is set by the burial of organic matter and the weathering of rocks [18]. What stands is
that O₂ became the waste with the largest effect on the planet.

### 4.3 Do compartments help a soup that cannot start?

`004` found that many CLM sets need a push to start. I took a simple soup with such a threshold: three molecules of X
must meet to make another X, as in a CLM catalyst of three letters. The open soup stays poor for ever, although a state
with more than 90% of X exists. Then I put 1% of it into compartments of N molecules. They form from the soup as it is,
live for a while, and burst back into it. This can be solved exactly.

| share of X inside, for N molecules per compartment | N = 10 | 30 | 100 | 300 | 2000 |
|---|---|---|---|---|---|
| 1% of the open soup is X: the wall only encloses | 0.04 | 0.08 | 0.01 | 0.01 | 0.01 |
| the wall also keeps X, which is then lost 3.3 times more slowly | 0.64 | 0.90 | 0.94 | 0.94 | 0.94 |
| the same with weaker catalysis | 0.49 | 0.73 | 0.59 | 0.11 | 0.03 |
| 3% of the open soup is X: the wall only encloses | 0.41 | 0.77 | 0.37 | 0.03 | 0.03 |

(A compartment lives 1000 lifetimes of X here. Catalysis is 50 times as fast as the loss of X, in the third row 20
times.)

- **The wall must keep the product while food gets in.** This is your "stay in a confined environment", and the sorting
  of section 4.2. Enclosing alone helps only small compartments, and only if the soup is not far from starting by
  itself.
- **Small can be better than large** when the start needs luck. With 20 to 100 molecules a lucky excess reaches the
  threshold, with thousands it never does. With 10, three rarely meet.
- **To become rich inside, they must live long:** at 10 lifetimes most of the gain is gone.

**Can compartments start the whole soup?** Yes, as incubators, if something comes back into the soup. The table shows
how much uncatalysed synthesis the open soup then needs, compared with no compartments at all. Each number is the best
of several sizes and lifetimes.

| share of the volume in compartments | 1% | 10% | 30% |
|---|---|---|---|
| the wall only encloses, the content goes back | 0.99 | 0.94 | 0.84 |
| the wall keeps X, the content goes back | 0.95 | 0.65 | 0.41 |
| the wall keeps X, the compartment sinks with its content | 1.00 | 1.00 | 1.00 |
| it sinks, but what leaks through the wall reaches the soup | 0.95 | 0.47 | 0.05 |

So the content of your destroyed compartments helps to start the soup. But there is a conflict: a compartment must live
long to become rich, and burst often, about once per lifetime of X, to feed the soup. A wall that leaks slowly has no
such conflict and helps more.

## 5. The measure

### 5.1 Four tests

Put a substance X into the soup as it is and ask:

| test | what one does | what it gives |
|---|---|---|
| **add** | put in a little X | how many extra molecules are made with its help in its lifetime |
| **swap** | put in another variant of X instead | does something *else* get made? In bits. 0 means X only gives speed |
| **wait** | follow copies of copies | how many of these bits are left after 10 copies |
| **leave out** | remove X and let the soup settle | what is lost |

A chemist can do the same four in a tube, and a program can do them on any list of reactions.

### 5.2 The three roles

In every reaction that makes a molecule, the helper with the most say over *what* is made is the **tape side**. The
others are the **machine side**. A helper that works alone is both.

| what is made | the tape side gets | the machine side gets |
|---|---|---|
| another one of the tape side's own kind | **tape score T** | **copier score C** |
| a machine | a separate count, **read** | **replicator score R** |
| anything else | nothing | nothing: a plain catalyst |

**Each score is two numbers: how often per lifetime, and how many bits each time.**

```
how often  = (molecules made with the help of one X per unit of time) × (lifetime of X)
bits of w  = Σ P(y|w) · log2( P(y|w) / mean of P(y|any variant) )      sum over the products y
```

P(y|w) is the share of y among the molecules made with w. The bits are 0 if the products do not depend on the variant w.
For a chain of m letters of A kinds with error ε per letter, bits = m · [log2 A + (1−ε)·log2(1−ε) + ε·log2(ε/(A−1))].

**Step by step:**

1. Write each reaction as *used up*, *helpers*, *products*. Put reactions of the same process into one group: the same
   kinds of helpers, any variants. The two strands of a tape count as one kind.
2. For each helper place in a group, give all substances the same amount, swap the variants in this place, compute the
   bits, and average them over the variants. The place with the most bits is the tape side. If two are equal, it is the
   one whose own kind is made.
3. All other places are the machine side. A **machine** is a substance that stands on the machine side of at least one
   reaction.
4. Bits of a tape: the same formula with the real amounts of its *partners*. The variants of the tape itself all have
   the same weight, however common or fast they are. Variants that make nothing here are left out. For the test *wait*,
   P(y|w) is the chance that y is the tenth copy in a line that started from w.
5. Bits of a copier or replicator: what the tapes say *through this one machine*. A copier that accepts only one tape
   therefore gets 0 bits.
6. If a substance does the same job in several reactions, add up how often, and average the bits with how often as the
   weight.
7. A product that is of the tape side's own kind and also a machine counts in both rows.

**Complexity,** the other dimension you asked about, is a third number: **needed bits**, how rare chains are that do the
job at least as well (section 2). It is a published measure, called functional information [19].

**How much information is stored, and where?** In a tape: the bits it could hold, and how many are left after 10 copies.
In a copier or replicator: its needed bits. In the soup as a whole: log2 of the number of states it can settle in.

### 5.3 The simplest cases

All run at the same speed, 10 events per lifetime, so that only the structure differs. "10 × 4.1" means 10 times per
lifetime, 4.1 bits each.

| soup | substance | T | C | R | T left after 10 copies |
|---|---|---|---|---|---|
| uncatalysed reaction, food, energy carrier | any | – | – | – | |
| plain catalyst | the catalyst | – | – | – | |
| **autocatalyst with one variant** | itself | 10 × **0** | 10 × **0** | 10 × **0** | 0 |
| **Soai type, two hands, no errors** | one hand | 10 × **1** | 10 × **1** | 10 × **1** | 1 |
| the same, 5% wrong hand | one hand | 10 × 0.71 | 10 × 0.71 | 10 × 0.71 | 0.09 |
| chain of 3 letters that copies itself, 10% errors | itself | 10 × 4.1 | 10 × 4.1 | 10 × 4.1 | 0.33 |
| **the same chain with a separate copier** | chain | 10 × 4.1 | – | – | 0.33 |
| | copier | – | 10 × 4.1 | – | |
| the chain without its copier | chain | 0 | – | – | |
| copier without preference | copier | – | 10 × **0** | – | |
| copier that accepts only one of four tapes | copier | – | 2.5 × **0** | – | |
| **tape, copier, replicator** | tape | 10 × 3 | – | – | 3 |
| | copier | – | 10 × 3 | – | |
| | replicator | – | – | 2.5 × 3 | |

(The replicator reads eight tapes, but only two of them describe a machine. The rest does not count for R.)

1. **An autocatalyst with one variant has all three roles at once and says nothing.** This follows from the definition,
   but it gives a natural starting point. To your question "who said that all three had to appear at the same time?":
   the three *roles* can sit on one self-making molecule from the beginning. What evolves is first the bits, and then
   the separation into different molecules.
2. **The scale has no jump from catalyst to copier.** With 4 kinds of letters, a catalyst that prefers the right letter
   b times over any wrong one passes on 0 bits per letter at b = 1, 0.08 at b = 2, 1.0 at b = 14 and 1.6 at b = 49. This
   does not mean that a weak copier is already useful: `003` showed that a small b is not enough to keep a tape.
3. **A copier without a tape scores zero, and so does a tape without a copier,** with no extra rule. What either *could*
   do is found by offering it the missing partner. One exception: a chain that copies itself needs no separate copier.
4. **Bits of a tape and of its copier must not be added.** It is one message with two partners.
5. **The parasite,** a chain that is copied well and does nothing, has the same T as a useful one. Two things give it
   away: it is never *read*, and *leave out* shows a gain. In the full set above six of the eight tapes say nothing
   useful. Without them there is 4 times more copier and replicator. Without the copier, the replicator or one of their
   tapes everything dies.

### 5.4 Real molecules on this scale

| what is copied | bits it could hold | handed on per copy | left after 10 copies | copies needed per lifetime to keep every letter |
|---|---|---|---|---|
| formose, or any self-maker with one variant | 0 | 0 | 0 | – |
| Soai alcohol, excess of one hand above 99.5% [20] | 1 | at least 0.97 | no loss seen in 10 rounds | 1 |
| DNA tile crystal, four stripes, one copy is one new layer [21] | 4 | 3.95 | 3.7 | 1 |
| RNA without an enzyme, 10 letters assumed, 6% to 17% errors [35] | 20 | 11 to 16 | 0.1 to 3.2 | 2 to 6 |
| RNA copier of 45 letters, 5.9% errors [5] | 90 | 71 | 16 | 9 to 15, or 5 if only its 53 needed bits count |
| copier of the virus Q-beta, 4217 letters, 0.014% errors [22] | 8434 | 8425 | 8360 | 2, or 100 with the highest published error rate |

(Calculated from measured error rates. Every letter is counted as a free choice, which is too generous. For the Soai
alcohol no error per copy was measured; I took the purity at the end as the worst case.)

- **The 45-letter RNA copier could be found by luck in a one-handed soup with the right bonds, but it could hardly keep
  itself.** It would have to be copied at least 5 times per lifetime. In the laboratory 0.17% of the possible copies
  were made in 72 days, and only from hand-picked building blocks [5].
- **In the Soai reaction the crowd remembers, not the molecule.** An excess of 0.00005% ends above 99.5% [20], so the
  reaction as a whole repairs errors. The score of a single molecule does not see that.

### 5.5 Real CLM sets

- **In the 200 sets no substance has any of the three scores.** No reaction copies a chain, and the catalysts make
  letters, which are not machines. Nobody tells them what to make.
- **But they do say something.** Which of the 64 or 128 catalysts is at work decides 2.8 or 3.6 of the 5.3 bits of the
  letter it makes. This is an echo and not a message. In the typical set 1.4 bits about the mother letter are left after
  one generation, 0.1 after two and 0.01 after three.
- **A few sets remember longer.** In 29 of the 200 more than 0.1 bit survives three generations. Seven of them, with
  only 6 letters in use, still have 0.3 bit after ten. These are the CLM sets closest to a memory.
- **The memory sits in the soup as a whole.** 50 of the 200 sets can settle in two to four different states, which is 1
  to 2 bits. In 21 of the 50 the two states are simply the left-handed and the right-handed soup. This is nearly all
  that they can inherit today, and only compartments can pass it on. (At half of k0, with the uncatalysed synthesis off.
  `004` counted 45 sets in another way.)
- **The catalysts cost 9 to 10 needed bits.** This is your input: 64 or 128 catalysts among 64,000 chains of three.
  Chance supplies all these chains. That one in 500 to 1000 of them is a good catalyst is an assumption.

### 5.6 What the measure does not do

1. **The score belongs to a substance in its soup,** not to the substance. The same ribozyme, in the same salt, makes
   8.3% errors on one tape and 15.9% on another [23].
2. **Somebody must say what the variants are.** Two unrelated self-makers declared variants of each other would get 1
   bit.
3. **Steps must be whole reactions.** If a copier first binds its tape, binding and copying have to be taken together.
   This matters for CLM's activated catalysts.
4. **Indirect help is not seen,** such as a catalyst that makes the food of the copier. Only *leave out* shows it.
5. **The memory of a whole soup is a separate number.** With compartments it matters most, because a compartment passes
   on its state.
6. **It is a snapshot.** It says who does what now, not who will win.

## 6. Do specialists appear?

You expect that substances become specialised as the system evolves. I tested it in a simple world. What I put in is
said here, because it matters for what can be called a result.

**The world.** There is one kind of chain. It can be in one of two states, form 0 and form 1, like a strand and its
matching second strand, or like two materials. Each molecule inherits six numbers between 0 and 1: how good it is as
tape, copier and replicator in form 0, and the same in form 1. A copier makes a new chain in the same form as the tape,
a replicator makes it in the other form. So when one form has become the tape and the other the machine, the replicator
is what builds all machines, itself included.

- All scores start at about 0.015. Random chains come from the soup, and tenfold better is 1000 times rarer.
- Every chain is also copied weakly without any helper, all equally well.
- A molecule at work cannot be used as a tape at the same time, and the reverse. The work takes longer when food is
  scarce.
- Compartments form from the soup and split when they hold V molecules. One number sets how much being good at one job
  spoils the others.
- The rules are the same for both forms, so any difference between them arises by itself.

**How 200 runs ended.** 5 strengths of conflict, 5 sizes, 8 runs each, no bursting. In half of the runs an unhelped copy
has the same form as its parent, in the other half the other form.

| the jobs conflict | V = 50 | 100 | 200 | 400 | 800 |
|---|---|---|---|---|---|
| not at all, or weakly | **one molecule** does all three jobs: 16 of 16 | 16 of 16 | 14 of 16 | in between | machines lost: 14 of 16 |
| one for one | one molecule: 8 of 8 | 5 of 8 | in between | in between | machines lost: 8 of 8 |
| strongly | **pure tape + one machine** that copies and replicates: 3 of 8 | 6 of 8 | 5 of 8 | in between | machines lost: 5 of 8 |
| very strongly | tape + machine: 3 of 8 | 6 of 8 | 4 of 8, **three specialists: 3** | 3 of 8, **three: 2** | **three: 3 of 8** |

Each cell gives the most common end. *Lost* means that the best copier and replicator scores are below 0.1. *In between*
means no clear pattern.

1. **The tape score rises first:** alone in 170 of 200 runs, and together with a machine score in 29 more. No rule puts
   this in, because all chains are copied equally well without help. A better tape is used more by every weak machine
   around it, while a better machine helps the others and not itself.
2. **Without a conflict between the jobs a clean split is rare** (1 of 80 runs). With up to 200 molecules a single
   molecule then stays tape, copier and replicator.
3. **The tape separates first, the copier and the replicator later, if at all.** In 10 of the 200 runs three separate
   specialists arose from nothing, 8 of them with a very strong conflict. Often one machine did both jobs for a long
   time and then split. In runs four times longer, with a very strong conflict and 200 or 400 molecules, 7 of 16 runs
   had such a team for more than a quarter of the time, and 5 had it at the end. Some teams merged and separated again.
   With 100 molecules they never came (0 of 8).
4. **A team of three is fragile.** I also started with tape, copier and replicator on separate lines. With a very strong
   conflict and at least 200 molecules, 5 of 12 teams were still there at the end, and 3 more missed the limit of 0.1
   only narrowly. In all other settings none of 48 was. The others merged into one machine again, or lost one or both
   machines.
5. **Compartments are a must in this world, as you say.** Without them no machine appeared in 9 runs from nothing, and
   ready machines, as good as the conflict allows, were lost in 9 of 9. What remains is bare tapes. My world without
   compartments is fully mixed. On a surface others found tape and catalyst separating without compartments [33].
6. **They must be neither too small nor too large.** In small ones one machine keeps both jobs. In large ones bare tapes
   that do nothing win: with 800 molecules the machines were lost in 27 of 32 runs, but in only 2 of 8 with a very
   strong conflict.
7. **Large ones must not burst often.** With 100 molecules the machines survived in all 32 runs with bursting. With 400
   they were lost in 1 of 8 runs when a compartment lived about 10 lifetimes of a molecule, and in 20 of 24 with 1 to 4
   lifetimes. Whether the content came back (12 of 16 lost) or not (9 of 16) made no clear difference here.

Points 2 and 6 were known for two roles (section 7). Point 3, the whole way from one weak molecule to three specialists,
I did not find published.

Side tests: if nothing is copied without a helper, nothing starts (0 of 18 runs). And a control with only one kind of
work repeats the known result of [31]: in compartments of up to 200 molecules both forms keep working, at 800 one of
them stops, and this difference disappears when the work takes no time.

## 7. Has this been done before?

| part | published |
|---|---|
| the limit of chance | about 20 letters for one planet [2] |
| the swap test | in words, by Maynard Smith and Szathmáry: "if the A is replaced by B (or a C or a D), then the cycle should give rise to two Bs" [24] |
| bits by swapping a cause | "causal specificity" [25]; bits passed from parent to copy [26] |
| needed bits | functional information [19] |
| memory of a soup without a tape | the number of states it can be steered into [27] |
| tape and machine told apart | a 2026 preprint on cellular automata: "changes to the code are inherited by the offspring, changes to the machine are not" [28] |
| roles belong to pairs | "it is only really an expressor in the context of a genome string" [29] |
| several scores on each molecule | quality as a tape, speed and accuracy of copying, all three improving [30] |
| a number for the replicator | only for whole machines, for example the size of the simplest machine that could do the job [28] |
| **a replicator score for one molecule in a soup; all three scores together** | **not found** |
| **three roles that grow out of one weak molecule** | **not found** |

**For two roles** the closest work is by Takeuchi, Hogeweg and Kaneko. In their first model the two strands of one
molecule split: one stays a catalyst, the other becomes a tape only, "for an intermediate range of cell sizes" [31]. In
a second model with two kinds of molecule information then flows one way, from tape to catalyst [32]. Others found the
split without any compartment, on a surface, but only if the molecules move enough to mix with strangers [33].

**For three roles,** ready-made teams were studied. A tape, a copier and a builder made of program strings evolved
together, but every run died out in the end [29]. A gene, a copier and a reader last only if the molecules stay near
each other in space [34]. In neither did I see the roles grow out of one molecule. (Of [34] I read only the abstract.)

I also had three other AI agents design such a measure, each from another starting point: information, growth, and what
a chemist could do in a tube. They did not see each other's work or mine, and all came to the swap test. As they are the
same kind of AI as I am, this is weak evidence. They disagree about CLM: one gives its letters small tape and copier
scores, one calls every CLM catalyst a builder. In my measure they are plain catalysts, because a letter is not a
machine.

## 8. What it changes, and three decisions

**For the model** I follow your order: (1) the soup, (2) catalysis raises the organic content, (3) compartments that
keep, leak, burst and sink, (4) every substance has three scores, which start near zero and may grow. Two things change
against `003`:

- **The start is lower.** Not a first tape, but short chains that are weakly copied without any copier. This is an
  assumption: in my runs nothing starts without it. Copying of RNA without an enzyme is known from the laboratory, but
  whether it is fast enough to keep 10 letters, 2 to 6 copies per lifetime, I do not know.
- **Progress is measured in bits,** which can be compared with chance.

Decisions:

1. **The measure.** Do you accept it as it is: for each role how often and how many bits, plus needed bits, plus one
   separate number for the memory of the whole soup? *I recommend yes.* The alternative is one number per role, which is
   easier to plot but hides whether something is fast or informative.
2. **The limit of chance.** What may the model use as the most that chance supplies? For one needed chain: (a) One pond:
   20 RNA letters (40 bits) or 26 amino acids (66 bits, both hands counted). (b) All ponds of the Earth: 27 (54 bits) or
   36 (91 bits). (c) Only what the laboratory has shown: about 10 RNA letters. *I recommend (a).* If instead every
   variant must be tried, as in your rule, (a) becomes 19 RNA letters or 7 amino acids.
3. **The next step.** (a) Put your CLM sets into compartments, still without a tape, and see whether the 1 to 2 bits of
   the whole soup are passed on and selected. (b) Do the same and add one chain that is copied letter by letter, with a
   preference that starts at zero, and see whether the bits rise. (c) First find out what separates the copier from the
   replicator. *I recommend (a) and then (b),* because (a) is your third step, and (b) needs it.

## 9. How it was checked, and what it does not show

**Almost every calculation was repeated by a separate AI agent** that wrote its own program from the description.

- **Chance and compartments:** the same results. One of 12,480 compartment cases differed; it lies exactly on the edge
  where the soup starts.
- **The measure:** the same numbers in 21 of 22 test soups. In the last one, the copier that accepts only one tape, the
  other program swapped tape and copier, because my description did not say what to do when both decide equally much.
  The rule is now in section 5.2.
- **CLM:** in one set the mother letters were followed one by one at random and agree to 4 digits. In two sets the soup
  was integrated with all 65,642 substances.
- **The evolution model:** a second simulation with other code gave the same averages within their noise for one setting
  (30 runs each), still with my first rule, in which only good tapes were copied without a helper. This check showed
  that the rule had put the result "the tape comes first" into the model. All runs shown here use the neutral rule. With
  it the second simulation was run 8 times, with a very strong conflict, 400 molecules and the long time: in 6 runs
  tape, copier and replicator were three separate specialists for more than a quarter of the time. The runs with
  bursting and with ready teams were not repeated.

These checks and seven reviews of the text also found errors of mine, which are corrected here. The largest were a fault
in the measure, which first took a fast variant for a common one, and a rule in the simulation that had put a result in.

**What it does not show:**

- **The chance lengths rest on guesses** about ponds, concentrations and cycles.
- **In the compartment model there is one substance X.** It stands for a whole set.
- **Catalysts that use up energy were not tested,** neither in compartments nor in the 200 sets. You named them, so this
  is a gap.
- **In the evolution runs the scores are free numbers.** No chain has letters there, accuracy does not evolve, and bits
  are not counted. The results say what can follow from a conflict between jobs, not how strong that conflict is in
  chemistry.
- **"Not found" means a limited search,** not proof that it does not exist.

## 10. Sources

The full reports with about 250 sources are in `specs/0047/.artifacts/04/research`. *Abstract* means that only the
abstract was read.

1. Huang, Ferris (2006) J. Am. Chem. Soc. 128:8914. *abstract*
2. Totani (2020) Scientific Reports 10:1671.
3. Pressman et al. (2019) J. Am. Chem. Soc. 141:6213.
4. C G, LaBar, Hintze, Adami (2017) Phil. Trans. R. Soc. A 375:20160350.
5. Gianni et al. (2026) Science 391:1022.
6. Carothers et al. (2004) J. Am. Chem. Soc. 126:5130. Measured for 11 RNAs that bind another molecule, and one pair of
   catalysts.
7. Schlesinger, Miller (1983) J. Mol. Evol. 19:376. *abstract*
8. Omran et al. (2020) Life 10:125.
9. Xavier et al. (2020) Proc. R. Soc. B 287:20192377.
10. Apel, Deamer, Mautner (2002) Biochim. Biophys. Acta 1559:1. *abstract*
11. Zhu, Szostak (2009) J. Am. Chem. Soc. 131:5705.
12. Meierhenrich et al. (2010) Angew. Chem. Int. Ed. 49:3738, a review; read in parts as the draft at
    https://ntrs.nasa.gov/citations/20090038689.
13. Rubio-Sánchez et al. (2021) J. Am. Chem. Soc. 143:16589.
14. Jia, Hentrich, Szostak (2014) Orig. Life Evol. Biosph. 44:1. With magnesium such skins lose most of their content in
    a day: Adamala, Engelhart, Szostak (2016) Nature Communications 7:11041.
15. Moody et al. (2024) Nature Ecology & Evolution 8:1654.
16. Cardona et al. (2019) Geobiology 17:127.
17. Catling, Zahnle (2020) Science Advances 6:eaax1420.
18. Catling, Zahnle (2003) Evolution of atmospheric oxygen,
    https://faculty.washington.edu/dcatling/papers_mine/Catling_Zahnle2003.pdf.
19. Hazen et al. (2007) PNAS 104:8574. *abstract*
20. Soai (2019) Proc. Jpn. Acad. B 95:89.
21. Schulman, Yurke, Winfree (2012) PNAS 109:6405.
22. Bradwell et al. (2013) Genetics 195:243.
23. Portillo et al. (2021) eLife 10:e71557.
24. Quoted in Zachar, Szathmáry (2010) BMC Biology 8:21.
25. Griffiths et al. (2015) Philosophy of Science 82:529. *abstract*
26. Kolchinsky, Corominas-Murtra (2020) J. R. Soc. Interface 17:20190623, read as arXiv:1903.10693.
27. Guttenberg et al. (2015) PLoS ONE 10:e0140663.
28. Doubrovinski (2026) arXiv:2611.31293, preprint.
29. Clark, Hickinbotham, Stepney (2017) J. R. Soc. Interface 14:20161033.
30. Szabó et al. (2002) Nature 420:340. *abstract*
31. Takeuchi, Hogeweg, Kaneko (2017) Nature Communications 8:250.
32. Takeuchi, Kaneko (2019) Proc. R. Soc. B 286:20191359.
33. Fu, Takeuchi (2024) J. Evol. Biol. 37:1158. *abstract*
34. Füchslin, McCaskill (2001) PNAS 98:9185. *abstract*
35. Duzdevich et al. (2021) Nucleic Acids Res. 49:3681 and (2024) 52:13515; Leu et al. (2011) Nucleic Acids Res.
    39:8135.
