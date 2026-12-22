"""How long a chain can pure chance supply? Nothing but counting; inputs from .artifacts/04/research/chance.md, where each has its source.

Chains of exactly n letters made in all = U turns (1-p)^2 p^(n-1)      U: building blocks in the place, turns: how often all chains are made anew, p: chance that a chain gets one more block (Flory)
A = number of equally common choices per block:
    4    ideal RNA: only right bonds, only one hand
    12   RNA from a real soup: both hands, and only 67% of the bonds of the right kind: 4 x 2 / 0.67
    5.80 the ten early amino acids in their real, very unequal amounts (half is glycine), both hands: holds for a chain of TYPICAL composition, not for every chain
Three questions, all with 95% certainty; printed lengths are rounded down:
    one      a given chain turns up (3 expected)
    all      every chain of that length turns up at least once; for the amino acids calculated with their real amounts, where the rarest chains decide
    many     a given chain is there in at least 1000 copies at the same moment in one pond (turns = 1; 1053 expected)
And in bits: how many random chains of length n there are, against how rare a working one may be."""
import math

NA = 6.022e23
POND, PONDS = 3140.0, 3.3e11                                                    # litres: radius 1 m and depth 1 m; all ponds of 1 to 10 m radius at 4.0 Ga
OCEAN = 1.2e21
PLACES = [('one pond, 10,000 yearly cycles', 5e-8, POND, 1e4, .2), ('one pond, a million yearly cycles', 1e-4, POND, 1e6, .5), ('one pond, 100 million daily cycles', 1e-2, POND, 1e8, .9),
          ('all ponds, a million yearly cycles', 5e-8, PONDS, 1e6, .2), ('all ponds, 100 million yearly cycles', 1e-4, PONDS, 1e8, .5), ('all ponds, 50 billion daily cycles', 1e-2, PONDS, 5e10, .9),
          ('open ocean, 2e5 cycles of 500 years', 1e-7, OCEAN, 2e5, 1e-7)]


def log2_chains(units, turns, p, n):
    return math.log2(units) + math.log2(turns) + 2 * math.log2(1 - p) + (n - 1) * math.log2(p)


def clean(n):
    """Bits lost when only chains count that are of one hand (either) and have all n - 1 bonds right."""
    return (n - 1) * math.log2(2 / .67)


def longest(ok):
    n = 0.0
    while ok(n + 1):
        n += 1
    lo, hi = n, n + 1
    for _ in range(30):
        mid = (lo + hi) / 2
        lo, hi = (mid, hi) if ok(mid) else (lo, mid)
    return lo


def one(units, turns, p, A):
    return longest(lambda n: log2_chains(units, turns, p, n) - n * math.log2(A) >= math.log2(3))


def every(units, turns, p, A):
    return longest(lambda n: log2_chains(units, turns, p, n) - n * math.log2(A) >= math.log2(n * math.log(A) + 3))      # A^n e^-x = 0.05


AMINO = dict(Gly=1.0, Ala=.4970, Asp=.1633, Glu=.1153, Val=.0724, Pro=.0437, Ser=.0286, Ile=.0226, Leu=.0116, Thr=.0008)        # mean amounts, Higgs & Pudritz 2009, as in tools/02/chance.py


def every_amino(units, turns, p):
    """Longest n for which, with 95% certainty, no chain of the ten early amino acids in both hands (glycine has none) is missing: expected number of missing chains below 0.05."""
    tot, kinds = sum(AMINO.values()), [(v, 1 if k == 'Gly' else 2) for k, v in AMINO.items()]

    def missing(n):
        made = 2 ** log2_chains(units, turns, p, n)
        res = 0.0

        def walk(i, left, count, prob):
            nonlocal res
            if i == len(kinds) - 1:
                v, h = kinds[i]
                res += count * h ** left * math.exp(-min(made * prob * (v / tot / h) ** left, 700.0))
                return
            v, h = kinds[i]
            for k in range(left + 1):
                walk(i + 1, left - k, count * math.comb(left, k) * h ** k, prob * (v / tot / h) ** k)
        walk(0, n, 1.0, 1.0)
        return res
    n = 0
    while n < 11 and missing(n + 1) < .05:
        n += 1
    return n


def many(conc, p, A, copies=1053):
    return longest(lambda n: log2_chains(conc * POND * NA, 1, p, n) - n * math.log2(A) >= math.log2(copies))


if __name__ == '__main__':
    print(f"{'place':38s} {'mol/l':>7s} {'p':>7s} {'block uses':>10s}   one given chain, A = 4 / 5.8 / 12   every chain, A = 4 / 12 / amino acids   1000 copies at once in a pond, A = 4 / 5.8 / 12")
    for name, c, vol, turns, p in PLACES:
        u = c * vol * NA
        f = lambda g, As=(4, 5.80, 12): ' / '.join(f'{math.floor(g(A)):3d}' for A in As)                       # noqa: E731
        print(f"{name:38s} {c:7.0e} {p:7.1g} {u * turns:10.1e}   {f(lambda A: one(u, turns, p, A)):34s} {f(lambda A: every(u, turns, p, A), (4, 12)) + f' / {every_amino(u, turns, p):3d}':39s} {f(lambda A: many(c, p, A)) if vol < OCEAN else ''}")
    _, c, vol, turns, p = PLACES[4]
    u = c * vol * NA
    print('\nwhat moves the length of one given chain (all ponds, 100 million yearly cycles, A = 12; not rounded):')
    print(f'  as it is {one(u, turns, p, 12):.1f}; 1000 times more tries {one(u, turns * 1e3, p, 12):.1f}; chance to grow 0.9 instead of 0.5 {one(u, turns, .9, 12):.1f}; one hand {one(u, turns, p, 6):.1f}; one hand and right bonds {one(u, turns, p, 4):.1f}')
    print('\nbits: log2 of the number of random chains of length n made: all of them ("any"), or only those of one hand with all bonds right ("clean")')
    print('   a job that only one in 2^I chains can do is found with 95% certainty when this number is above I + 1.6')
    for name, c, vol, turns, p in (PLACES[1], PLACES[4], PLACES[5]):
        u = c * vol * NA
        print(f'  {name:38s}' + '  '.join(f'n={n}: any {log2_chains(u, turns, p, n):4.0f}, clean {log2_chains(u, turns, p, n) - clean(n):4.0f}' for n in (10, 21, 45, 100)))
    print('\nhow rare working ones are (bits = -log2 of the share): weak RNA catalyst of 21 letters', round(math.log2(4.4e12 / 1e5), 1), '| self-copying program of 8 instructions', round(math.log2(26 ** 8 / 914), 1),
          '| of 15', round(math.log2(1e9 / 58), 1), '| of 30', round(math.log2(1e9 / 106), 1), '| of 100', round(math.log2(3e8 / 17), 1), '| fold of the 45-letter RNA copier', round(-math.log2(9.5e-17), 1))
    print('weight of a set with every chain of n letters exactly once, ideal RNA (330 g per mole of letters):', ', '.join(f'n={n}: {4.0 ** n * n * 330 / NA:.1e} g' for n in (20, 30, 40, 50, 60)))
    print('the same for 20 amino acids (110 g per mole):', ', '.join(f'n={n}: {20.0 ** n * n * 110 / NA:.1e} g' for n in (10, 15, 20, 25, 30)))
    print('share of chains of n letters with every bond right and one hand only:', ', '.join(f'n={n}: {2 ** -clean(n):.1e}' for n in (5, 10, 20, 45)))
