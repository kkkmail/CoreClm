"""Two tests that need no rates.

1. The linear test near zero, as proposed in 003 (section 3). With food only, every made substance has a fixed chance per unit of time to turn into others. If no substance can come back to itself that way, the
   matrix is triangular, its eigenvalues are its diagonal, and those are all losses: the test says "no" whatever the rates are. Checked here by looking for a cycle.
2. Can the set make itself at all? Keep only the letters that some catalyst makes and whose catalyst consists of kept letters; repeat until nothing changes.
   Theory for the share x of letters that stay, with c catalysts per amino acid at random and catalysts of three letters: x = 1 - exp(-c x^3). Solutions other than 0 exist from c = 3.09 on.

Usage: structure.py <folder with the sets> <out.json>          (default 4005...: the sugar that activates a catalyst must be made by kept letters as well)"""
import glob
import json
import os
import sys
from collections import defaultdict
import numpy as np


def cycle_near_zero(d):
    """Is there a way from a made substance back to itself through reactions that need only one made substance (and food)?"""
    to = defaultdict(set)
    outside = {'food', 'waste'}
    for name, i, o, f, b in d['reactions']:
        for a, z, rate in ((i, o, f), (o, i, b)):
            made = [s for s in a if s not in outside]
            if rate and len(made) == 1:
                new = list(z)
                if made[0] in new:
                    new.remove(made[0])                                         # the catalyst itself stays; that is not growth
                to[made[0]] |= {s for s in new if s not in outside}
    # plain ligation backwards: a chain falls into two shorter ones
    todo = list(to)
    for s in todo:
        if s.isalpha() and 1 < len(s) <= 3 and s not in ('food', 'waste'):
            to[s] |= {s[:k] for k in range(1, len(s))} | {s[k:] for k in range(1, len(s))}
    state = {}

    def visit(s):
        state[s] = 1
        for t in to.get(s, ()):
            if state.get(t) == 1 or (t not in state and visit(t)):
                return True
        if s not in to and s.isalpha() and len(s) > 1:
            for t in {s[:k] for k in range(1, len(s))} | {s[k:] for k in range(1, len(s))}:
                if state.get(t) == 1 or (t not in state and visit(t)):
                    return True
        state[s] = 2
        return False
    return any(s not in state and visit(s) for s in list(to))


def members(d):
    """Letters (either hand counted separately) that the set can make from food by itself."""
    makers, sugar, power = defaultdict(list), defaultdict(list), defaultdict(list)
    for name, i, o, f, b in d['reactions']:
        if name.endswith('catalytic synthesis') or 'catalytic synthesis with' in name:
            cat = [s for s in i if s not in ('food', 'Z', 'z')][0]
            letter = [s for s in o if len(s) == 1][0]
            makers[letter].append(cat)
        elif name == 'sugar synthesis':
            sugar[[s for s in o if s in 'Zz'][0]].append([s for s in i if s != 'food'][0])
        elif name == 'activation':
            s, p = (i if i[0] in 'Zz' else i[::-1])
            power[p + '*'].append(s)
    keep, fuel = set(makers), set(sugar)
    while True:
        def made(c):
            return set(c.rstrip('*')) <= keep and (not c.endswith('*') or any(s in fuel for s in power[c]))
        new = {a for a in keep if any(made(c) for c in makers[a])}
        new_fuel = {s for s in fuel if any(set(c) <= keep for c in sugar[s])}
        if new == keep and new_fuel == fuel:
            return keep
        keep, fuel = new, new_fuel


def theory(c):
    x = 1.0
    for _ in range(10000):
        x = 1 - np.exp(-c * x ** 3)
    return x


def simulate(n, c, tries, seed=0):
    """The same random choice as in CLM, without the rest: c catalysts per amino acid on average, each of three random letters. Returns the share of sets that can make something, and the mean share of amino acids kept."""
    rng = np.random.default_rng(seed)
    some, share = 0, 0.0
    for _ in range(tries):
        k = int(round(c * n))
        a, cat = rng.integers(0, n, k), rng.integers(0, n, (k, 3))
        ok = np.ones(n, bool)
        while True:
            new = np.zeros(n, bool)
            new[a[ok[cat].all(1)]] = True
            new &= ok
            if (new == ok).all():
                break
            ok = new
        some += ok.any()
        share += ok.mean()
    return some / tries, share / tries


if __name__ == '__main__':
    out = []
    for f in sorted(glob.glob(os.path.join(sys.argv[1], '*.json'))):
        d = json.load(open(f, encoding='utf-8'))
        made = members(d)
        per = sum('catalytic synthesis' in r[0] for r in d['reactions']) / 4 / d['n']       # every choice gives four reactions: both hands of the catalyst, both hands of the product
        out.append(dict(set=os.path.basename(f)[:-5], id=d['id'], per=per, members=len({a.upper() for a in made}), n=d['n'], cycle=cycle_near_zero(d)))
    json.dump(out, open(sys.argv[2], 'w'))
    print('sets', len(out), '| with a cycle near zero:', sum(o['cycle'] for o in out))
    g = defaultdict(list)
    for o in out:
        g[o['id']].append(o)
    print('default id    sets  catalysts per amino acid  can make themselves  amino acids kept (mean of those)')
    for i, v in sorted(g.items(), key=lambda t: np.mean([o['per'] for o in t[1]])):
        yes = [o['members'] for o in v if o['members']]
        print(f"{i}  {len(v):4}  {np.mean([o['per'] for o in v]):6.2f}  {len(yes):4} of {len(v)}   {np.mean(yes) if yes else 0:.1f} of {v[0]['n']}")
    print('smallest c with a solution other than 0:', round(min(-np.log(1 - x) / x ** 3 for x in np.linspace(.01, .9999, 100000)), 3))
    print('c     theory (many letters)   random choice with 20 amino acids: share of sets that can make themselves, amino acids kept in them')
    for c in (1, 1.5, 2, 2.5, 3, 3.5, 4, 5, 6, 8):
        a, b = simulate(20, c, 4000)
        print(f'{c:4}  {theory(c):.2f}   {a:.2f}   {b / a if a else 0:.2f}')
