"""The measure of 006: how good is every substance of a soup as a tape, as a copier and as a replicator (builder)?

A soup is a list of making events. Every event has
    material   what is used up
    helpers    what must be there and comes out again (a catalyst, a tape, a machine, a surface); their order matters, every place is a "slot"
    products   what is made
Substances are written 'kind:variant'. Variants of one kind are what can be swapped for each other: the two hands of a molecule, all chains of one length. The two strands of a tape must be
declared as ONE kind, otherwise copying through a complement is not seen as copying. All outcomes of one process carry the same rule name; only helpers of the same kind are swapped for each other.

Four tests on a substance X, in the soup as it is:
    add         put in a little X: how many molecules are made with its help during its lifetime                         -> a number per lifetime
    swap        put in another variant of X instead: does something else get made?                                       -> bits, 0 = only speed, no say
                bits of variant w = sum over the products y of P(y|w) log2( P(y|w) / mean of P(y|any variant) )
                Every variant has the same weight, whatever its amount or its speed: being common or fast does not count as saying something. Variants that make nothing here do not count.
    wait        how many of these bits are still there after k copies of copies                                          -> memory()
    leave out   take a substance away and let the soup settle again: what is lost?                                       -> settle()

In every event the helper with the most say is the TAPE side, the others are the MACHINE side; a single helper is both. Who has the most say is a property of the reaction, so it is tested with
every partner present in the same amount; with equal say it is the one whose own kind is made. Then
    product is of the tape side's own kind     -> a copy:     T goes to the tape side, C to the machine side
    product is itself a machine somewhere      -> a machine:  R goes to the machine side, 'read' to the tape side
    anything else                              -> plain catalysis: K
Each role has two numbers, how often (per lifetime) and how many bits each time. The tape gets the bits it says in the soup as it is; a machine gets the bits that the tapes say through this one
machine, so a copier that accepts only one tape gets 0."""
import math
from collections import defaultdict
import numpy as np
from scipy.integrate import solve_ivp


def kind(s):
    return s.split(':')[0]


def say(table):
    """table[variant][product] = rate. Returns bits per variant; every variant that makes something has the same weight."""
    rows = {w: {y: v / sum(t.values()) for y, v in t.items() if v > 0} for w, t in table.items() if sum(t.values()) > 0}
    mean = defaultdict(float)
    for t in rows.values():
        for y, p in t.items():
            mean[y] += p / len(rows)
    return {w: sum(p * math.log2(p / mean[y]) for y, p in t.items()) for w, t in rows.items()}


class Soup:
    def __init__(self, loss=0.1):
        self.events = []                                                        # (rule, k, material, helpers, products)
        self.x = defaultdict(float)                                             # amounts
        self.loss = loss                                                        # share of everything that is lost per unit of time; lifetime = 1 / loss

    def add(self, rule, k, material, helpers, products):
        if k > 0:
            self.events.append(((rule,) + tuple(kind(h) for h in helpers), k, tuple(material), tuple(helpers), tuple(products)))

    def with_amounts(self, **kw):
        for s, v in kw.items():
            self.x[s] = v
        return self

    # ---- add and swap -------------------------------------------------------------------------------------------------------------------------------
    def rate(self, e, alone=(), x=None):
        """Rate of event e with one molecule in each of the slots `alone` and the other partners in amounts x (default: the soup as it is)."""
        x = self.x if x is None else x
        v = e[1]
        for m in e[2]:
            v *= x[m]
        for j, h in enumerate(e[3]):
            if j not in alone:
                v *= x[h]
        return v

    def table(self, r, slot, through=None, x=None):
        """made[variant in that slot][product] = rate. through = (other slot, substance): only with one molecule of that substance there."""
        made = defaultdict(lambda: defaultdict(float))
        for e in self.events:
            if e[0] == r and (through is None or e[3][through[0]] == through[1]):
                for y in e[4]:
                    made[e[3][slot]][y] += self.rate(e, (slot,) if through is None else (slot, through[0]), x)
        return made

    def analyse(self):
        full = defaultdict(lambda: 1.0)
        self.side, self.machines = {}, set()
        for r in {e[0] for e in self.events if e[3]}:
            n = len(r) - 1
            total, own = [], []
            for i in range(n):
                t = self.table(r, i, x=full)
                b = say(t)
                total.append(round(sum(b.values()) / max(len(b), 1), 9))
                own.append(any(kind(y) == kind(w) for w, p in t.items() for y in p))
            self.side[r] = max(range(n), key=lambda i: (total[i], own[i], -i))
        for r, _, _, hlp, _ in self.events:
            self.machines |= {h for i, h in enumerate(hlp) if len(hlp) == 1 or i != self.side[r]}
        self.here = {r: say(self.table(r, s)) for r, s in self.side.items()}
        self.via = {}
        return self

    def scores(self):
        """substance -> dict of role -> (events per lifetime, bits per event). Roles: T, C, R, read (a tape that a machine is built from), K (plain catalysis)."""
        self.analyse()
        out = defaultdict(lambda: defaultdict(lambda: [0.0, 0.0]))
        for e in self.events:
            r, _, _, hlp, prod = e
            if not hlp:
                continue
            s = self.side[r]
            for y in prod:
                copy, machine = kind(y) == kind(hlp[s]), y in self.machines
                for i, h in enumerate(hlp):
                    n = self.rate(e, (i,)) / self.loss
                    if n == 0:
                        continue
                    if i != s and (r, i, h) not in self.via:
                        self.via[r, i, h] = say(self.table(r, s, (i, h)))
                    b = (self.here[r] if i == s else self.via[r, i, h]).get(hlp[s], 0.0)
                    roles = []
                    if i == s:
                        if copy:
                            roles.append('T')
                        elif len(hlp) > 1 and machine:
                            roles.append('read')
                    if i != s or len(hlp) == 1:
                        if copy:
                            roles.append('C')
                        if machine:
                            roles.append('R')
                        if not copy and not machine:
                            roles.append('K')
                    for name in roles:
                        a = out[h][name]
                        a[0], a[1] = a[0] + n, a[1] + n * b
        return {h: {k: (n, b / n) for k, (n, b) in v.items()} for h, v in out.items()}

    # ---- wait ---------------------------------------------------------------------------------------------------------------------------------------
    def memory(self, of, copies=(10,)):
        """Bits about the ancestor (a variant of kind `of`, all with the same weight) that its descendants still show after exactly k steps of descent. The line runs through the tape side."""
        self.analyse()
        names = sorted({s for e in self.events for s in e[3] + e[4]})
        num = {s: i for i, s in enumerate(names)}
        D = np.zeros((len(names),) * 2)
        for e in self.events:
            if e[3]:
                s = self.side[e[0]]
                for y in e[4]:
                    D[num[y], num[e[3][s]]] += self.rate(e, (s,))
        start = [num[s] for s in names if kind(s) == of and D[:, num[s]].sum() > 0]
        res = []
        for k in copies:
            v = np.eye(len(names))[:, start]
            for _ in range(k):
                v = D @ v
                v = v / np.where(v.sum(0) > 0, v.sum(0), 1.0)
            v = v[:, v.sum(0) > 0]
            m = v.mean(1, keepdims=True) if v.size else v
            ok = v > 0
            res.append(float((v[ok] * np.log2((v / np.where(m > 0, m, 1.0))[ok])).sum() / max(v.shape[1], 1)))
        return res

    # ---- leave out ----------------------------------------------------------------------------------------------------------------------------------
    def settle(self, without=(), food='F', inflow=10.0, time=400.0):
        """The soup in a flow (rate = loss, only food comes in), starting from the present amounts. Returns the amounts after `time`, with the substances `without` kept out."""
        names = sorted({s for e in self.events for s in e[2] + e[3] + e[4]} | {food})
        num = {s: i for i, s in enumerate(names)}
        ev = [(e[1], [num[s] for s in e[2] + e[3]], [num[s] for s in e[2]], [num[s] for s in e[4]]) for e in self.events if not set(without) & set(e[2] + e[3] + e[4])]
        x0 = np.array([inflow if s == food else 0.0 if s in without else self.x[s] for s in names])

        def f(_, x):
            d = -self.loss * x
            d[num[food]] += self.loss * inflow
            for k, i, used, made in ev:
                v = k
                for j in i:
                    v *= x[j]
                for j in used:
                    d[j] -= v
                for j in made:
                    d[j] += v
            return d
        r = solve_ivp(f, (0, time), x0, method='LSODA', rtol=1e-8, atol=1e-12)
        return {s: max(float(r.y[num[s], -1]), 0.0) for s in names}


def bits_per_letter(letters, odds=None, error=None):
    """Bits that one letter hands on. odds = preference b of 003 for the right letter over any one wrong letter; error = chance that the copy is wrong. All wrong letters equally likely:
    for a given error rate this is the least that is handed on."""
    if error is None:
        error = (letters - 1) / (odds + letters - 1)
    h = math.log2(letters)
    if error > 0:
        h += error * math.log2(error / (letters - 1))
    if error < 1:
        h += (1 - error) * math.log2(1 - error)
    return max(h, 0.0)


def after(letters, error, copies):
    """Bits per letter that are left after that many copyings without any selection."""
    keep = (1 - error * letters / (letters - 1)) ** copies
    return bits_per_letter(letters, error=(letters - 1) / letters * (1 - keep))
