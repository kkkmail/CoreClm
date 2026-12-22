"""A CLM set inside a compartment: every molecule counted one by one (nothing reduced), and the same as smooth equations.

The compartment holds food, waste, letters, pairs and chains of three; the density of material is always y0 = 10, as in CLM, so its volume is V = (all material) / y0.
    chemistry   exactly the reactions and rates of the set: ligation, uncatalysed synthesis and destruction, catalysed synthesis and destruction, recycling
    wall        food and waste pass in both directions at rate P (per unit of volume and of concentration); free letters pass at rate leak, chains never
    growth      follows from this and is not put in: what comes in as food and is turned into something that cannot leave makes the compartment larger.
                With pure food outside and no leak the volume grows at rate  P * (organic share of the content)
    splitting   at twice the starting size; every molecule goes to one of the two halves by chance
The open soup is the same thing with a fixed volume: everything leaves at rate g, and what has left is replaced by fresh food."""
import os
import sys
import numpy as np
from numba import njit
from scipy.integrate import solve_ivp
sys.path.insert(0, os.path.join(os.path.dirname(os.path.abspath(__file__)), '..', '03'))
from soup import Soup, Y0, split                                                # noqa: E402  reading of a set and the exact reduction of round 3, unchanged

N1, NP, NT, NF, NW = range(5)                                                   # positions in the array of numbers: free letters, pairs, chains of three, food, waste


class Set(Soup):
    """A set of round 3 plus the tables that the counting needs."""

    def __init__(self, path):
        super().__init__(path)
        n = self.n = len(self.aa)
        assert not self.Sb.any() and not self.kback.any()                       # the two families used here have no reverse synthesis
        code = lambda I: (I[:, 1] * n + I[:, 2]) * n + I[:, 3]                  # noqa: E731
        cs, cd = code(self.Si), code(self.Di)
        self.cats = np.array(sorted(set(cs) | set(cd)), np.int64)
        self.cat_of = np.full(n ** 3, -1, np.int64)
        self.cat_of[self.cats] = np.arange(self.cats.size)
        C = self.cats.size
        self.syn, self.des = np.zeros((C, n)), np.zeros((C, n))                 # rate of catalyst c making or destroying letter i
        np.add.at(self.syn, (self.cat_of[cs], self.Si[:, 0]), self.Sk)
        np.add.at(self.des, (self.cat_of[cd], self.Di[:, 0]), self.Dk)
        self.syn_sum = self.syn.sum(1)

    def par(self, P, Fo=Y0, Wo=0.0, leak=0.0, plain=1.0, g=0.0):
        """g > 0: open soup of fixed volume with flow g. g = 0: compartment with wall P."""
        return np.array([self.f, self.b, self.recycle, P, Fo, Wo, leak, plain, g])

    def new(self, cap):
        return Box(self, cap)

    # ---- smooth equations of a growing compartment; all chains are products of their letters, exact at rest
    def grow(self, T, W, P, t, plain=1.0, leak=0.0, rtol=1e-8):
        a = (P, leak, Y0, self.f, self.b, self.ks * plain, self.kd, self.recycle, self.Si, self.Sk, self.Di, self.Dk)
        r = solve_ivp(lambda _, y: growing(y, *a), (0, t), np.append(T, W), method='LSODA', rtol=rtol, atol=1e-12, t_eval=[t])
        assert r.success, r.message
        return np.maximum(r.y[:-1, -1], 0), max(r.y[-1, -1], 0)

    def settle(self, T, W, P, plain=1.0, leak=0.0):
        """The state in which a growing compartment with this content ends. Settled = the same after another 1000 units of time. Second value False: cut off, never settled."""
        calm = False
        for c in (30, 100, 300, 1000, 3000, 10000):
            T1, W1 = self.grow(T, W, P, 1000.0 if calm else float(c), plain, leak)
            same = np.abs(T1 - T).sum() < 1e-5 * max(T1.sum(), 1e-9)
            T, W = T1, W1
            if same and calm:
                return T, W, True
            calm = same
        return T, W, False


@njit(cache=True)
def growing(y, P, leak, y0, f, b, ks, kd, recycle, Si, Sk, Di, Dk):
    n = y.size - 1
    T = np.maximum(y[:n], 0.0)
    W = max(y[n], 0.0)
    tot = T.sum()
    F = max(y0 - tot - W, 0.0)
    g = P * tot / y0                                                            # growth of the volume, as long as no letters leak
    for _ in range(50 if leak else 1):
        s, a2, a3 = split(tot, g, f, b)
        new = (P * tot - leak * s) / y0
        if abs(new - g) < 1e-13:
            break
        g = new if not leak else (g + new) / 2
        g = max(g, 0.0)
    a = T * (s / tot) if tot > 0 else T
    dy = np.empty(n + 1)
    lost = 0.0
    for i in range(n):
        d = kd[i] * a[i]
        dy[i] = ks[i] * F - d - g * T[i] - leak * a[i]
        lost += d
    for j in range(Sk.size):
        dy[Si[j, 0]] += a3 * a[Si[j, 1]] * a[Si[j, 2]] * a[Si[j, 3]] * Sk[j] * F
    for j in range(Dk.size):
        d = a3 * a[Di[j, 1]] * a[Di[j, 2]] * a[Di[j, 3]] * Dk[j] * a[Di[j, 0]]
        dy[Di[j, 0]] -= d
        lost += d
    dy[n] = lost - recycle * W - (g + P) * W
    return dy


class Box:
    """One compartment: a = number of free letters of each kind, p and t = lists of the pairs and chains of three, m = the five totals."""

    def __init__(self, q, cap):
        self.q = q
        self.a, self.p, self.t, self.m = np.zeros(q.n, np.int64), np.zeros(cap, np.int32), np.zeros(cap, np.int32), np.zeros(5, np.int64)

    def copy(self):
        o = Box.__new__(Box)
        o.q, o.a, o.p, o.t, o.m = self.q, self.a.copy(), self.p.copy(), self.t.copy(), self.m.copy()
        return o

    def size(self):
        return int(self.m[N1] + 2 * self.m[NP] + 3 * self.m[NT] + self.m[NF] + self.m[NW])

    def letters(self):
        """Number of every letter in all its forms."""
        n, p, t = self.q.n, self.p[:self.m[NP]], self.t[:self.m[NT]]
        c = np.concatenate((p // n, p % n, t // (n * n), t // n % n, t % n))
        return self.a + np.bincount(c, minlength=n)

    def content(self):
        """Letters in all forms and waste, as concentrations."""
        N = self.size()
        return self.letters() * (Y0 / N), self.m[NW] * (Y0 / N)

    def fill(self, T, W, g, N, rng):
        """N units of material drawn at random from a settled soup with letters T and waste W that is diluted at rate g."""
        q, V = self.q, N / Y0
        a, a2, a3 = q.free(np.asarray(T, float), g)
        s = a.sum()
        self.a[:] = rng.poisson(a * V)
        w = a / s if s > 0 else np.full(q.n, 1 / q.n)
        n2, n3 = rng.poisson(a2 * s * s * V), rng.poisson(a3 * s ** 3 * V)
        self.p[:n2] = rng.choice(q.n, n2, p=w) * q.n + rng.choice(q.n, n2, p=w)
        self.t[:n3] = (rng.choice(q.n, n3, p=w) * q.n + rng.choice(q.n, n3, p=w)) * q.n + rng.choice(q.n, n3, p=w)
        self.m[:] = self.a.sum(), n2, n3, 0, rng.poisson(W * V)
        self.m[NF] = max(N - self.size(), 0)
        return self

    def run(self, par, time, seed, stop=1 << 62, V=0.0, outside=None, net=None):
        """Runs for this time or until the material reaches stop; returns the time that has passed. V > 0: fixed volume.
        outside: free letters in the surroundings (concentrations), matters only with a leak. net: adds up what came in through the wall minus what went out: letters, food, waste."""
        q = self.q
        outside = np.zeros(q.n) if outside is None else outside
        net = np.zeros(q.n + 2, np.int64) if net is None else net
        t = run(self.a, self.p, self.t, self.m, par, q.ks, q.kd, q.cat_of, q.syn, q.syn_sum, q.des, time, stop, V, outside, net, seed)
        assert t >= 0, 'list is full'
        return t

    def halve(self, seed):
        """Splits: this box keeps one half, the other half is returned."""
        o = Box(self.q, self.p.size)
        halve(self.a, self.p, self.t, self.m, o.a, o.p, o.t, o.m, seed)
        return o


@njit(cache=True)
def halve(a, p, t, m, a2, p2, t2, m2, seed):
    np.random.seed(seed)
    for i in range(a.size):
        k = np.random.binomial(a[i], .5) if a[i] else 0
        a2[i] = k
        a[i] -= k
        m2[N1] += k
        m[N1] -= k
    for src, dst, w in ((p, p2, NP), (t, t2, NT)):
        k = 0
        for i in range(m[w]):
            if np.random.random() < .5:
                dst[m2[w]] = src[i]
                m2[w] += 1
            else:
                src[k] = src[i]
                k += 1
        m[w] = k
    for w in (NF, NW):
        k = np.random.binomial(m[w], .5) if m[w] else 0
        m2[w] = k
        m[w] -= k


@njit(cache=True)
def run(a, p, t, m, par, ks, kd, cat_of, syn, syn_sum, des, time, stop, fixed, outside, net, seed):
    """Exact event-by-event simulation (Gillespie). Returns the time that has passed, or -1 if a list is full."""
    if seed >= 0:
        np.random.seed(seed)
    f, b, recycle, P, Fo, Wo, leak, plain, g = par
    n, C = a.size, syn_sum.size
    have = np.zeros(C, np.int64)                                                # how many chains of each catalyst are there
    here = np.empty(C, np.int64)                                                # catalysts of which there is at least one
    where = np.full(C, -1, np.int64)
    nh = 0
    dl = np.zeros(n)                                                            # destruction rate per free letter of each kind
    S = D = 0.0
    for i in range(m[NT]):
        c = cat_of[t[i]]
        if c >= 0:
            if have[c] == 0:
                here[nh] = c
                where[c] = nh
                nh += 1
            have[c] += 1
            S += syn_sum[c]
            for k in range(n):
                dl[k] += des[c, k]
    for k in range(n):
        D += dl[k] * a[k]
    KS = ks.sum() * plain
    Kd = kd[0]                                                                  # the same for all letters in the sets used here
    nn = n * n
    now, count = 0.0, 0
    r = np.zeros(17)
    ao = outside.sum()
    while True:
        n1, n2, n3, F, W = m[0], m[1], m[2], m[3], m[4]
        N = n1 + 2 * n2 + 3 * n3 + F + W
        if N >= stop or N <= 0:
            return now
        V = fixed if fixed > 0 else N / 10.0
        r[0] = f / V * n1 * (n1 - 1)                                            # two letters join
        r[1] = 2 * f / V * n1 * n2                                              # a letter joins a pair, at either end
        r[2] = b * n2
        r[3] = 2 * b * n3
        r[4] = KS * F
        r[5] = Kd * n1
        r[6] = S * F / V
        r[7] = D / V if D > 0 else 0.0
        r[8] = recycle * W
        if g > 0:                                                               # open soup
            r[9], r[10], r[11], r[12] = 0.0, 0.0, 0.0, g * W                    # food is filled up below
            r[13], r[14], r[15] = g * n1, g * n2, g * n3
        else:
            r[9], r[10], r[11], r[12] = P * Fo * V, P * F, P * Wo * V, P * W
            r[13], r[16] = leak * n1, leak * V * ao
        tot = 0.0
        for k in range(17):
            tot += r[k]
        now += np.random.exponential(1.0 / tot)
        if now >= time:
            return time
        x = np.random.random() * tot
        e = 0
        while e < 16 and x >= r[e]:
            x -= r[e]
            e += 1
        lose = gain = -1                                                        # chain of three that disappears or appears
        if e <= 1:                                                              # joining
            i = pick(a, n1)
            a[i] -= 1
            D -= dl[i]
            if e == 0:
                j = pick(a, n1 - 1)
                a[j] -= 1
                D -= dl[j]
                if n2 >= p.size:
                    return -1.0
                p[n2] = i * n + j
                m[0] -= 2
                m[1] += 1
            else:
                k = np.random.randint(n2)
                c = p[k]
                p[k] = p[n2 - 1]
                if n3 >= t.size:
                    return -1.0
                gain = i * nn + c if np.random.random() < .5 else c * n + i
                t[n3] = gain
                m[0] -= 1
                m[1] -= 1
                m[2] += 1
        elif e == 2 or e == 14:                                                 # a pair breaks, or leaves the soup
            k = np.random.randint(n2)
            c = p[k]
            p[k] = p[n2 - 1]
            m[1] -= 1
            if e == 2:
                i, j = c // n, c % n
                a[i] += 1
                a[j] += 1
                D += dl[i] + dl[j]
                m[0] += 2
        elif e == 3 or e == 15:                                                 # a chain of three breaks, or leaves the soup
            k = np.random.randint(n3)
            c = t[k]
            t[k] = t[n3 - 1]
            lose = c
            m[2] -= 1
            if e == 3:
                if np.random.random() < .5:
                    i, c2 = c // nn, c % nn
                else:
                    i, c2 = c % n, c // n
                a[i] += 1
                D += dl[i]
                m[0] += 1
                if n2 >= p.size:
                    return -1.0
                p[n2] = c2
                m[1] += 1
        elif e == 4:                                                            # uncatalysed synthesis
            i = np.random.randint(n)
            a[i] += 1
            D += dl[i]
            m[0] += 1
            m[3] -= 1
        elif e == 5:                                                            # a letter falls apart
            i = pick(a, n1)
            a[i] -= 1
            D -= dl[i]
            m[0] -= 1
            m[4] += 1
        elif e == 6:                                                            # catalysed synthesis
            y = np.random.random() * S
            c = here[nh - 1]
            for k in range(nh):
                w = have[here[k]] * syn_sum[here[k]]
                if y < w:
                    c = here[k]
                    break
                y -= w
            y = np.random.random() * syn_sum[c]
            i = -1
            for k in range(n):
                if syn[c, k] > 0:
                    i = k
                    if y < syn[c, k]:
                        break
                    y -= syn[c, k]
            if i >= 0:
                a[i] += 1
                D += dl[i]
                m[0] += 1
                m[3] -= 1
        elif e == 7:                                                            # catalysed destruction
            y = np.random.random() * D
            i = -1
            for k in range(n):
                w = dl[k] * a[k]
                if w > 0:
                    i = k
                    if y < w:
                        break
                    y -= w
            if i >= 0:
                a[i] -= 1
                D -= dl[i]
                m[0] -= 1
                m[4] += 1
        elif e == 8:
            m[4] -= 1
            m[3] += 1
        elif e == 9:
            m[3] += 1
            net[n] += 1
        elif e == 10:
            m[3] -= 1
            net[n] -= 1
        elif e == 11:
            m[4] += 1
            net[n + 1] += 1
        elif e == 12:
            m[4] -= 1
            net[n + 1] -= 1
        elif e == 13:                                                           # a letter leaves
            i = pick(a, n1)
            a[i] -= 1
            D -= dl[i]
            m[0] -= 1
            net[i] -= 1
        elif e == 16:                                                           # a letter comes in
            y = np.random.random() * ao
            i = 0
            while i < n - 1 and y >= outside[i]:
                y -= outside[i]
                i += 1
            a[i] += 1
            D += dl[i]
            m[0] += 1
            net[i] += 1
        if g > 0:                                                               # what left the open soup is replaced by food at once
            m[3] += N - (m[0] + 2 * m[1] + 3 * m[2] + m[3] + m[4])
        for c, sign in ((lose, -1), (gain, 1)):
            if c >= 0 and cat_of[c] >= 0:
                c = cat_of[c]
                have[c] += sign
                S += sign * syn_sum[c]
                if sign > 0 and have[c] == 1:
                    here[nh] = c
                    where[c] = nh
                    nh += 1
                elif sign < 0 and have[c] == 0:
                    nh -= 1
                    here[where[c]] = here[nh]
                    where[here[nh]] = where[c]
                    where[c] = -1
                for k in range(n):
                    if des[c, k] > 0:
                        dl[k] += sign * des[c, k]
                        D += sign * des[c, k] * a[k]
        count += 1
        if count & 0xFFFF == 0 or (lose >= 0 and nh == 0):                                      # rounding errors of the running sums are removed
            S, D = 0.0, 0.0
            dl[:] = 0.0
            for k in range(nh):
                S += have[here[k]] * syn_sum[here[k]]
                for j in range(n):
                    dl[j] += have[here[k]] * des[here[k], j]
            for j in range(n):
                D += dl[j] * a[j]


@njit(cache=True)
def pick(a, total):
    """A random free letter."""
    x = np.random.randint(total)
    for i in range(a.size):
        if x < a[i]:
            return i
        x -= a[i]
    return a.size - 1
