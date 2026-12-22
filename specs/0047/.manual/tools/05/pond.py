"""Many compartments that compete, with or without a common soup around them. Every molecule counted; no copying of chains.

M compartments. Each starts with N units of material and grows as in box.py. At 2 N it splits with probability x: the two halves are two compartments, and one other compartment, chosen at random,
bursts to make room. With probability 1 - x it bursts itself, and a new one forms: it encloses N units of the soup as it is. So x = 1 is inheritance by splitting only, x = 0 inheritance through
the soup only. The number of compartments is fixed (the material for walls is limited).
    soup      an open pool of fixed volume. Fresh food keeps it full, everything in it leaves at rate g. Compartments take their food from it. What bursts goes back into it (or is lost: lost = True).
    no soup   the surroundings are pure food and what bursts is gone; only for x = 1
    compete   False: one half of every split is thrown away instead (with a soup: it bursts into the soup), so nothing competes and shares change only because compartments change their state
    reverse   the test whether selection really acts: not a random compartment bursts, but of two random ones the one with more organic content, so the faster ones are at a disadvantage
A compartment grows only as far as it holds more organic material than the soup around it, because the wall lets food and waste pass in both directions."""
import numpy as np
from numba import njit
from box import Box, N1, NP, NT, NF, NW, Y0

DT = 0.1


@njit(cache=True)
def part(a, p, t, m, a2, p2, t2, m2, prob, seed):
    """Moves every molecule with this probability from the first box to the second. Returns False if a list of the second is full."""
    np.random.seed(seed)
    for i in range(a.size):
        k = np.random.binomial(a[i], prob) if a[i] > 0 else 0
        a2[i] += k
        a[i] -= k
        m2[N1] += k
        m[N1] -= k
    for src, dst, w in ((p, p2, NP), (t, t2, NT)):
        k = 0
        for i in range(m[w]):
            if np.random.random() < prob:
                if m2[w] >= dst.size:
                    return False
                dst[m2[w]] = src[i]
                m2[w] += 1
            else:
                src[k] = src[i]
                k += 1
        m[w] = k
    for w in (NF, NW):
        k = np.random.binomial(m[w], prob) if m[w] > 0 else 0
        m2[w] += k
        m[w] -= k
    return True


def move(src, dst, prob, rng):
    assert part(src.a, src.p, src.t, src.m, dst.a, dst.p, dst.t, dst.m, prob, int(rng.integers(1 << 31))), 'list is full'


class Pond:
    def __init__(self, q, boxes, N, P, x, rng, soup=None, g=0.0, leak=0.0, lost=False, compete=True, reverse=False, origin=None, plain=1.0):
        self.q, self.boxes, self.N, self.P, self.x, self.rng, self.soup, self.g, self.leak, self.lost, self.compete, self.reverse, self.plain = q, boxes, N, P, x, rng, soup, g, leak, lost, compete, reverse, plain
        self.Ns = soup.size() if soup else 0
        self.origin = list(origin) if origin is not None else [-1] * len(boxes)  # label of the first ancestor; -1: formed from the soup
        self.time, self.splits, self.bursts, self.formed = 0.0, 0, 0, 0
        assert soup or x == 1
        assert not leak or soup

    def seed(self):
        return int(self.rng.integers(1 << 31))

    def burst(self, i):
        self.bursts += 1
        if self.soup and not self.lost:
            move(self.boxes[i], self.soup, 1.0, self.rng)

    def form(self, i):
        B = self.boxes[i] = Box(self.q, self.boxes[i].p.size)
        move(self.soup, B, min(self.N / self.soup.size(), 1.0), self.rng)
        self.origin[i] = -1
        self.formed += 1

    def level(self):
        """Fresh food fills the soup up; what is too much flows over."""
        s, over = self.soup, self.soup.size() - self.Ns
        if over > 0:
            move(s, Box(self.q, s.p.size), over / s.size(), self.rng)
        else:
            s.m[NF] -= over

    def step(self):
        q, s, n = self.q, self.soup, self.q.n
        Fo, Wo, out, net = Y0, 0.0, np.zeros(n), np.zeros(n + 2, np.int64)
        if s:
            V = self.Ns / Y0
            s.run(q.par(0.0, g=self.g, plain=self.plain), DT, self.seed(), V=V)
            c = Y0 / s.size()
            Fo, Wo, out = s.m[NF] * c, s.m[NW] * c, s.a * c
        par = q.par(self.P, Fo, Wo, self.leak, self.plain)
        for B in self.boxes:
            B.run(par, DT, self.seed(), outside=out, net=net)
        if s:
            s.a -= net[:n]
            s.a[:] = np.maximum(s.a, 0)
            s.m[N1] = s.a.sum()
            s.m[NF], s.m[NW] = max(s.m[NF] - net[n], 0), max(s.m[NW] - net[n + 1], 0)
            self.level()
        for i in self.rng.permutation(len(self.boxes)):
            if self.boxes[i].size() < 2 * self.N:
                continue
            if self.rng.random() < self.x:
                half = self.boxes[i].halve(self.seed())
                self.splits += 1
                if self.compete:
                    j = int(self.rng.integers(len(self.boxes) - 1))
                    j += j >= i
                    if self.reverse:                                            # of two random ones the one with more organic content bursts
                        k = int(self.rng.integers(len(self.boxes) - 1))
                        k += k >= i
                        j = max(j, k, key=self.share)
                    self.burst(j)
                    self.boxes[j], self.origin[j] = half, self.origin[i]
                elif self.soup and not self.lost:
                    move(half, self.soup, 1.0, self.rng)
                    self.bursts += 1
            else:
                self.burst(i)
                self.form(i)
        if s:
            self.level()
        self.time += DT

    def share(self, i):
        m = self.boxes[i].m
        return (m[N1] + 2 * m[NP] + 3 * m[NT]) / max(self.boxes[i].size(), 1)

    def organic(self):
        """Organic share of the material: in the soup, and in the compartments taken together."""
        f = lambda bs: sum(int(b.m[N1] + 2 * b.m[NP] + 3 * b.m[NT]) for b in bs) / max(sum(b.size() for b in bs), 1)  # noqa: E731
        return (f([self.soup]) if self.soup else 0.0), f(self.boxes)
