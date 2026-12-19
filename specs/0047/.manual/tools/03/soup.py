"""The soup test for CLM sets with plain ligation, catalytic synthesis and catalytic destruction (default families 1, 2 and 3).

The set sits in a flow: fresh food comes in at concentration y0, and everything leaves at rate g. The total stays y0, as in CLM. If the set keeps its amounts, every member is remade at rate g.
    k0       largest g at which the set holds by itself, with the uncatalysed synthesis switched off ("by itself": then nothing is made except by members of the set)
    start    largest g at which it takes over from food alone, with the uncatalysed synthesis on

Exact reduction. All ligations have the same rates, and no other reaction changes a peptide (they are only catalysts). At a steady state a chain is then a product of its letters:
    xy = a2 x y,   xyz = a3 x y z,   a2 = f / (b + g + 2 f s g / (2 b + g)),   a3 = 2 f a2 / (2 b + g),   s = sum of the free letters
so 65,642 substances reduce to the free letters, food and waste. check_full.py confirms it against the full equations."""
import json
import numpy as np
from numba import njit
from scipy.integrate import solve_ivp
from clmset import letters

Y0 = 10.0                                                                       # y0 of all runs in Commands/*.bat


class Soup:
    def __init__(self, path):
        d = json.load(open(path, encoding='utf-8'))
        assert d['m'] == 3
        self.d = d
        self.unsettled = 0
        self.f, self.b = d['ligation']
        aa = letters(d['n'])
        num = {a: i for i, a in enumerate(aa)}
        self.aa = aa
        N = len(aa)
        self.ks, self.kd, self.kback, self.recycle = np.zeros(N), np.zeros(N), np.zeros(N), 0.0
        S, D = [], []
        for name, i, o, kf, kb in d['reactions']:
            if name == 'recycling':
                self.recycle = kf
            elif name == 'synthesis':
                self.ks[num[o[0]]] = kf
                self.kback[num[o[0]]] = kb or 0.0
            elif name == 'destruction':
                assert kb is None
                self.kd[num[i[0]]] = kf
            elif name in ('catalytic synthesis', 'catalytic destruction'):
                made = name == 'catalytic synthesis'
                cat = [s for s in i if s in o][0]
                letter = [s for s in (o if made else i) if s != cat][0]
                assert len(cat) == 3
                (S if made else D).append([num[letter]] + [num[c] for c in cat] + [kf, (kb or 0.0)])
                assert made or kb is None
            else:
                raise ValueError(f'{path}: {name} is not handled here')
        self.S = np.array(S, float).reshape(-1, 6)
        self.D = np.array(D, float).reshape(-1, 6)
        self.Si, self.Di = self.S[:, :4].astype(np.int64), self.D[:, :4].astype(np.int64)
        self.Sk, self.Sb, self.Dk = self.S[:, 4].copy(), self.S[:, 5].copy(), self.D[:, 4].copy()

    def members(self, among=None):
        """Largest group of letters in which every letter is made by a catalyst that consists of letters of the group. Rates do not matter; an empty group means: not a soup at any rate."""
        ok = np.ones(len(self.aa), bool) if among is None else among.copy()
        while True:
            can = ok[self.Si[:, 1]] & ok[self.Si[:, 2]] & ok[self.Si[:, 3]] & (self.Sk > 0)
            new = np.zeros_like(ok)
            new[self.Si[can, 0]] = True
            new &= ok
            if (new == ok).all():
                return ok
            ok = new

    def args(self, g, plain, y0):
        return (g, y0, self.f, self.b, self.ks * plain, self.kback, self.kd, self.recycle, self.Si, self.Sk, self.Sb, self.Di, self.Dk)

    def run(self, T, W, g, plain, t, y0=Y0, rtol=1e-8, even=False):
        """Letters in all forms T, waste W -> the same after time t. even: both hands are kept exactly equal."""
        a = self.args(g, float(plain), y0)
        h = len(self.aa) // 2

        def rhs(_, y):
            return slow(y, *a)

        def rhs_even(_, y):
            m = (y[:h] + y[h:2 * h]) / 2
            return rhs(_, np.concatenate((m, m, y[-1:])))
        f = rhs_even if even else rhs
        r = solve_ivp(f, (0, t), np.append(T, W), method='LSODA', rtol=rtol, atol=1e-14, t_eval=[t])
        assert r.success, r.message
        return np.maximum(r.y[:-1, -1], 0), max(r.y[-1, -1], 0)

    def free(self, T, g):
        s, a2, a3 = split(T.sum(), g, self.f, self.b)
        return T * (s / max(T.sum(), 1e-300)), a2, a3

    def holds(self, T, W, g, plain=0.0, y0=Y0, even=False):
        """Does the set keep itself at flow g? Returns the settled state or None if it is washed out.
        Letters can squeeze each other out very slowly, so a state counts as settled only if it is still the same after another 10,000 turnovers.
        Some sets never settle but swing for ever (close to the threshold). After 14,000 turnovers such a set counts as holding (after 4,400 once it has
        happened five times in the same set); self.unsettled counts these runs."""
        calm = False
        for c in (30, 100, 300, 1000, 3000, 10000)[:6 if self.unsettled < 5 else 5]:
            T1, W1 = self.run(T, W, g, plain, (10000 if calm else c) / g, y0, even=even)
            if T1.sum() < 1e-6 * y0 or (not plain and T1.sum() < 1e-3 * y0):           # so little cannot come back by itself: a chain of three needs three meetings
                return None
            same = np.abs(T1 - T).sum() < 1e-6 * T1.sum()
            T, W = T1, W1
            if same and calm:
                return T, W
            calm = same
        self.unsettled += 1
        return T, W


@njit(cache=True)
def split(T, g, f, b):
    """Total of all letters in all chains -> sum of the free letters s, and the factors a2, a3."""
    s = T
    for _ in range(200):
        u = 2 * f * g / (2 * b + g)
        a2 = f / (b + g + u * s)
        a3 = 2 * f * a2 / (2 * b + g)
        da2 = -a2 * u / (b + g + u * s)
        da3 = 2 * f * da2 / (2 * b + g)
        v = s + 2 * a2 * s * s + 3 * a3 * s ** 3 - T
        dv = 1 + 4 * a2 * s + 2 * da2 * s * s + 9 * a3 * s * s + 3 * da3 * s ** 3
        new = s - v / dv
        if new <= 0:
            new = s / 2
        if abs(new - s) <= 1e-15 * max(s, 1e-300):
            s = new
            break
        s = new
    a2 = f / (b + g + 2 * f * g / (2 * b + g) * s)
    return s, a2, 2 * f * a2 / (2 * b + g)


@njit(cache=True)
def slow(y, g, y0, f, b, ks, kback, kd, recycle, Si, Sk, Sb, Di, Dk):
    """Change of every letter counted in all its forms (ligation does not change that), and of waste. Food is the rest."""
    n = y.size - 1
    T = np.maximum(y[:n], 0.0)
    W = max(y[n], 0.0)
    tot = T.sum()
    F = max(y0 - tot - W, 0.0)
    s, a2, a3 = split(tot, g, f, b)
    a = T * (s / tot) if tot > 0 else T
    dy = np.empty(n + 1)
    lost = 0.0
    for i in range(n):
        d = kd[i] * a[i]
        dy[i] = ks[i] * F - kback[i] * a[i] - d - g * T[i]
        lost += d
    for j in range(Sk.size):
        p = a3 * a[Si[j, 1]] * a[Si[j, 2]] * a[Si[j, 3]]
        dy[Si[j, 0]] += p * (Sk[j] * F - Sb[j] * a[Si[j, 0]])
    for j in range(Dk.size):
        d = a3 * a[Di[j, 1]] * a[Di[j, 2]] * a[Di[j, 3]] * Dk[j] * a[Di[j, 0]]
        dy[Di[j, 0]] -= d
        lost += d
    dy[n] = lost - recycle * W - g * W
    return dy
