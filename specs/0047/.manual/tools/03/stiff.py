"""Full equations of a CLM set in a flow, integrated implicitly. Needed for the sets with activated catalysts: their rates span six orders of magnitude, and catalysts change there, so the reduction of soup.py does not hold.
The implicit steps use the structure: chains of three letters only meet shorter chains, so they are eliminated one by one, and what is left is a system of a few thousand."""
import numpy as np
from numba import njit
from scipy.sparse import csc_matrix, csr_matrix, identity
from scipy.sparse.linalg import splu
from clmset import Full, _rhs


@njit(cache=True)
def _triplets(x, k, inputs, ptr, who, change, val):
    c = 0
    for j in range(k.size):
        m = 0
        while m < 4 and inputs[j, m] >= 0:
            m += 1
        for q in range(m):
            v = k[j]
            for p in range(m):
                if p != q:
                    v *= x[inputs[j, p]]
            for e in range(ptr[j], ptr[j + 1]):
                val[c] = change[e] * v
                c += 1
    return val


@njit(cache=True)
def _pattern(k, inputs, ptr, who, count):
    row, col = np.empty(count, np.int64), np.empty(count, np.int64)
    c = 0
    for j in range(k.size):
        for q in range(4):
            if inputs[j, q] < 0:
                break
            for e in range(ptr[j], ptr[j + 1]):
                row[c], col[c] = who[e], inputs[j, q]
                c += 1
    return row, col


class Flow:
    def __init__(self, path, plain_synthesis, y0=10.0):
        f = Full(path, plain_synthesis=plain_synthesis)
        self.full, self.y0 = f, y0
        self.p = (f.k, f.inputs, f.ptr, f.who, f.change)
        self.n = len(f.names)
        self.inflow = np.zeros(self.n)
        self.inflow[0] = y0
        m = (f.inputs >= 0).sum(1)
        count = int((m * np.diff(f.ptr)).sum())
        row, col = _pattern(f.k, f.inputs, f.ptr, f.who, count)
        self.val = np.empty(count)
        special = {i for i, s in enumerate(f.names) if len(s) == 3 and '*' not in s and s not in ('food',)}
        # trimers that are catalysts or get activated stay in the small system; all others only meet the two shorter chains on either side
        used = {f.index[s] for r in f.d['reactions'] for s in r[1] + r[2] if s in f.index}
        tri = np.array(sorted(special - used), np.int64)
        keep = np.array(sorted(set(range(self.n)) - set(tri.tolist())), np.int64)
        self.tri, self.keep = tri, keep
        place = np.empty(self.n, np.int64)
        place[keep] = np.arange(keep.size)
        place[tri] = np.arange(tri.size)
        is_tri = np.zeros(self.n, bool)
        is_tri[tri] = True

        def block(rt, ct):
            sel = np.nonzero((is_tri[row] == rt) & (is_tri[col] == ct))[0]
            r, c = place[row[sel]], place[col[sel]]
            shape = (tri.size if rt else keep.size, tri.size if ct else keep.size)
            key = r * shape[1] + c
            u, inv = np.unique(key, return_inverse=True)
            return sel, inv, u // shape[1], u % shape[1], shape, u.size
        self.KK, self.KT, self.TK, self.TT = block(False, False), block(False, True), block(True, False), block(True, True)
        assert (self.TT[2] == self.TT[3]).all()                                 # the trimers that are eliminated do not act on each other

    def rhs(self, x, g):
        return _rhs(x, *self.p) + g * (self.inflow - x)

    def _block(self, b):
        sel, inv, r, c, shape, size = b
        return csr_matrix((np.bincount(inv, self.val[sel], size), (r, c)), shape)

    def solver(self, x, g, h):
        """Returns a function that solves (1 - h J) y = r, with J at x and flow g."""
        _triplets(x, *self.p, self.val)
        d = np.zeros(self.tri.size)
        sel, inv, r, _, _, size = self.TT
        d[r] = np.bincount(inv, self.val[sel], size)
        d = 1 + h * g - h * d
        KT, TK = self._block(self.KT) * (-h), self._block(self.TK) * (-h)
        S = identity(self.keep.size) * (1 + h * g) - self._block(self.KK) * h - KT @ csr_matrix((1 / d, (np.arange(d.size), np.arange(d.size)))) @ TK
        lu = splu(csc_matrix(S), permc_spec='MMD_AT_PLUS_A')

        def solve(b):
            bt = b[self.tri] / d
            y = np.empty_like(b)
            y[self.keep] = lu.solve(b[self.keep] - KT @ bt)
            y[self.tri] = bt - (TK @ y[self.keep]) / d
            return y
        return solve

    def run(self, x, g, t_end, tol=3e-3, h=None, settle=0.0, kill=1e-6, most=500):
        """Rosenbrock method ROS2 with step control (the error is the distance to its first-order part). The way there is only rough at this tolerance; the end state is not affected by it. Stops early when the state no longer changes (settle: relative change per 1/g) or when the letters are gone (kill). After `most` steps it gives up and sets self.cut."""
        gam = 1 + 1 / np.sqrt(2.0)
        t, h = 0.0, h or 1e-3 / g
        steps = 0
        self.cut = False
        while t < t_end * (1 - 1e-12):
            if steps >= most:                                                   # swings or crawls; the caller is told
                self.cut = True
                break
            h = min(h, t_end - t)
            try:
                solve = self.solver(x, g, gam * h)
            except RuntimeError:
                h /= 4
                continue
            k1 = solve(self.rhs(x, g))
            k2 = solve(self.rhs(np.maximum(x + h * k1, 0), g) - 2 * k1)
            y = x + 1.5 * h * k1 + 0.5 * h * k2
            e = np.abs(y - (x + h * k1)) @ self.full.atoms / (tol * self.y0)
            low = -np.minimum(y, 0) @ self.full.atoms / (tol * self.y0)
            e = max(e, 10 * low)
            steps += 1
            if e <= 1:
                t += h
                y = np.maximum(y, 0)
                speed = np.abs(y - x) @ self.full.atoms / (h * g * self.y0)
                x = y
                made = self.y0 - x[0] - x[1]
                if made < kill * self.y0 or (settle and speed < settle and h * g > 0.5):
                    break
            h *= min(5.0, max(0.1, 0.9 / np.sqrt(max(e, 1e-10))))
        self.steps = steps
        return x
