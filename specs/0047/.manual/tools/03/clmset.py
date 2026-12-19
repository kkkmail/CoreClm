"""Reads a CLM reaction set written by export_sets.fsx and turns it into arrays.
Full form: every substance and every reaction, as CLM itself integrates them (mass action; a catalyst stands on both sides)."""
import json
import numpy as np
from numba import njit


def letters(n):
    """Names in CLM's order: left-handed capitals, then right-handed small letters. Only up to 25 letters, where a name is one character."""
    assert n <= 25
    c = [chr(65 + i) for i in range(n)]
    return c + [x.lower() for x in c]


class Full:
    """All substances of the set. Reactions are stored one way each: rate, up to 4 inputs, and the net change of every substance."""

    def __init__(self, path, plain_synthesis=True):
        d = json.load(open(path, encoding='utf-8'))
        self.d = d
        aa = letters(d['n'])
        pep = []
        level = aa
        for _ in range(2, d['m'] + 1):
            level = [p + a for p in level for a in aa]
            pep += level
        self.letters = aa
        self.peptides = pep
        extra = sorted({s for r in d['reactions'] for s in r[1] + r[2]} - {'food', 'waste'} - set(aa) - set(pep))
        self.names = ['food', 'waste'] + aa + pep + extra                       # extra: sugars and activated peptides that take part in something
        self.index = {s: i for i, s in enumerate(self.names)}
        self.atoms = np.array([1.0] * 2 + [len(s) for s in aa + pep] + [1.0 if '*' not in s else len(s) - 1.0 for s in extra])
        k, inp, net, kind = [], [], [], []

        def add(name, i, o, rate):
            if rate is None:
                return
            if name == 'synthesis' and not plain_synthesis and i == ['food']:
                return
            change = {}
            for s in i:
                change[s] = change.get(s, 0) - 1
            for s in o:
                change[s] = change.get(s, 0) + 1
            k.append(rate)
            inp.append([self.index[s] for s in i])
            net.append([(self.index[s], c) for s, c in change.items() if c])
            kind.append(name)

        for name, i, o, f, b in d['reactions']:
            add(name, i, o, f)
            add(name, o, i, b)
        if d['ligation']:
            f, b = d['ligation']
            count = 0
            for s in pep:
                for cut in range(1, len(s)):
                    add('ligation', [s[:cut], s[cut:]], [s], f)
                    add('ligation', [s], [s[:cut], s[cut:]], b)
                    count += 1
            assert count == d['ligations'], (count, d['ligations'])
        self.kind = np.array(kind)
        self.k = np.array(k, float)
        self.inputs = np.full((len(k), 4), -1, np.int64)
        for j, i in enumerate(inp):
            self.inputs[j, :len(i)] = i
        self.ptr = np.concatenate(([0], np.cumsum([len(v) for v in net]))).astype(np.int64)
        self.who = np.array([i for v in net for i, _ in v], np.int64)
        self.change = np.array([c for v in net for _, c in v], float)

    def rates(self, x):
        return _rhs(x, self.k, self.inputs, self.ptr, self.who, self.change)


@njit(cache=True)
def _rhs(x, k, inputs, ptr, who, change):
    y = np.zeros(x.size)
    for j in range(k.size):
        v = k[j]
        for q in range(4):
            i = inputs[j, q]
            if i < 0:
                break
            v *= x[i]
        if v != 0.0:
            for q in range(ptr[j], ptr[j + 1]):
                y[who[q]] += change[q] * v
    return y
