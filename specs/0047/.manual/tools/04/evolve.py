"""Three weak scores on one kind of molecule: do specialists appear, and in which order?

A molecule is a chain that can exist in two forms, 0 and 1 (think of a strand and its second copy, or of two materials). The rules are exactly the same for both forms.
It carries six numbers between 0 and 1, all inherited: what it can do in form 0 and in form 1 as a
    tape t      how readily it is used as a tape
    copier c    how well it makes, from a tape, another molecule of the SAME form as the tape
    builder r   how well it makes, from a tape, the molecule in the OTHER form
Trade-off in each form: t^beta + c^beta + r^beta <= 1 (beta = 1: a straight exchange; large: none; below 1: strong).

Per unit of time (S = share of the material that is free food; every molecule is one unit of it, the total M is fixed):
    chance      food -> random chain in the soup           rate sigma per unit; each score is a0 u^(-1/3): tenfold better is 1000 times rarer (10 bits per tenfold)
    decay       rate d for every molecule
    unhelped    a free chain is copied without any helper  rate k0 S for every chain (rule 'any') or k0 t S (rule 'tape': good tapes are also copied better without help);
                the copy has the same form (flip = 0) or the other one, as a real strand would (flip = 1)
    meeting     only inside compartments (boxes = 0: anywhere, as in one compartment of size M): machine i, tape j, each pair at rate t_j (c_i + r_i) / V
                both are then locked until the new molecule is finished, at rate S, so the work takes longer when food is scarce: 17 to 20 units of time in a full soup, against a life of 1 / d = 50
                (busy = 0: control, the new molecule is there at once, with chance S)
    mutation    each score of the new molecule changes with chance m by up to +-step
Compartments: split at V molecules, content shared out at random, pairs at work stay together. They burst at rate burst; the content goes back into the soup (back = 1) or is lost (back = 0).
New ones form by enclosing about V/10 molecules of the soup, so that a soup molecule is enclosed at rate take.

What is reported:
    from the jobs really done    how many per form as tape, copier, builder. split = | share of form 0 in all tape jobs - its share in all machine jobs |: 0 = both forms do both, 1 = one is the tape, the other the machine
    from the inherited scores    overlap(a, b) = sum over the molecules of a compartment of the smaller of their two shares in the whole ability a and the whole ability b:
                                 1 = the same molecules are good at both, 0 = different ones; random chains from the soup give about 0.8"""
import json
import sys
import time
from concurrent.futures import ProcessPoolExecutor, as_completed
import numpy as np
from numba import njit


@njit(cache=True)
def fit(g, beta):
    for f in (0, 3):
        s = 0.0
        for q in range(3):
            s += g[f + q] ** beta
        if s > 1.0:
            z = s ** (-1.0 / beta)
            for q in range(3):
                g[f + q] *= z


@njit(cache=True)
def run(seed, M, V, beta, m, step, d, k0, sigma, a0, burst, back, take, T, samples, boxes, use_c, use_r, seeded, busy, rule, flip):
    np.random.seed(seed)
    dt = 0.25
    Cmax = int(8 * M / V) + 50
    gene = np.zeros((M, 6), np.float32)
    form = np.zeros(M, np.int8)
    cell = np.full(M, -2, np.int32)                                             # -2 food, -1 soup, otherwise the number of the compartment
    pos = np.zeros(M, np.int32)
    mate = np.full(M, -1, np.int32)
    role = np.zeros(M, np.int8)                                                 # 1 copying, 2 building, 3 tape
    lst = np.full((Cmax, V + 2), -1, np.int32)
    size = np.zeros(Cmax, np.int32)
    soup = np.zeros(M, np.int32)
    ns = 0
    food = np.arange(M).astype(np.int32)
    nf = M
    act = np.zeros(Cmax, np.int32)                                              # compartments in use
    apos = np.zeros(Cmax, np.int32)
    na = 0
    fre = np.arange(Cmax).astype(np.int32)
    nfre = Cmax
    out = np.zeros((samples, 32))
    jobs = np.zeros((3, 2))                                                     # tape, copying, building jobs that were finished since the last sample, by the form of the molecule that did them
    ev = np.zeros(6)                                                            # events since the last sample: copies by machines, buildings, by itself, splits, bursts, compartments formed
    steps = int(T / dt)
    every = max(steps // samples, 1)
    tmp = np.zeros(6, np.float32)
    if seeded != 0:                                                             # start with compartments that are already half full of one given molecule (or of a ready team)
        nc = int(0.5 * M / V)
        for q in range(nc):
            if boxes:
                c = fre[nfre - 1]; nfre -= 1
                act[na] = c; apos[c] = na; na += 1
            for _ in range(V // 2):
                nf -= 1; i = food[nf]
                for j in range(6):
                    gene[i, j] = abs(seeded)
                if seeded < 0:                                                  # a ready team: every molecule is a pure tape in form 0; half of the lines are pure copiers in form 1, half pure builders
                    for j in range(6):
                        gene[i, j] = 0.01
                    gene[i, 0] = gene[i, 4 + np.random.randint(2)] = -seeded
                if not use_c:
                    gene[i, 1] = gene[i, 4] = 0
                if not use_r:
                    gene[i, 2] = gene[i, 5] = 0
                fit(gene[i], beta)
                form[i] = np.random.randint(2)
                if boxes:
                    cell[i] = c; pos[i] = size[c]; lst[c, size[c]] = i; size[c] += 1
                else:
                    cell[i] = -1; pos[i] = ns; soup[ns] = i; ns += 1
    for st in range(steps):
        for _ in range(M):
            i = np.random.randint(M)
            c = cell[i]
            S = nf / M
            if c == -2:
                if sigma > 0 and np.random.random() < sigma * dt:
                    # chance: which unit of food it is does not matter, so take the last one of the list
                    nf -= 1; i = food[nf]
                    for j in range(6):
                        gene[i, j] = min(1.0, a0 * (1 - np.random.random()) ** (-1 / 3))
                    if not use_c:
                        gene[i, 1] = gene[i, 4] = 0
                    if not use_r:
                        gene[i, 2] = gene[i, 5] = 0
                    fit(gene[i], beta)
                    form[i] = np.random.randint(2)
                    mate[i] = -1; role[i] = 0
                    cell[i] = -1; pos[i] = ns; soup[ns] = i; ns += 1
                continue
            u = np.random.random()
            if u < d * dt:                                                      # decay
                if mate[i] >= 0:
                    j = mate[i]; mate[j] = -1; role[j] = 0; mate[i] = -1; role[i] = 0
                if c == -1:
                    ns -= 1; j = soup[ns]; soup[pos[i]] = j; pos[j] = pos[i]
                else:
                    size[c] -= 1; j = lst[c, size[c]]; lst[c, pos[i]] = j; pos[j] = pos[i]
                    if size[c] == 0:
                        na -= 1; e = act[na]; act[apos[c]] = e; apos[e] = apos[c]; fre[nfre] = c; nfre += 1
                cell[i] = -2; food[nf] = i; nf += 1
                continue
            u -= d * dt
            f = form[i]
            made = -1
            if role[i] == 0:
                t = gene[i, 3 * f]
                if u < k0 * (1.0 if rule else t) * S * dt:                      # copied without a helper
                    made, tape, newform = 0, i, 1 - f if flip else f
                elif c >= 0 or not boxes:
                    n = size[c] if c >= 0 else ns
                    if n < 2:
                        continue
                    j = lst[c, np.random.randint(n)] if c >= 0 else soup[np.random.randint(n)]
                    if j == i or role[j] != 0:
                        continue
                    cc, rr = gene[i, 3 * f + 1], gene[i, 3 * f + 2]
                    if np.random.random() < gene[j, 3 * form[j]] * (cc + rr) * n / (V if c >= 0 else M) * dt:
                        job = 1 if np.random.random() * (cc + rr) < cc else 2
                        if busy:
                            mate[i] = j; mate[j] = i; role[j] = 3; role[i] = job
                            continue
                        if np.random.random() >= S:                             # control: the work takes no time
                            continue
                        made, tape, newform = job, j, form[j] if job == 1 else 1 - form[j]
                    else:
                        continue
                else:
                    continue
            elif role[i] < 3:
                if u < S * dt:
                    tape = mate[i]
                    newform = form[tape] if role[i] == 1 else 1 - form[tape]
                    made = role[i]
                    mate[tape] = -1; role[tape] = 0; mate[i] = -1; role[i] = 0
                else:
                    continue
            else:
                continue
            if nf == 0:
                continue
            ev[2 if made == 0 else made - 1] += 1
            if made > 0:
                jobs[0, form[tape]] += 1
                jobs[made, f] += 1
            nf -= 1; x = food[nf]                                               # the new molecule
            for q in range(6):
                v = gene[tape, q]
                if np.random.random() < m:
                    v = min(1.0, max(0.0, v + step * (2 * np.random.random() - 1)))
                gene[x, q] = v
            if not use_c:
                gene[x, 1] = gene[x, 4] = 0
            if not use_r:
                gene[x, 2] = gene[x, 5] = 0
            fit(gene[x], beta)
            form[x] = newform; mate[x] = -1; role[x] = 0
            if c == -1:
                cell[x] = -1; pos[x] = ns; soup[ns] = x; ns += 1
                continue
            cell[x] = c; pos[x] = size[c]; lst[c, size[c]] = x; size[c] += 1
            if size[c] >= V:                                                    # split; pairs at work stay together
                if nfre == 0:
                    raise ValueError('no room for another compartment')
                ev[3] += 1
                e = fre[nfre - 1]; nfre -= 1
                act[na] = e; apos[e] = na; na += 1; size[e] = 0
                n = size[c]
                for q in range(n):
                    tmpi = lst[c, q]
                    if mate[tmpi] < 0 or tmpi < mate[tmpi]:
                        if np.random.random() < 0.5:
                            cell[tmpi] = e
                            if mate[tmpi] >= 0:
                                cell[mate[tmpi]] = e
                w = 0
                for q in range(n):
                    tmpi = lst[c, q]
                    if cell[tmpi] == e:
                        lst[e, size[e]] = tmpi; pos[tmpi] = size[e]; size[e] += 1
                    else:
                        lst[c, w] = tmpi; pos[tmpi] = w; w += 1
                size[c] = w
                for e2 in (c, e):
                    if size[e2] == 0:
                        na -= 1; e3 = act[na]; act[apos[e2]] = e3; apos[e3] = apos[e2]; fre[nfre] = e2; nfre += 1
        if boxes:
            if burst > 0:
                q = 0
                while q < na:
                    if np.random.random() < burst * dt:
                        c = act[q]
                        ev[4] += 1
                        for w in range(size[c]):
                            i = lst[c, w]
                            mate[i] = -1; role[i] = 0
                            if back:
                                cell[i] = -1; pos[i] = ns; soup[ns] = i; ns += 1
                            else:
                                cell[i] = -2; food[nf] = i; nf += 1
                        size[c] = 0
                        na -= 1; e = act[na]; act[q] = e; apos[e] = q; fre[nfre] = c; nfre += 1
                    else:
                        q += 1
            m0 = max(V // 10, 2)
            for _ in range(np.random.poisson(take * ns / m0 * dt)):
                n = min(1 + np.random.poisson(m0 - 1), ns, V - 1)
                if n < 1 or nfre == 0:
                    break
                ev[5] += 1
                c = fre[nfre - 1]; nfre -= 1
                act[na] = c; apos[c] = na; na += 1; size[c] = 0
                for _ in range(n):
                    i = soup[np.random.randint(ns)]
                    ns -= 1; j = soup[ns]; soup[pos[i]] = j; pos[j] = pos[i]
                    cell[i] = c; pos[i] = size[c]; lst[c, size[c]] = i; size[c] += 1
        if (st + 1) % every == 0 and (st + 1) // every <= samples:
            o = out[(st + 1) // every - 1]
            o[0] = (st + 1) * dt; o[1] = 1 - nf / M; o[2] = ns / M; o[3] = na
            for q in range(6):
                o[4 + q] = ev[q] / (every * dt) / M
                ev[q] = 0
            for q in range(3):
                for f in (0, 1):
                    o[26 + 2 * q + f] = jobs[q, f] / (every * dt) / M
                    jobs[q, f] = 0
            cnt = np.zeros(2)
            for q in range(M):
                if cell[q] >= 0 or (cell[q] == -1 and not boxes):
                    cnt[form[q]] += 1
                    for j in range(3):
                        o[10 + 3 * form[q] + j] += gene[q, 3 * form[q] + j]
            for f in (0, 1):
                for j in range(3):
                    if cnt[f] > 0:
                        o[10 + 3 * f + j] /= cnt[f]
            o[16], o[17] = cnt[0] / M, cnt[1] / M
            # overlaps, averaged over the compartments with their size as weight
            W = 0.0
            lean = np.zeros((3, 2))
            for a in range(na if boxes else 1):
                c = act[a]
                n = size[c] if boxes else ns
                if n < 2:
                    continue
                s = np.zeros(3)
                for q in range(n):
                    i = lst[c, q] if boxes else soup[q]
                    for j in range(3):
                        s[j] += gene[i, 3 * form[i] + j]
                        lean[j, form[i]] += gene[i, 3 * form[i] + j]
                if s.min() <= 0:
                    for j in range(3):
                        s[j] = max(s[j], 1e-30)
                for q in range(n):
                    i = lst[c, q] if boxes else soup[q]
                    f = 3 * form[i]
                    a1, a2, a3 = gene[i, f] / s[0], gene[i, f + 1] / s[1], gene[i, f + 2] / s[2]
                    o[18] += n * min(a1, a2); o[19] += n * min(a1, a3); o[20] += n * min(a2, a3)
                W += n
            if W > 0:
                o[18] /= W; o[19] /= W; o[20] /= W
            for j in range(3):
                o[21 + j] = abs(lean[j, 0] - lean[j, 1]) / max(lean[j].sum(), 1e-30)
            # in which form does each piece of work sit: +1 form 0, -1 form 1, weighted; same sign for tape and machine = same molecules
            o[24] = (lean[0, 0] - lean[0, 1]) / max(lean[0].sum(), 1e-30)
            o[25] = (lean[1, 0] + lean[2, 0] - lean[1, 1] - lean[2, 1]) / max(lean[1].sum() + lean[2].sum(), 1e-30)
    return out


COLS = ['time', 'filled', 'soup', 'boxes', 'copied', 'built', 'by itself', 'splits', 'bursts', 'formed', 't0', 'c0', 'r0', 't1', 'c1', 'r1', 'n0', 'n1', 'tape-copier', 'tape-builder', 'copier-builder', 'lean t', 'lean c', 'lean r', 'side t', 'side machine', 'tape jobs 0', 'tape jobs 1', 'copy jobs 0', 'copy jobs 1', 'build jobs 0', 'build jobs 1']
BASE = dict(V=300, cells=60, beta=20.0, m=0.05, step=0.1, d=0.02, k0=0.0, sigma=1e-4, a0=0.01, burst=0.0, back=1, take=0.05, T=40000.0, samples=200, boxes=1, use_c=1, use_r=1, seeded=0.0, busy=1, rule=1, flip=0, seed=1)


def go(p):
    p = {**BASE, **p}
    t = time.time()
    o = run(p['seed'], int(p['cells'] * p['V']), p['V'], p['beta'], p['m'], p['step'], p['d'], p['k0'], p['sigma'], p['a0'], p['burst'], p['back'], p['take'], p['T'], p['samples'], p['boxes'], p['use_c'], p['use_r'], p['seeded'], p['busy'], p['rule'], p['flip'])
    return dict(p=p, sec=round(time.time() - t, 1), out=np.round(o, 5).tolist())


def batch(todo, procs, path):
    res = []
    with ProcessPoolExecutor(min(procs, len(todo))) as ex:
        for f in as_completed([ex.submit(go, p) for p in todo]):
            res.append(f.result())
            print(len(res), 'of', len(todo), res[-1]['sec'], flush=True)
            if len(res) % 20 == 0 or len(res) == len(todo):
                json.dump(res, open(path, 'w'))
    return res


def plan(which):
    """The runs of 006, section 6. 24,000 units of material, 48,000 for V = 800 so that there are at least 60 compartments. Every run has its own random numbers."""
    cells = lambda V: max(60, 24000 // V)                                       # noqa: E731
    c = dict(k0=0.05, sigma=1e-3, T=40000.0, samples=200)
    todo, Vs = [], (50, 100, 200, 400, 800)
    if which == 'main':
        todo += [dict(tag='main', beta=b, V=V, cells=cells(V), flip=f, **c) for b in (.4, .6, 1.0, 2.0, 20.0) for V in Vs for f in (0, 1) for _ in range(4)]
        todo += [dict(tag='burst', beta=.6, V=V, cells=cells(V), burst=x, back=k, **c) for V in (100, 400) for x in (.002, .005, .01, .02) for k in (1, 0) for _ in range(4)]
        todo += [dict(tag='no compartments', beta=b, V=100, cells=240, boxes=0, seeded=s, **c) for b in (.6, 1.0, 20.0) for s in (0.0, .9) for _ in range(3)]
    if which == 'long':                                                         # four times longer, where copier and builder can separate
        todo += [dict(tag='long', beta=.4, V=V, cells=cells(V), flip=f, **{**c, 'T': 160000.0, 'samples': 400}) for V in (100, 200, 400) for f in (0, 1) for _ in range(4)]
    if which == 'rule':                                                         # good tapes are also copied better without help
        todo += [dict(tag='rule tape', rule=0, beta=b, V=100, cells=240, flip=f, **c) for b in (.6, 1.0, 20.0) for f in (0, 1) for _ in range(8)]
        todo += [dict(tag='no unhelped copying', beta=b, V=V, cells=cells(V), **{**c, 'k0': 0.0}) for b in (.6, 1.0, 20.0) for V in (100, 400) for _ in range(3)]
    if which == 'team':                                                         # a ready team: tape, copier and builder on separate lines. The trade-off allows scores of 0.49 at beta 0.4, 0.81 at 0.6, 0.9 at 1
        todo += [dict(tag='ready team', seeded=-.9, beta=b, V=V, cells=cells(V), **c) for b in (.4, .6, 1.0) for V in Vs for _ in range(4)]
    if which == 'control':                                                      # one kind of work, as in Takeuchi, Hogeweg, Kaneko 2017
        todo += [dict(tag='control', use_c=0, seeded=.9, sigma=0.0, k0=0.0, V=V, busy=y, T=40000.0) for V in (50, 100, 200, 400, 800) for y in (1, 0) for _ in range(3)]
    for i, p in enumerate(todo):
        p['seed'] = 1000 * ('main', 'rule', 'team', 'control', 'long').index(which) + i + 1
    return sorted(todo, key=lambda p: -p['V'] * p.get('cells', 60) * p['T'])


if __name__ == '__main__':                                                      # evolve.py <main | long | rule | team | control> <out.json> <processes>
    batch(plan(sys.argv[1]), int(sys.argv[3]), sys.argv[2])
