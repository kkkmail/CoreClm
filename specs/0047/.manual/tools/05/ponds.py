"""Runs many ponds (pond.py). Usage: ponds.py <select, pool, start, wall, big, story or again> <folder with the sets> <states.json> <k0.json of round 3> <processes> <out.json> [<set name> ...]

select  sets whose states grow at rates that differ by more than 1% (wall P = 1), 60 compartments (40 of 100,000 molecules), no soup, 30 splittings per compartment.
        Starts: "even" = all states equally often; "rare" = 10% in the fastest state, the rest in the slowest; "food" = pure food inside, so every compartment finds its state by chance.
        Rules: "compete"; "alone" = no competition; "reverse" = the faster ones are at a disadvantage.
pool    the same sets, with a soup twice as large as all compartments at the start. It is diluted so fast (1.3 times the largest flow at which any of the states holds in an open
        soup) that it cannot hold a state itself. x = share of compartments that split instead of bursting.
        Starts: all compartments in the fastest or in the slowest state, or 20% or 50% in the fastest.
start   sets that stay at flows at which they do not start (round 3). The soup starts poor, compartments are formed from it. After 60 turnovers the compartments are taken away and the soup goes on
        for 30 turnovers: it has started for good if it still has
        more than half of the organic content of the rich state ("after" against "rich").
big     the start test with a soup ten times larger: 10 of its cases, 2 repeats with 10 million molecules and 6 with one million; needs start.json in the working folder.
story   everything in one run: the sets of "select" that have a flow at which the soup cannot start alone. Poor soup of 4.35 million molecules, 30 compartments of 30,000 formed from it (30% of the
        volume), all split (x = 1) or all burst and form anew (x = 0), or all split but without competition: one half of every split bursts, until every compartment has split or formed 30 times or 200 units of time are over; then 30 turnovers without compartments.
again   repeats of story with other random numbers: 4 more with all split, 2 more of each of the other two.
wall    the same as "start" with slower and faster walls, P = 0.3 and 3, for compartments of 3000 molecules with 10% of the volume that split."""
import json
import os
import sys
import time
import traceback
from concurrent.futures import ProcessPoolExecutor, as_completed
import numpy as np
from box import Set, Y0
from k0 import climb
from lines import which
from pond import Pond
from states import start as begin_state

P = 1.0


def shares(q, states, boxes):
    return np.bincount([which(q, states, *b.content(), P) for b in boxes], minlength=len(states) + 1).tolist()


def fast_slow(states):
    r = [s['rate'] for s in states]
    return int(np.argmax(r)), int(np.argmin(r))


def filled(q, s, N, rng):
    return q.new(4 * N).fill(s['T'], s['W'], s['rate'], N, rng)


def select(path, name, states, N, M, begin, rule, seed, gens=30):
    q, rng = Set(path), np.random.default_rng(seed)
    hi, lo = fast_slow(states)
    if begin == 'food':
        first, boxes = [-1] * M, [q.new(4 * N).fill(np.zeros(q.n), 0.0, 1.0, N, rng) for _ in range(M)]
    else:
        first = [i % len(states) for i in range(M)] if begin == 'even' else [hi if i < M // 10 else lo for i in range(M)]
        boxes = [filled(q, states[k], N, rng) for k in first]
    p = Pond(q, boxes, N, P, 1.0, rng, compete=rule != 'alone', reverse=rule == 'reverse', origin=first)
    course, marks = [(0.0, 0, shares(q, states, boxes))], [3, 10, 20, gens]
    while marks and p.time < 40 * gens / P:
        p.step()
        if p.splits >= marks[0] * M:
            marks.pop(0)
            course.append((round(p.time, 1), p.splits, shares(q, states, p.boxes)))
    return dict(course=course, origin=np.bincount(np.array(p.origin) + 1, minlength=len(states) + 1).tolist())


def pool(path, name, states, N, M, begin, x, flow, seed, gens=15):
    """begin: share of compartments that start in the fastest state, the others in the slowest. The soup starts as a mixture of both in the same shares."""
    q, rng = Set(path), np.random.default_rng(seed)
    hi, lo = fast_slow(states)
    first = [hi if i < round(begin * M) else lo for i in range(M)]
    boxes = [filled(q, states[k], N, rng) for k in first]
    Ns, top = 2 * N * M, 0.0
    for s in states:                                                            # largest flow at which a state holds in the open soup, food trickle on
        v = q.holds(np.array(s['T']), s['W'], .7 * s['rate'], plain=1.0)
        top = max(top, climb(q, *v, .7 * s['rate'], plain=1.0)[0])
    g = flow * top
    T, W = q.run(np.zeros(q.n), 0.0, g, 1.0, 300 / g)                           # the soup as it is without compartments
    soup = q.new(2 * Ns).fill(T, W, g, Ns, rng)
    p = Pond(q, boxes, N, P, x, rng, soup=soup, g=g, origin=first)
    course, marks = [(0.0, 0, 0, shares(q, states, boxes), 0.0)], [1, 3, 7, gens]
    while marks and p.time < 40 * gens / P:
        p.step()
        if p.splits + p.formed >= marks[0] * M:
            marks.pop(0)
            course.append((round(p.time, 1), p.splits, p.formed, shares(q, states, p.boxes), round(p.organic()[0], 4)))
    return dict(course=course, g=g, soup=which(q, states, *p.soup.content(), P), poor=float(T.sum() / Y0))


def start(path, name, known, flow, g, phi, N, x, leak, lost, Ns, wall, seed):
    q, rng = Set(path), np.random.default_rng(seed)
    T, W = q.run(np.zeros(q.n), 0.0, g, 1.0, 300 / g)
    tries = [(np.array(known[0]), known[1])] + [begin_state(q, np.random.default_rng(1), q.members(), k) for k in range(8)]
    rich = max(q.holds(*v, g, plain=1.0)[0].sum() for v in tries)               # the richest soup found at this flow; known: the state of round 3
    M = int(round(phi * Ns / (1.45 * N)))                                       # a growing compartment holds 1.45 N on average
    soup = q.new(2 * Ns).fill(T, W, g, Ns, rng)
    p = Pond(q, [q.new(4 * N) for _ in range(M)], N, wall, x, rng, soup=soup, g=g, leak=leak, lost=lost)
    p.level()
    for i in range(M):
        p.form(i)
    p.level()
    course = []                                                                 # organic share of the soup and of the compartments, every 5 turnovers
    while p.time < 60 / g:
        p.step()
        if p.time * g / 5 >= len(course) + 1:
            course.append([round(v, 4) for v in p.organic()])
    p.boxes, p.origin, p.time = [], [], 0.0
    while p.time < 30 / g:
        p.step()
    return dict(poor=float(T.sum() / Y0), rich=float(rich / Y0), M=M, course=course, after=p.organic()[0])


def story(path, name, states, g, N, M, x, Ns, compete, seed, gens=30):
    q, rng = Set(path), np.random.default_rng(seed)
    T, W = q.run(np.zeros(q.n), 0.0, g, 1.0, 300 / g)
    p = Pond(q, [q.new(4 * N) for _ in range(M)], N, P, x, rng, soup=q.new(2 * Ns).fill(T, W, g, Ns, rng), g=g, compete=compete)
    p.level()
    for i in range(M):
        p.form(i)
    p.level()
    p.formed = 0
    look = lambda: (round(p.time, 1), p.splits, p.formed, shares(q, states, p.boxes), *[round(v, 4) for v in p.organic()], which(q, states, *p.soup.content(), P))  # noqa: E731
    course, marks = [look()], [1, 3, 10, 20, gens]
    while marks and p.time < 200:
        p.step()
        if p.splits + p.formed >= marks[0] * M:
            marks.pop(0)
            course.append(look())
    if marks:
        course.append(look())
    p.boxes, p.origin, p.time = [], [], 0.0
    while p.time < 30 / g:
        p.step()
    return dict(poor=float(T.sum() / Y0), course=course, after=p.organic()[0], soup=which(q, states, *p.soup.content(), P))


WORK = dict(select=select, pool=pool, start=start, story=story)


def label(a):
    return [a[0], a[2], *[v for v in a[3:] if not isinstance(v, list)]]


def safe(a):
    t = time.time()
    try:
        o = WORK[a[0]](*a[1:])
    except Exception:
        o = dict(error=traceback.format_exc()[-900:])
    return dict(o, job=label(a), seconds=round(time.time() - t))


def plan(kind, folder, src, k0, names):
    old = {o['set']: o for o in json.load(open(k0))}
    todo, walls, path = [], [], lambda s: os.path.join(folder, s + '.json')                 # noqa: E731
    sets = []
    for o in json.load(open(src)):
        st = o[f'{P}/1']['states']
        if len(st) > 1 and max(s['rate'] for s in st) > 1.01 * min(s['rate'] for s in st):
            sets.append((o['set'], st))
    if kind == 'select':
        for n, st in sets:
            runs = [(N, 60, 'even', r) for N in (3000, 10000, 30000) for r in ('compete', 'alone')] + [(100000, 40, 'even', r) for r in ('compete', 'alone')]
            for N, M, begin, rule in runs + [(30000, 60, 'even', 'reverse'), (30000, 60, 'rare', 'compete'), (30000, 60, 'food', 'compete'), (30000, 60, 'food', 'alone')]:
                todo.append((N * M, kind, path(n), n, st, N, M, begin, rule))
    if kind == 'pool':
        for n, st in sets:
            for begin in (1.0, .5, .2, 0.0):
                for x in (1.0, .5, 0.0):
                    todo.append((1, kind, path(n), n, st, 30000, 30, begin, x, 1.3))
    if kind in ('start', 'wall'):
        for n, o in old.items():
            if o['id'] not in (1000016002, 1000018001):
                continue
            for f in (1.25, 1.6, 2.5):
                g = f * o['start']
                if o['k0'] > 0 and g < .9 * o['stay']:
                    for phi, N, x, leak, lost in ((0.0, 3000, 0.0, 0.0, False), (.03, 3000, 0.0, 0.0, False), (.1, 3000, 0.0, 0.0, False), (.3, 3000, 0.0, 0.0, False), (.03, 3000, 1.0, 0.0, False),
                                                  (.1, 3000, 1.0, 0.0, False), (.3, 3000, 1.0, 0.0, False), (.1, 3000, 1.0, 0.0, True), (.1, 3000, 1.0, .3, True), (.1, 3000, 1.0, .3, False), (.1, 1000, 1.0, 0.0, False), (.1, 10000, 1.0, 0.0, False)):
                        todo.append((1 + phi, kind, path(n), n, [o['amounts'], o['waste']], f, g, phi, N, x, leak, lost, 1000000, P))
                        if (phi, N, x, leak, lost) == (.1, 3000, 1.0, 0.0, False):
                            walls += [(1, 'start', *todo[-1][2:-1], w) for w in (.3, 3.0)]
    if kind in ('big', 'story', 'again'):
        rows, cases = json.load(open('start.json')), []
        for o in rows:                                                          # flows at which the soup has a rich state that it does not reach alone
            if o['job'][4] == 0 and o['rich'] > 2 * o['poor'] and o['rich'] > .2 and o['after'] < (o['poor'] + o['rich']) / 2:
                cases.append((o['job'][1], o['job'][2], o['job'][3]))
        cases.sort()
        if kind == 'big':
            for n, f, g in cases[4::9]:
                for Ns, k in ((10000000, 2), (1000000, 6)):
                    todo += [(Ns, 'start', path(n), n, [old[n]['amounts'], old[n]['waste']], f, g, .1, 3000, 1.0, 0.0, False, Ns, P)] * k
        else:
            low = {}
            for n, f, g in cases:
                low.setdefault(n, g)
            rounds = [((1.0, True), (0.0, True), (1.0, False))] if kind == 'story' else [((1.0, True), (1.0, False), (0.0, True))] * 2 + [((1.0, True),)] * 2
            todo = [(1, 'story', path(n), n, st, low[n], 30000, 30, x, 4350000, c) for some in rounds for x, c in some for n, st in sets if n in low]
    todo = [t for t in (walls if kind == 'wall' else todo) if not names or t[3] in names]
    todo.sort(key=lambda t: -t[0])
    return [(*t[1:], i + (1001 if kind == 'again' else 1)) for i, t in enumerate(todo)]                        # the last argument is the seed


if __name__ == '__main__':
    kind, folder, src, k0, procs, dest, *names = sys.argv[1:]
    todo, out = plan(kind, folder, src, k0, names), []
    if os.path.exists(dest):                                                    # runs that are already in the file are kept
        out = [o for o in json.load(open(dest)) if 'error' not in o]
        have = {json.dumps(o['job']) for o in out}
        todo = [t for t in todo if json.dumps(label(t)) not in have]
    print(len(todo), 'runs,', len(out), 'kept', flush=True)
    with ProcessPoolExecutor(max(min(int(procs), len(todo)), 1)) as ex:
        for i, f in enumerate(as_completed([ex.submit(safe, t) for t in todo])):
            o = f.result()
            out.append(o)
            print(json.dumps(o), flush=True)
            if i % 50 == 49 or i == len(todo) - 1:
                json.dump(out, open(dest, 'w'))
