"""The measure of roles.py on the simplest possible soups. Everything runs at the same speed (k = 1, lifetime 10, food and partners at amount 1), so that only the structure differs.
Usage: cases.py"""
import itertools
from roles import Soup, after, bits_per_letter, kind

AB = 'ACGU'


def base(*present):
    s = Soup()
    for p in ('F',) + present:
        s.x[p] = 1.0
    return s


def uncatalysed():
    s = base(); s.add('plain', 1, ['F'], [], ['P']); return s


def catalyst():
    s = base('C'); s.add('cat', 1, ['F'], ['C'], ['P']); return s


def broad():
    s = base('C')
    for i in range(8):
        s.add('cat', 1, ['F'], ['C'], [f'P:{i}'])
    return s


def autocatalyst():
    s = base('X'); s.add('self', 1, ['F'], ['X'], ['X']); return s


def soai(wrong):
    s = base('X:R', 'X:S')
    for a, b in ('RS', 'SR'):
        s.add('self', 1 - wrong, ['F'], ['X:' + a], ['X:' + a]); s.add('self', wrong, ['F'], ['X:' + a], ['X:' + b])
    return s


def ring(variants):
    s = base(*[f'{a}:{v}' for a in 'ABD' for v in range(variants)])
    for a, b in ('AB', 'BD', 'DA'):
        for v in range(variants):
            s.add(a + b, 1, ['F'], [f'{a}:{v}'], [f'{b}:{v}'])
    return s


def chains(n):
    return [''.join(c) for c in itertools.product(AB, repeat=n)]


def copies(s, rule, w, error, helpers, k=1.0, only=None):
    for y in chains(len(w)):
        d = sum(a != b for a, b in zip(w, y))
        s.add(rule, k * (1 - error) ** (len(w) - d) * (error / 3) ** d, ['F'], helpers, ['tape:' + y])


def template(n, error, copier=False, k=1.0):
    s = base(*(['copier'] if copier else []))
    for w in chains(n):
        s.x['tape:' + w] = 4.0 ** -n
        copies(s, 'copy', w, error, ['tape:' + w] + (['copier'] if copier else []), k)
    return s


def both_in_one(n, error):
    """A chain that copies other chains of its kind."""
    s = base()
    for w in chains(n):
        s.x['tape:' + w] = 4.0 ** -n
    for w in chains(n):
        for c in chains(n):
            copies(s, 'copy', w, error, ['tape:' + w, 'tape:' + c])
    return s


def choosy(copiers):
    """The copier copies only what looks like itself. copiers = which variants of it are there."""
    s = base()
    for v in range(4):
        s.x[f'tape:{v}'] = 0.25
        s.x[f'copier:{v}'] = 1.0 / len(copiers) if v in copiers else 0.0
        s.add('copy', 1, ['F'], [f'tape:{v}', f'copier:{v}'], [f'tape:{v}'])
    return s


def full(copier=1.0, builder=1.0, tape=1.0):
    """Tape, copier and builder. The tape has 8 variants: one says copier, one says builder, six say something that does nothing."""
    s = base()
    s.x['copier'], s.x['builder'] = copier, builder
    for v in ['copier', 'builder'] + [f'junk{i}' for i in range(6)]:
        s.x['tape:' + v] = tape / 8
        s.add('copy', 1, ['F'], ['tape:' + v, 'copier'], ['tape:' + v])
        s.add('build', 1, ['F'], ['tape:' + v, 'builder'], [v])
    return s


def food_carrier():
    """An energy carrier E is used up in every copying, so it is material and not a helper."""
    s = base('E', 'copier')
    for w in chains(2):
        s.x['tape:' + w] = 1 / 16
        s.add('copy', 1, ['F', 'E'], ['tape:' + w, 'copier'], ['tape:' + w])
    return s


def surface():
    """The same spontaneous copying as in template(3), but on a surface."""
    s = base('surface')
    for w in chains(3):
        s.x['tape:' + w] = 4.0 ** -3
        copies(s, 'copy', w, .1, ['tape:' + w, 'surface'])
    return s


CASES = [('1 uncatalysed reaction', uncatalysed(), ['P']), ('2 plain catalyst', catalyst(), ['C']), ('3 catalyst of 8 reactions', broad(), ['C']), ('4 autocatalyst, one variant', autocatalyst(), ['X']),
         ('5a two hands, always right', soai(0), ['X:R']), ('5b two hands, 5% wrong', soai(.05), ['X:R']), ('7a ring of three, one variant', ring(1), ['A:0']), ('7b ring of three, two variants', ring(2), ['A:0']),
         ('8a chain of 3 copies itself, no errors', template(3, 0), ['tape:AAA']), ('8b the same, 10% errors', template(3, .1), ['tape:AAA']), ('9a chain of 3 and a copier, 10% errors', template(3, .1, True), ['tape:AAA', 'copier']),
         ('9b the same chain without the copier', template(3, .1, True).with_amounts(copier=0.0), ['tape:AAA', 'copier']), ('9c copier without preference (75% wrong)', template(3, .75, True), ['tape:AAA', 'copier']),
         ('10a choosy copiers, all four present', choosy([0, 1, 2, 3]), ['tape:0', 'copier:0']), ('10b only one of them present', choosy([0]), ['tape:0', 'tape:1', 'copier:0']),
         ('11 chain of 2 copies its own kind, 10% errors', both_in_one(2, .1), ['tape:AA']), ('12 tape, copier, builder', full(), ['tape:copier', 'tape:junk0', 'copier', 'builder']),
         ('12 without the copier', full(copier=0), ['tape:copier', 'copier', 'builder']), ('12 without the builder', full(builder=0), ['tape:copier', 'copier', 'builder']),
         ('12 without the tape', full(tape=0), ['tape:copier', 'copier', 'builder']), ('15 food and energy carrier', food_carrier(), ['F', 'E']),
         ('16 surface that speeds up copying', surface(), ['tape:AAA', 'surface'])]

if __name__ == '__main__':
    print(f"{'soup':46s} {'substance':14s} " + ' '.join(f'{r:>14s}' for r in ('tape T', 'copier C', 'builder R', 'read', 'other K')) + '   (times per lifetime x bits each time)')
    for name, s, who in CASES:
        sc = s.scores()
        for w in who:
            v = sc.get(w, {})
            last = f"   left after 10 copies {s.memory(kind(w))[0]:4.2f}" if 'T' in v else ''
            print(f'{name:46s} {w:14s} ' + ' '.join(f"{v[r][0]:7.3g} x {v[r][1]:4.2f}" if r in v else ' ' * 13 + '-' for r in ('T', 'C', 'R', 'read', 'K')) + last)
            name = ''
    g = [1, 2, 5, 10, 30]
    print('\nwait: bits about the ancestor after k steps of descent, k =', g)
    for name, s, of in (('4 autocatalyst', autocatalyst(), 'X'), ('5a two hands, always right', soai(0), 'X'), ('5b two hands, 5% wrong', soai(.05), 'X'), ('7a ring, one variant', ring(1), 'A'), ('7b ring, two variants', ring(2), 'A'),
                        ('8b chain of 3, 10% errors', template(3, .1), 'tape'), ('9c copier without preference', template(3, .75, True), 'tape'), ('12 full set: ancestor is a tape', full(), 'tape'),
                        ('12 full set: ancestor is a copier', full(), 'copier')):
        print(f'{name:40s}', ' '.join(f'{b:6.3f}' for b in s.memory(of, g)))
    print('formula for 3 letters of 4, 10% errors:  ', ' '.join(f'{3 * after(4, .1, k):6.3f}' for k in g))
    print('\nsoups that broke an earlier version: ')
    s = base('X:1', 'X:2')
    s.add('self', 1, ['F'], ['X:1'], ['X:1']); s.add('self', 10, ['F'], ['X:2'], ['X:2'])
    print('  two perfect variants, one 10 times faster: ', {h: tuple(round(v, 2) for v in r['T']) for h, r in s.scores().items()}, 'left after 10:', round(s.memory('X')[0], 2), '(speed must not change the bits)')
    s = base('X', 'Y')
    s.add('self', 1, ['F'], ['X'], ['X']); s.add('self', 1, ['F'], ['Y'], ['Y'])
    print('  two unrelated autocatalysts, two kinds:    ', {h: tuple(round(v, 2) for v in r['T']) for h, r in s.scores().items()}, '(0 bits)')
    s = base('tape:+a', 'tape:-a', 'tape:+b', 'tape:-b', 'copier')
    for v in 'ab':
        s.add('copy', 1, ['F'], [f'tape:+{v}', 'copier'], [f'tape:-{v}']); s.add('copy', 1, ['F'], [f'tape:-{v}', 'copier'], [f'tape:+{v}'])
    print('  copying through the complement, one kind:  ', {h: {k: tuple(round(x, 2) for x in r[k]) for k in r} for h, r in s.scores().items() if h in ('tape:+a', 'copier')}, 'left after 10:', round(s.memory('tape')[0], 2))
    print('\nbits that one letter hands on, against the preference b of 003 (b = 1: an ordinary catalyst)')
    for b in (1, 1.1, 1.5, 2, 5, 14, 49, 1000, 1e5):
        print(f'  b = {b:<8g} 2 letters {bits_per_letter(2, b):.3f}   4 letters {bits_per_letter(4, b):.3f}   12 letters {bits_per_letter(12, b):.3f}')
    print('\nleave out (case 12 in a flow, 10 units of food, tape copied at the same speed whatever it says); amounts after 400 units of time = 40 lifetimes')
    s = full(copier=.5, builder=.5, tape=.5)
    for out in ((), ('tape:junk0',), tuple(f'tape:junk{i}' for i in range(6)), ('tape:copier',), ('tape:builder',), ('copier',), ('builder',)):
        x = s.settle(out)
        print(f"  without {'nothing' if not out else out[0] if len(out) == 1 else 'all six junk tapes':20s} copier {x['copier']:8.2g}  builder {x['builder']:8.2g}  useful tapes {x['tape:copier'] + x['tape:builder']:8.2g}  junk tapes {sum(x[f'tape:junk{i}'] for i in range(6)):8.2g}")
