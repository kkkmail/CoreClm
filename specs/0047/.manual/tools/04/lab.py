"""Real molecules on one scale. Inputs are measured numbers; each has its source in .artifacts/04/research/lab-cases.md or .artifacts/02/research/copier-accuracy.md.
Two simplifications. All wrong letters are taken as equally likely and errors as independent: for a given error rate that is the LEAST that is handed on and the fewest perfect copies (QT45: 6.5%
calculated, 10.9% measured). Every letter is taken as a free choice: that is the MOST. One copy is one strand made on the other, so ten copies are five full rounds of plus and minus."""
from roles import after, bits_per_letter

ROWS = [  # name, variants per unit, units, error per unit, remark
    ('Soai alcohol, excess above 99.5%', 2, 1, .0025, 'row 17; final excess taken as the worst case for one copy, no error per copy was measured'), ('DNA tile crystal, 4 stripes, per layer', 2, 4, 19 / 18029, 'rows 37, 38; 3 flipped and 16 lost or added stripes in 18,029'), ('RNA, no enzyme, worst reported', 4, 10, .168, 'copier-accuracy.md 2.1, source 29 of 003; 10 letters assumed'), ('RNA, no enzyme, newer', 4, 10, .11, 'row 45; 10 letters assumed'),
    ('RNA, no enzyme, best mixture', 4, 10, .063, 'row 46; 10 letters assumed'), ('QT45, 45 letters', 4, 45, .059, 'row 59'), ('52-2 ribozyme, good tape', 4, 182, .056, 'row 56; its own length'),
    ('52-2 ribozyme, bad tape', 4, 182, .159, 'row 56; its own length'), ('t5+1 ribozyme', 4, 288, .026, 'row 58; its own length'), ('Q-beta replicase', 4, 4217, 1.4e-4, 'row 61'), ('Q-beta, highest published error', 4, 4217, 1.1e-3, 'copier-accuracy.md'), ('E. coli Pol III, whole genome', 4, 4.64e6, 1e-6, 'row 63, before repair')]

if __name__ == '__main__':
    print(f"{'what is copied':36s} {'room':>9s} {'handed on':>10s} {'left after 10':>13s}  {'perfect copies':>14s} {'copies needed per lifetime to hold every letter':>48s}")
    for name, a, n, e, src in ROWS:
        room = n * bits_per_letter(a, error=0.0)
        ok = (1 - e) ** n
        print(f'{name:36s} {room:9.4g} {n * bits_per_letter(a, error=e):10.4g} {n * after(a, e, 10):13.4g}  {ok:14.2g} {1 / ok:48.3g}   {src}')
    m = 53.2 / 2
    print(f'\nQT45: its fold needs 53 bits, that is {m:.1f} letters that matter out of 45. Perfect in these: {.941 ** m:.2f}, so it must be copied {1 / .941 ** m:.1f} times per lifetime to last; with the measured share of perfect copies, 10.9%, {1 / .109:.0f} times for all 45 letters. Measured yield of itself: 0.0017 in 72 days.')
    print('ribosome, reading: 20 amino acids, error 1e-3 per amino acid:', round(bits_per_letter(20, error=1e-3), 3), 'of', round(bits_per_letter(20, error=0.0), 3), 'bits; a protein of 300 without a wrong one:', round(.999 ** 300, 2))
    print('Otto rings with two kinds of block: 0.014 bits measured of 3.8 possible (row 36)')
