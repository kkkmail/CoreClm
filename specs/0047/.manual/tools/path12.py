import math
p=[(12,1),(6,2),(4,3),(3,4),(2,6)]
prev=None
for A,L in p:
    W=A**L; print(f'{A:2d}x{L}: words {W:3d} = {math.log2(W):.3f} bits', '' if prev is None else f'| gain over previous: x{W/prev:.2f}, {math.log2(W/prev):+.3f} bits', '| pairs possible' if A%2==0 else '| odd: no full pairing'); prev=W
