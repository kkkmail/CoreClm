# Slot arithmetic behind "A letters x words of length L = 12 slots".
import math
for S in (6,8,9,10,12,15,16,18,20):
    print(S,[(A,S//A,A**(S//A)) for A in range(1,S+1) if S%A==0])
print('continuous: A^(S/A) maximal at A=e; per slot ln(A)/A:',{A:round(math.log(A)/A,4) for A in (2,3,4,5,6,8,12)})
need=21
print('smallest L and slots for >=21 meanings:')
for A in (2,3,4,5,6,8,12,21):
    L=1
    while A**L<need: L+=1
    print(f'A={A:2d} L={L} words={A**L:4d} slots={A*L:3d} letters per word={L} redundancy={A**L/need:.2f} bits/letter used={math.log2(need)/L:.3f}')
