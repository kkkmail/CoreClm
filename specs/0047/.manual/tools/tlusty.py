"""Usable meanings: Heawood bound on the genus of the codon-confusion graph (Tlusty 2007), same face counting extended to any A x L."""
import math
def genus(Ls):                       # Ls = discernible letters at each position, e.g. (4,4,3)
    V=math.prod(Ls); E=V*sum(a-1 for a in Ls)/2; F=E/2
    return 1-(V-E+F)/2
def cap(Ls):
    if len(Ls)==1: return Ls[0]      # one position: every letter confusable with every other, complete graph
    g=max(genus(Ls),0); return int((7+math.sqrt(1+48*g))/2)
if __name__=='__main__':
    print('published rows (expect 7,11,16,20,25):',[cap(x) for x in ((3,3),(4,4),(4,4,2),(4,4,3),(4,4,4))])
    print('12-slot path:',[(a,l,a**l,genus((a,)*l) if l>1 else None,cap((a,)*l)) for a,l in ((12,1),(6,2),(4,3),(3,4),(2,6))])
    best={}
    for S in range(2,21):
        row=[(a,S//a,cap((a,)*(S//a))) for a in range(2,S+1) if S%a==0]; best[S]=max(row,key=lambda r:r[2])
        print(S,row)
    print('smallest slot count with at least 20 usable meanings:',next(S for S in best if best[S][2]>=20), '; at least 21:',next(S for S in best if best[S][2]>=21))
    print('raw words instead, at least 21:',next(S for S in range(2,30) if max(a**(S//a) for a in range(2,S+1) if S%a==0)>=21))
