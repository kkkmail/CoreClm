"""Which way round from 4 x 3 to 3 x 4? The model changes one thing at a time, so there are two routes: through 4 x 4 (longer words first, as in 4^3 -> 4^4 -> 3^4) or through 3 x 3 (drop a letter first).
For every parameter set: start at the best 4 x 3 state, apply the two moves with the model's own losses, and record the growth right after each move as a share of the start.
Usage: routes.py <sets.json> <n> <processes>"""
import sys, json
from concurrent.futures import ProcessPoolExecutor
from ladder import *
def one(a):
    seed,odd,chi=a; p=draw(seed)
    if not odd: p['odd']=1.0
    if chi is not None: p['chi']=chi
    ka,Q,M=tables(p); dest,pr=moves(p,ka,Q,M); G=(ka*Q).ravel(); g=(ka*Q)[:,:,:,2,2]; s=np.ravel_multi_index(tuple(np.unravel_index(g.argmax(),g.shape))+(2,2),SHAPE); g0=G[s]
    go=lambda i,m: dest[i,m]                       # moves: 8 = one letter fewer, 9 = words one letter longer (see ladder.moves)
    o={}
    for nm,a,b in (('4x4',9,8),('3x3',8,9)):
        i=go(s,a); j=go(i,b) if i>=0 else -1; ci=np.unravel_index(i,SHAPE); cj=np.unravel_index(j,SHAPE)
        assert i>=0 and j>=0 and (AS[ci[3]],LS[ci[4]])==((4,4) if nm=='4x4' else (3,3)) and (AS[cj[3]],LS[cj[4]])==(3,4)
        o[nm]=(G[i]/g0,G[j]/g0)
    return o
if __name__=='__main__':
    seeds=json.load(open(sys.argv[1]))[:int(sys.argv[2])]; ex=ProcessPoolExecutor(int(sys.argv[3]))
    for odd in (True,False):
        for chi,txt in ((None,'losses as drawn'),(1.0,'no losses when words change length')):
            R=list(ex.map(one,[(s,odd,chi) for s in seeds])); q=lambda x:[round(float(v),3) for v in np.quantile(x,[.1,.25,.5,.75,.9])]
            print('penalty for odd letters' if odd else 'no penalty','|',txt,'| sets',len(R))
            for nm in ('4x4','3x3'): print('   through',nm,'| growth after the first move, share of the start (10, 25, 50, 75, 90%)',q([r[nm][0] for r in R]),'| after the second',q([r[nm][1] for r in R]))
            print('   middle step costs less through 4x4 in',sum(r['4x4'][0]>r['3x3'][0] for r in R),'sets, through 3x3 in',sum(r['3x3'][0]>r['4x4'][0] for r in R))
