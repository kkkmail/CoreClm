"""Can one number tell in advance which populations climb? Without a copier the tape grows until one more part costs more in copying errors than it brings; for a benefit proportional to length that is
P1 = 1/(kappa * a * w), a = letters that matter per part = log_A M, w = odds of an error per letter with no copier. A copier pays once the rest of the tape is longer than P2 = D/ln 10, D = parts per tenfold
better copying at the meanings M in use (stall.py). So a population should climb if x = P1/P2 is large. x is computed for the code of the FIRST tape of each run, with the meanings of a replicator of size 0
(nothing is taken from the result of the climb). Usage: python rule.py <arms.json> <arm> [<arm> ...]"""
import sys, json
from ladder import *
ix=lambda G,v:int(np.abs(G-v).argmin())
def number(p,A,L,top):
    M=A if L==1 else min(top[ix(AS,A),ix(LS,L)],p['M0']); a=math.log(M)/math.log(A); w=p['w0']*((A-1)/3)**p['k']*(p['odd'] if A%2 else 1); P1=1/(p['kap']*a*math.log1p(w)); P2=p['dc']*phi(p['Mtop'],p)/phi(float(M),p)/math.log(10); return P1/P2
def auc(x,y): x=np.array(x); y=np.array(y,bool); a,b=x[y],x[~y]; return float(((a[:,None]>b[None,:])+.5*(a[:,None]==b[None,:])).mean())
for arm in sys.argv[2:] if __name__=='__main__' else ():
    ALL=json.load(open(sys.argv[1]))
    R=[r for r in ALL if r['arm']==arm and r['end']['A']]; X=[]; Y=[]; C=[]; PR=[]
    for r in R:
        p=draw(r['seed']); top=tables(p)[2]; f=next(x for x in r['path'] if x['A']); X.append(number(p,f['A'],f['L'],top)); Y.append(r['end']['w']>.5*r['best']['G']); C.append(r['end']['c']>0); PR.append(p)
    X=np.array(X); Y=np.array(Y); C=np.array(C); print(f'{arm}: {len(R)} runs, climbed {Y.sum()}, copier on the tape at the end {C.sum()}; chance that a random success has the larger x: climbed {auc(X,Y):.2f}, copier {auc(X,C):.2f}')
    for lo,hi in ((0,.1),(.1,.3),(.3,1),(1,1e9)): m=(X>=lo)&(X<hi); print(f'   x {lo}-{hi}: runs {m.sum()}, climbed {Y[m].sum()}, copier {C[m].sum()}')
    print('   single parameters, same measure (0.5 = says nothing), for the copier:',sorted([(round(auc([q[k] for q in PR],C),2),k) for k in RANGES],key=lambda t:-abs(t[0]-.5))[:8])
