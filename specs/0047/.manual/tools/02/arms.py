"""Full dynamics from the soup on the ladder model (ladder.py). Arms:
free     the soup can start a tape of any number of letters; the tape starts by working through its shape (L = 1); reading can start with any word length
step     as free, but word length only moves one letter at a time: 1 -> 2 -> 3 -> 4
twelve   as free, but the first tape has 12 letters (the soup as 12 x 1)
twelve3  the first tape has 12 letters, and once reading starts words have three letters and keep them (the N^3 route)
lock     as free, but a change of word length destroys everything written
from12x3 starts from the best state of the 12 x 3 code (12 letters, words of three) instead of the soup; everything may change
from43   starts from the best state of the 4 x 3 code; everything may change
from43k1 as from43, but a change of word length destroys nothing
swap     as free, but a letter can be dropped without any loss (the copier copies whatever letters it is given, and spare words take over)
three    as free, but once reading starts words have three letters and keep them, whatever the number of letters ("three was chosen first")
lucky    as free, but chance supplies at the start, for every number of letters, the best tape of up to 45 parts in all (copier, replicator, rest) that works by its shape
reader27, reader60  as free, but words can be read only once at least 27 or 60 parts of the replicator are written on the tape
<any arm>np  the same arm with no penalty for an odd number of letters"""
import sys, json
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from ladder import *
def setup(arm,p):
    if arm.endswith('np'): p['odd']=1.0; arm=arm[:-2]
    allA=[(i,0) for i in range(len(AS))]; kw=dict(start=allA)
    if arm=='step': kw['step']=True
    if arm in('twelve','twelve3'): kw['start']=[(7,0)]
    if arm=='lock': p['chi']=0.0
    if arm=='swap': p['keep']=1.0
    if arm in('twelve3','three'): p['only3']=1
    if arm.startswith('reader'): p['rmin']=int(arm[6:])
    if arm=='lucky':
        ka,Q,M=tables(p); c,r,z=np.meshgrid(CS,RS,ZS,indexing='ij'); small=(c+r+z)<=45; kw['start']=allA+[x for x in (tuple(int(x) for x in np.unravel_index(np.where(small,(ka*Q)[:,:,:,a,0],-1).argmax(),small.shape))+(a,0) for a in range(len(AS))) if sum(x[:3])>0]
    if arm=='from43k1': p['chi']=1.0
    if arm.startswith('from'):
        ka,Q,M=tables(p); a=7 if arm=='from12x3' else 2; G=(ka*Q)[:,:,:,a,2]; kw['start']=[tuple(int(x) for x in np.unravel_index(G.argmax(),G.shape))+(a,2)]
    return kw
def job(a):
    """Follows the LEADING state, not the most common one: a long tape that is copied badly sheds so many failed copies that they outnumber it, although they all descend from it.
    code = the code with the largest total among the cells that have a tape; leader = the state of that code with the highest G among those holding at least 0.1% of the population.
    Check: at balance the mean growth of the population (w) equals the G of the leader."""
    seed,arm,epochs,every=a; p=draw(seed); kw=setup(arm,p); ka,Q,M,S,hi=simulate(p,epochs,8,every,seed,**kw); G=ka*Q; path=[]; names=('c','r','z','A','L','G')
    def state(i): tape=sum(i[:3])>0; return dict(c=int(CS[i[0]]),r=int(RS[i[1]]),z=int(ZS[i[2]]),A=int(AS[i[3]]) if tape else 0,L=int(LS[i[4]]) if tape else 0,G=float(G[i]))
    for k,u in enumerate(S):
        t=float(u.sum(dtype=np.float64))
        if t==0: break
        g=np.where(u>=1e-3*t,G,-1.0); tape=u.copy(); tape[0,0,0]=0; w=tape.sum((0,1,2)); a2,l2=np.unravel_index(w.argmax(),w.shape); code=np.full(SHAPE,-1.0); code[:,:,:,a2,l2]=g[:,:,:,a2,l2]; code[0,0,0]=g[0,0,0]
        i=np.unravel_index(code.argmax(),SHAPE); m=np.unravel_index(u.argmax(),SHAPE); x=dict(epoch=k*every,**state(i),w=float((u*ka).sum(dtype=np.float64)/t),share=float(u[i]/t),codeshare=float(w[a2,l2]/t),common=list(state(m).values()))
        if not path or any(path[-1][q]!=x[q] for q in 'crzAL'): path.append(x)
        last=x
    b=np.unravel_index(G.argmax(),SHAPE); e=last; reach=float(G[:,:,:,int(np.nonzero(AS==e['A'])[0][0]),int(e['L'])-1].max()) if e['A'] else 1.0
    return dict(seed=seed,arm=arm,path=path,end=e,alive=k+1 if t>0 else k,codetop=reach,tops={f'{AS[a]}x{LS[l]}':float(G[:,:,:,a,l].max()) for a in range(len(AS)) for l in range(len(LS))},best=dict(c=int(CS[b[0]]),r=int(RS[b[1]]),z=int(ZS[b[2]]),A=int(AS[b[3]]),L=int(LS[b[4]]),G=float(G[b])),occ=int(hi))
def codes(r):
    o=[]
    for x in r['path']:
        c=f"{x['A']}x{x['L']}" if x['A'] else 'soup'
        if not o or o[-1]!=c: o.append(c)
    return o
def show(r): return ' -> '.join(f"{x['A']}x{x['L']}({x['c']},{x['r']},{x['z']})@{x['epoch']//1000}k" if x['A'] else f"soup@{x['epoch']//1000}k" for x in r['path'])
def report(res,ARMS):
    for arm in ARMS:
        R=[r for r in res if r['arm']==arm]; left=[r for r in R if r['end']['A']]; read=[r for r in left if r['end']['L']>1]; climbed=[r for r in left if r['end']['w']>.5*r['best']['G']]
        fr=Counter(next((c for c in codes(r) if c!='soup' and not c.endswith('x1')),'?') for r in read)
        print(f"{arm:8s} runs {len(R)} | left the soup {len(left)} | read words {len(read)} | within half of the best {len(climbed)} | first tape",Counter(next(c for c in codes(r) if c!='soup') for r in left).most_common(6),'| first words',fr.most_common(6),'| end',Counter(f"{r['end']['A']}x{r['end']['L']}" for r in left).most_common(8),'| best possible',Counter(f"{r['best']['A']}x{r['best']['L']}" for r in R).most_common(5),'| occ',max(r['occ'] for r in R))
if __name__=='__main__':
    seeds=json.load(open(sys.argv[1]))[:int(sys.argv[2])]; epochs,every,procs,out=int(sys.argv[3]),int(sys.argv[4]),int(sys.argv[5]),sys.argv[6]; ARMS=sys.argv[7].split(',')
    res=[]
    with ProcessPoolExecutor(procs) as ex:
        for n,r in enumerate(ex.map(job,[(s,a,epochs,every) for a in ARMS for s in seeds])):                       # arm by arm; the file is rewritten each time an arm is complete
            res.append(r)
            if (n+1)%len(seeds)==0: json.dump(res,open(out,'w')); report(res,[ARMS[n//len(seeds)]]); sys.stdout.flush()
