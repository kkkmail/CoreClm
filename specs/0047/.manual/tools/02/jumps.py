"""How much luck does the climb need? For one code A x L, all states (c, r, z) are nodes, once with the tape working by shape (A x 1) and once read in words (A x L). A move from x to a state y with a higher net growth G = ka*Q costs the number of parts that have
to appear at once, sum of max(y - x, 0); losing parts is free; a move to the next grid point on one axis costs at most 5 (it can be made in small steps). The luck needed is the
largest single cost on the best route from the soup to 90% of the code's best G (smallest such value over all routes). Compare with the longest chain that chance can find (chance.py)."""
import sys, json
from collections import Counter
from concurrent.futures import ProcessPoolExecutor
from ladder import *
NODES=np.array([(i,j,k,m) for m in (0,1) for i in range(len(CS)) for j in range(len(RS)) for k in range(len(ZS))]); PARTS=np.stack([CS[NODES[:,0]],RS[NODES[:,1]],ZS[NODES[:,2]]],1).astype(np.int64)
@njit
def luck(G,nodes,parts,goal):
    """nodes sorted by G inside; returns (largest jump, from, to) of the best route, -1 if the soup is already the best."""
    n=G.size; o=np.argsort(G); pos0=0; big=10**9; d=np.full(n,big); frm=np.full(n,-1); d[0]=0; best=big; at=-1
    for a in range(n):
        y=o[a]
        if y==0: continue
        if G[y]<=1.0001: continue
        for b in range(a-1,-1,-1):
            x=o[b]
            if d[x]>=d[y] or G[x]>=G[y]: continue
            if d[x]==big: continue
            j=0; s=0
            for k in range(3): j+=max(parts[y,k]-parts[x,k],0); s+=abs(nodes[y,k]-nodes[x,k])
            if s<=1: j=min(j,5)
            m=max(d[x],j)
            if m<d[y]: d[y]=m; frm[y]=x
        if G[y]>=goal and d[y]<best and (n==len(PARTS)//2 or y>=n//2): best=d[y]; at=y
    if at<0: return -1,0,0
    y=at
    while frm[y]>=0:
        x=frm[y]; j=0; s=0
        for k in range(3): j+=max(parts[y,k]-parts[x,k],0); s+=abs(nodes[y,k]-nodes[x,k])
        if s<=1: j=min(j,5)
        if j==best: return best,x,y
        y=x
    return best,0,at
def of_code(G,a,l):
    g=np.concatenate([G[:,:,:,a,0].ravel(),G[:,:,:,a,l].ravel()]) if l else G[:,:,:,a,0].ravel(); top=G[:,:,:,a,l].max()
    if top<=1.0001: return None
    n=len(NODES)//2; j,x,y=luck(g,NODES,PARTS,.9*top) ; m=lambda i:'read' if i>=n else 'shape'
    return dict(luck=int(j),frm=PARTS[x].tolist()+[m(x)],to=PARTS[y].tolist()+[m(y)],top=float(top))
def job(seed,change=None):
    p=draw(seed); p.update(change or {}); ka,Q,M=tables(p); G=ka*Q; return dict(seed=seed,p=p,codes={f'{AS[a]}x{LS[l]}':r for a in range(len(AS)) for l in range(len(LS)) for r in [of_code(G,a,l)] if r})
def report(R,title):
    V=[r for r in R if r['codes']]; print(f'\n{title}: sets {len(R)}, information can pay in {len(V)}'); E=[min(r['codes'].items(),key=lambda kv:(kv[1]['luck'],-kv[1]['top'])) for r in V]; L=np.array([e[1]['luck'] for e in E])
    print('  parts that must appear at once, easiest code: quartiles',np.percentile(L,[25,50,75]),'| share of sets within',{k:f'{100*(L<=k).mean():.0f}%' for k in (5,10,15,20,30,40,60)})
    print('  easiest code',Counter(e[0] for e in E).most_common(8),'| length',sorted(Counter(e[0].split('x')[1] for e in E).items()),'| letters',sorted(Counter(int(e[0].split('x')[0]) for e in E).items()))
    print('  the largest jump starts from the soup in',sum(e[1]['frm'][:3]==[0,0,0] for e in E),'| typical jump (c,r,z) from -> to',[(tuple(e[1]['frm']),tuple(e[1]['to'])) for e in E[:6]])
    for c in ('12x1','12x3','6x3','4x3','3x4','2x3','2x5'): x=np.array([r['codes'][c]['luck'] if c in r['codes'] else 9999 for r in V]); print(f'    {c:5s} median luck {np.median(x):6.0f} | within 20: {100*(x<=20).mean():3.0f}%  within 40: {100*(x<=40).mean():3.0f}%')
VARIANTS={'main':{},                                              # ranges in ladder.RANGES
 **{f'b={b}':{'w0':3/b,'k':1.0} for b in (1.5,3,5,10,20,50,100)},  # b = how many times the copier prefers the right letter to any one wrong letter; odds of an error = (A - 1)/b
 'parts x10 in 15':{'dc':15.0}, 'parts x10 in 150':{'dc':150.0},  # parts needed for ten times better copying
 'first tape 10%':{'s1':.1}, 'first tape x2':{'s1':1.0}, 'first tape x4':{'s1':3.0}}
def one(a):
    name,seed=a; r=job(seed,VARIANTS[name]); r['variant']=name; return r
if __name__=='__main__':
    n,procs,out=int(sys.argv[1]),int(sys.argv[2]),sys.argv[3]; names=sys.argv[4].split(',') if len(sys.argv)>4 else list(VARIANTS)
    with ProcessPoolExecutor(procs) as ex: R=list(ex.map(one,[(v,s) for v in names for s in range(n)],chunksize=4))
    json.dump(R,open(out,'w'))
    for v in names: report([r for r in R if r['variant']==v],v)
