s=open('engine2.py').read()
s=s.replace('AS=np.array([2,3,4,6,8,12]); LS=np.array([1,2,3,4,5]); MS=np.array([2,4,8,12,16,21,28,40,64])',
 'from tlusty import cap\nAS=np.array([2,3,4,6,8,12]); LS=np.array([1,2,3,4,5]); MS=np.array([2,4,7,11,12,16,21,25,36,64])')
a=s.index('def mu('); b=s.index('def phi(')
s=s[:a]+'''def err(A,g,p):                                   # Wills-Carter / Genthon: (A-1)e^-a / (1+(A-1)e^-a), a = specificity in kT, grows with machine grade
    a=p['a0']+(p['a1']-p['a0'])*g/(G-1); w=(A-1)*math.exp(-a)*(p['odd'] if A%2 else 1.0); return w/(1+w)
def fold(A,p): return 1.0 if p['A0']==0 else A**p['ha']/(A**p['ha']+p['A0']**p['ha'])   # the machine is folded from the same letters
def limit(A,L,p): return cap((A,)*L) if p['cap']=='usable' else A**L
'''+s[b:]
a=s.index('def R_of'); b=s.index('def build')
s=s[:a]+'''def R_of(A,L,M,g,p):
    sg=SG[g]; load=err(A,g,p)*p['bits']/math.log2(A)                 # harmful errors per zeta unit; M and L cancel (unread letters are silent)
    O=p['oA']*A+p['oG']*g+sg*(p['oH']*A*L+p['oM']*M)
    f=(1-sg)*p['dir']*phi(A,p)+sg*bind(L,g,p)*fold(A,p)*phi(M,p)
    N=Z*((1-sg)/math.log2(A)+sg*L/math.log2(M))
    return h(f*np.maximum(Z-O,0))*np.exp(-load*(Z+p['core']))/(1+p['tau']*N)
'''+s[b:]
s=s.replace("if M>int(A)**int(L): continue","if M>limit(int(A),int(L),p): continue")
s=s.replace("if M<=int(AS[a])**int(LS[l]))","if M<=limit(int(AS[a]),int(LS[l]),p))")
s=s.replace("starts or [(0,5,0,3,0)]","starts or [(0,5,0,4,0)]")   # soup: A=12, L=1, M=12
s=s[:s.index("if __name__=='__main__':")]
open('engine3.py','w').write(s)
t=open('arms.py').read()
a=t.index('def draw'); b=t.index('if __name__')
t=t[:a].replace('engine2','engine3').replace('Three arms','Arms')+'''def draw(seed):
    r=np.random.default_rng(30_000+seed); lu=lambda a,b: float(np.exp(r.uniform(np.log(a),np.log(b))))
    c=r.uniform(.5,1.5); q=r.uniform(1,2)
    return dict(a0=r.uniform(2.7,4.7),a1=r.uniform(6,9),odd=lu(1,5),bits=lu(50,300),core=lu(.02,.5),      # error 3-17% without a machine, 0.04-0.7% at top grade (A=4)
        hill=r.uniform(1.5,3),nh=r.uniform(6,14),dir=r.uniform(.2,.8),A0=r.uniform(2,4),ha=r.uniform(2,5),cap='usable',
        greq={L:1.5+c*(L-2)**q for L in (2,3,4,5)},c=c,q=q,sharp=r.uniform(1.5,4),
        oA=lu(.02,.3),oG=lu(.02,.5),oH=lu(.02,.3),oM=lu(.01,.15),tau=lu(.002,.1),nu=1e-6,dz=.05,chiL=r.uniform(0,1))
ARMS=('full','nobarrier','nopath','rawcap','nofold','step3')
def job(a):
    seed,arm,epochs,every=a; p=draw(seed)
    if arm=='nobarrier': p['greq']={L:1.5 for L in (2,3,4,5)}
    if arm=='rawcap': p['cap']='raw'
    if arm=='nofold': p['A0']=0
    ok=build(p)[1]
    starts=None
    if arm=='nopath': starts=[(0,a,l,m,g) for a in range(len(AS)) for l in range(len(LS)) for m in range(len(MS)) for g in range(G) if ok[a,l,m]]
    if arm=='step3': starts=[(0,5,2,4,0)]
    s,f=simulate(p,epochs=epochs,dt=8,every=every,seed=seed,starts=starts); path=[]
    d=[[x if isinstance(x,str) else float(x) for x in r] for r in describe(s,f,every)]
    for r in d:
        if r[1]=='extinct' or not path or path[-1][1:5]!=r[1:5]: path.append(r)
    ka,_,_,_=build(p); b=np.unravel_index(ka.argmax(),SHAPE)
    return dict(seed=seed,arm=arm,p=p,path=path,end=d[-1],opt=[int(AS[b[1]]),int(LS[b[2]]),int(MS[b[3]]),int(b[4]),float(Z[b[0]])])
'''+t[b:].replace("for a in ('barrier','nobarrier','nopath')]","for a in ARMS]").replace("for arm in ('barrier','nobarrier','nopath'):","for arm in ARMS:")
open('arms3.py','w').write(t)
