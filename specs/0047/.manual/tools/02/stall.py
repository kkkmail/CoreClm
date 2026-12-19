"""Why do runs stop? For every run of one arm, from the leading state at the end (arms.py): is there a better state one or two ordinary moves away; how many parts would have to be ADDED at once to reach
any better state, in the same code and in another one (parts may be lost for free); is the same code a dead end (its own best is below half of the best of all)? Then: how long the tape was when the copier
appeared on it, and how long it is where a run without a copier ends, against the rule: a copier pays once the rest of the tape is longer than D/ln 10, where D = d*phi(20)/phi(M) is the number of parts
per tenfold better copying at the number of meanings M in use. Usage: python stall.py <arms.json> [arm]"""
import sys, json
from collections import Counter
from ladder import *
arm=sys.argv[2] if len(sys.argv)>2 else 'free'; R=[r for r in json.load(open(sys.argv[1])) if r['arm']==arm]; c,r_,z=np.meshgrid(CS,RS,ZS,indexing='ij'); ix=lambda G,v:int(np.abs(G-v).argmin()); groups={'stalled':[],'climbed':[]}; rule=[]; nocop={'stalled':[],'climbed':[]}
for r in R:
    e=r['end']; p=draw(r['seed'])
    if not e['A']: continue
    if arm in('twelve3','three'): p['only3']=1
    if arm.startswith('reader'): p['rmin']=int(arm[6:])
    ka,Q,M=tables(p); G=ka*Q; g=G.ravel(); w=max(e['w'],e['G'])*1.002; dest,pr=moves(p,ka,Q,M,False,False,arm=='step'); a,l=ix(AS,e['A']),ix(LS,e['L']); i=np.ravel_multi_index((ix(CS,e['c']),ix(RS,e['r']),ix(ZS,e['z']),a,l),SHAPE)
    one=[j for j in dest[i] if j>=0 and g[j]>w]; two=[j for k in dest[i] if k>=0 for j in dest[k] if j>=0 and g[j]>w]
    add=np.maximum(c-e['c'],0)+np.maximum(r_-e['r'],0)+np.maximum(z-e['z'],0); cost=lambda x,y:int(add[G[:,:,:,x,y]>w].min()) if (G[:,:,:,x,y]>w).any() else 10**6
    oth=min((cost(x,y),f'{AS[x]}x{LS[y]}') for x in range(len(AS)) for y in range(len(LS)) if (x,y)!=(a,l)); half=int(add[G[:,:,:,a,l]>.5*r['best']['G']].min()) if (G[:,:,:,a,l]>.5*r['best']['G']).any() else 10**6
    groups['climbed' if e['w']>.5*r['best']['G'] else 'stalled'].append(dict(one=bool(one),two=bool(two),own=cost(a,l),oth=oth,half=half,dead=r['codetop']<=.5*r['best']['G'],e=e,P=e['c']+e['r']+e['z'],last=r['path'][-1]['epoch'],ratio=e['w']/r['best']['G']))
    need=lambda x:p['dc']*phi(p['Mtop'],p)/phi(float(x['A'] if x['L']==1 else min(M[ix(AS,x['A']),ix(LS,x['L'])],p['M0']+x['r']/p['rm'])),p)/math.log(10)
    x=next((x for x in r['path'] if x['A'] and x['c']>0),None)
    if x: rule.append((x['r']+x['z'],(x['r']+x['z'])/need(x)))
    if e['c']==0: nocop['climbed' if e['w']>.5*r['best']['G'] else 'stalled'].append((e['r']+e['z'])/need(e))
q=lambda v:[round(float(x),2) for x in np.percentile(v,[10,25,50,75,90])] if len(v) else None
print(f'arm {arm}; quantiles are 10, 25, 50, 75, 90%')
for n,v in groups.items():
    print(n,len(v),'| better state one move away',sum(x['one'] for x in v),'| two moves',sum(x['two'] for x in v),'| the code itself is a dead end',sum(x['dead'] for x in v),'| copier on the tape',sum(x['e']['c']>0 for x in v))
    print('   parts to add at once for anything better, same code',q([min(x['own'],9999) for x in v]),'other code',q([min(x['oth'][0],9999) for x in v]),Counter(x['oth'][1] for x in v).most_common(5)); print('   parts to add at once to reach half of the best, same code',q([min(x['half'],9999) for x in v]))
    print('   last change of the leader, epochs',q([x['last'] for x in v]),'| parts at the end',q([x['P'] for x in v]),'| growth at the end / best possible',q([x['ratio'] for x in v]))
print('rest of the tape when the copier appears: parts',q([x[0] for x in rule]),'| times D/ln 10',q([x[1] for x in rule]),'above 1 in',sum(x[1]>1 for x in rule),'of',len(rule))
for n,v in nocop.items(): print('runs that end without a copier,',n,len(v),': tape length times D/ln 10',q(v),'| above 1 in',sum(x>1 for x in v))
