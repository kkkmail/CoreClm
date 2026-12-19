"""Tables from arms.json (written by arms.py): which of the three parts appears first, how far the climb gets, what the alphabet
and the word length do. Usage: python arms_table.py <arms.json>"""
import sys, json
from collections import Counter, defaultdict
R=json.load(open(sys.argv[1])); by=defaultdict(list)
for r in R: by[r['arm']].append(r)
def codes(r):
    o=[]
    for x in r['path']:
        c=f"{x['A']}x{x['L']}" if x['A'] else 'soup'
        if not o or o[-1]!=c: o.append(c)
    return o
def first(r,q): return next((x['epoch'] for x in r['path'] if x['A'] and x[q]>0),None)
def med(v): v=sorted(v); return v[len(v)//2] if v else None
print('--- reach: runs / left soup / read words / has copier on tape / >=50% of best / >=90% of best / median G end / median G best')
ORDER=list(by)
for a,L in by.items():
    l=[r for r in L if r['end']['A']]
    print(f"{a:9s} {len(L)} {len(l)} {sum(r['end']['L']>1 for r in l)} {sum(r['end']['c']>0 for r in l)} {sum(r['end']['w']>.5*r['best']['G'] for r in l)} {sum(r['end']['w']>.9*r['best']['G'] for r in l)} {med([r['end']['w'] for r in L]):.2f} {med([r['best']['G'] for r in L]):.2f}")
print('--- order of appearance on the tape (first recorded epoch), runs from the soup')
for a in [a for a in by if not a.startswith('from')]:
    c=Counter()
    for r in by[a]:
        if not r['end']['A']: continue
        t=sorted((first(r,q),q) for q in 'crz' if first(r,q) is not None); s=[]
        for e,q in t:
            if s and s[-1][0]==e: s[-1][1].append(q)
            else: s.append([e,[q]])
        c[' > '.join('='.join(sorted(q)) for e,q in s)]+=1
    print(f"{a:9s}",c.most_common())
print('--- end state sizes by arm, runs that climbed (>=50% of best) and runs that did not')
for a in [a for a in ('free','step','three','lucky') if a in by]:
    for nm,t in (('climbed',True),('stalled',False)):
        l=[r for r in by[a] if r['end']['A'] and (r['end']['w']>.5*r['best']['G'])==t]
        print(a,nm,len(l),'parts',med([r['end']['c']+r['end']['r']+r['end']['z'] for r in l]),Counter((r['end']['A'],r['end']['L']) for r in l).most_common(8),'c=0:',sum(r['end']['c']==0 for r in l))
print('--- tape length (others r+z) when the copier first appears on it')
for a in [a for a in ('free','step','three','lucky') if a in by]:
    v=[]
    for r in by[a]:
        x=next((x for x in r['path'] if x['A'] and x['c']>0),None)
        if x: v.append(x['r']+x['z'])
    v.sort(); print(a,len(v),'quartiles',[v[int(len(v)*q)] for q in(.25,.5,.75)] if v else None, 'epochs',med([first(r,'c') for r in by[a] if first(r,'c') is not None and r['end']['A']]))
if 'from12x3' not in by or 'from43' not in by: sys.exit()
print('--- starting from 12x3: end letters when words of three are kept; best x3 code for that seed')
c=Counter(); same=n=0
for r in by['from12x3']:
    e=r['end']
    if not e['A'] or e['L']!=3: c[('left x3',f"{e['A']}x{e['L']}")]+=1; continue
    t={k:v for k,v in r['tops'].items() if k.endswith('x3')}; b=max(t,key=t.get); n+=1; same+=b==f"{e['A']}x3"; c[(b,f"{e['A']}x3")]+=1
print('ended in words of three',n,'ended at the best x3 code',same); print('(best, end):',c.most_common())
d=Counter()
for r in by['from12x3']:
    t={k:v for k,v in r['tops'].items() if k.endswith('x3')}; d[max(t,key=t.get)]+=1
print('best x3 code over seeds',d)
g=[]
for r in by['from12x3']:
    t=r['tops']; g.append(t['4x3']/t['12x3'])
g.sort(); print('gain 4x3 over 12x3 quartiles',[round(g[int(len(g)*q)],3) for q in(.1,.25,.5,.75,.9)])
print('--- starting from 4x3: 3x4 better than 4x3 in how many seeds, and who gets there')
for a in [a for a in ('from43','from43k1') if a in by]:
    b=[r for r in by[a] if r['tops']['3x4']>r['tops']['4x3']]; w=[r for r in by[a] if max(r['tops'],key=r['tops'].get)=='3x4']
    print(a,'3x4 beats 4x3:',len(b),'3x4 best of all:',len(w),'end 3x4:',sum(r['end']['A']==3 and r['end']['L']==4 for r in by[a]),'of best-of-all:',sum(r['end']['A']==3 and r['end']['L']==4 for r in w))
    print('   ends where 3x4 is best of all:',Counter(codes(r)[-1] for r in w).most_common())
    print('   paths that moved:',Counter(' -> '.join(codes(r)) for r in by[a] if len(codes(r))>1).most_common())
h=sorted(r['tops']['3x4']/r['tops']['4x3'] for r in by['from43']); print('3x4 over 4x3 quartiles',[round(h[int(len(h)*q)],3) for q in(.1,.25,.5,.75,.9)])
h=sorted(r['tops']['4x4']/r['tops']['4x3'] for r in by['from43']); print('4x4 over 4x3 quartiles',[round(h[int(len(h)*q)],3) for q in(.1,.25,.5,.75,.9)])
print('--- code paths of climbing runs from the soup')
for a in [a for a in ('free','step','three','lucky') if a in by]: print(a,Counter(' -> '.join(codes(r)) for r in by[a] if r['end']['A'] and r['end']['w']>.5*r['best']['G']).most_common(40))
print('--- all code paths, free',Counter(' -> '.join(codes(r)) for r in by['free']).most_common(25))
print('--- does the word length change once words are read? runs from the soup that read words at some time: first word length -> last')
for a in [a for a in by if not a.startswith('from')]:
    c=Counter()
    for r in by[a]:
        l=[x['L'] for x in r['path'] if x['A'] and x['L']>1]
        if l: c[(l[0],r['end']['L'])]+=1
    print(f"{a:9s}",'kept',sum(v for (x,y),v in c.items() if x==y),'changed',sum(v for (x,y),v in c.items() if x!=y),c.most_common(8))
print('--- check: growth of the population over the G of the leading state at the end, quartiles',[round(sorted(r['end']['w']/r['end']['G'] for r in R if r['end']['A'])[int(q*sum(1 for r in R if r['end']['A']))],3) for q in(.05,.25,.5,.75,.95)],'| runs that died out',sum(r['alive']<101 for r in R))
