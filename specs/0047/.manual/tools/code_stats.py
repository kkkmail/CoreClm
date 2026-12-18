import csv, sys, math
from collections import Counter, defaultdict
rows=[{k.strip():v.strip() for k,v in r.items()} for r in csv.DictReader(open(sys.argv[1],encoding='utf-8-sig'))]
code={r['Codon']:r['AminoAcid'] for r in rows}
assert len(code)==64
B='ACGT'
deg=Counter(code.values()); print('meanings',len(deg),sorted(deg.items(),key=lambda x:-x[1]))
H=lambda c:-sum(n/64*math.log2(n/64) for n in c.values())
print('H(aa) bits',H(deg))
# doublet boxes
full=[p for p in (a+b for a in B for b in B) if len({code[p+x] for x in B})==1]
print('full 4-fold boxes',len(full),full)
split=[p for p in (a+b for a in B for b in B) if p not in full]
for p in split: print(p,[code[p+x] for x in B])
yy=sum(code[p+'C']==code[p+'T'] for p in (a+b for a in B for b in B)); rr=sum(code[p+'A']==code[p+'G'] for p in (a+b for a in B for b in B))
print('C=T same',yy,'/16; A=G same',rr,'/16')
# mutual information for each position and subsets
def cond(pos):
    g=defaultdict(Counter)
    for c,a in code.items(): g[tuple(c[i] for i in pos)][a]+=1
    return sum(sum(k.values())/64*(-sum(n/sum(k.values())*math.log2(n/sum(k.values())) for n in k.values())) for k in g.values())
h=H(deg)
for pos in [(0,),(1,),(2,),(0,1),(0,2),(1,2)]: print('I(aa;pos',[p+1 for p in pos],')=',round(h-cond(pos),3),'bits')
print('info added by pos3 given 1,2:',round(cond((0,1)),3),' max 2 bits')
print('pos1 given 2,3:',round(cond((1,2)),3),' pos2 given 1,3:',round(cond((0,2)),3))
for i in range(3):
    s=t=0
    for c in code:
        for b in B:
            if b!=c[i]:
                t+=1; s+=code[c[:i]+b+c[i+1:]]==code[c]
    print('synonymous fraction pos',i+1,s,'/',t,round(s/t,3))
# collapsing pos3 to Y/R or to nothing
print('meanings if pos3 ignored, majority:',len({Counter(code[p+x] for x in B).most_common(1)[0][0] for p in (a+b for a in B for b in B)}))
cls={}
exact=all(len({code[p+x] for x in 'CT'})==1 for p in (a+b for a in B for b in B))
print('pos3 as Y / A / G reproduces code exactly:',exact,'-> distinct classes used 3 x 16 = 48')
print('YR only exceptions:',[(p,code[p+'A'],code[p+'G']) for p in (a+b for a in B for b in B) if code[p+'A']!=code[p+'G']])
