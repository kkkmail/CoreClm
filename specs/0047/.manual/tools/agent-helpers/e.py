import sys,json,time
sys.path.insert(0,'C:/GitHub/CoreClm/specs/0047/.manual/tools')
from collections import Counter
from engine5 import *
B=json.load(open('static7.json'))['full']; seeds=[i for i,w in enumerate(B) if (w[1],w[2])==(4,3) and w[5]>2]
t=time.time(); c=Counter(); ratio=[]; n=0
for s in seeds:
    p=draw(s); best={}
    for A in AS:
        for L in LS:
            if (A,L)==(4,3): continue
            for M in MS:
                if M>limit(int(A),int(L),p): break
                for g in (7,8): v=rate(int(A),int(L),int(M),g,p).max(); best[int(A),int(L)]=max(best.get((int(A),int(L)),0),float(v))
    k=max(best,key=best.get); c[k]+=1; ratio.append(best[4,4]/B[s][0]); n+=1
    if time.time()-t>20: break
print(n,'runner-up when 4x3 is best',c.most_common(8)); print('4x4 relative to 4x3 median',np.median(ratio))
