import sys,time,numpy as np
from ladder import *
t=time.time()
for s in range(int(sys.argv[1]),int(sys.argv[2])):
    p=draw(s); ka,Q,M=tables(p); G=ka*Q; b=np.unravel_index(G.argmax(),SHAPE); t=time.time()
    print(s,'best',CS[b[0]],RS[b[1]],ZS[b[2]],f'{AS[b[3]]}x{LS[b[4]]}',round(G.max(),2),end=' | ')
    if len(sys.argv)>3:
        ka,Q,M,S,hi=simulate(p,int(sys.argv[3]),8,int(sys.argv[3])//20,s); u=S[-1]; e=np.unravel_index(u.argmax(),SHAPE); print('end',CS[e[0]],RS[e[1]],ZS[e[2]],f'{AS[e[3]]}x{LS[e[4]]}',round(G[e],2),'occ',hi,round(time.time()-t,1),'s',end='')
    print()
