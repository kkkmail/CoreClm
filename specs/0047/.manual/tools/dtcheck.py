"""Does the time step change the path? Same parameter sets, dt = 1, 2, 4, 8, and two random seeds at dt = 8."""
from concurrent.futures import ProcessPoolExecutor
from dynscan import draw
from engine import *
def job(a):
    ps,dt,seed=a; s,f=simulate(draw(ps),epochs=200_000,dt=dt,every=4000,seed=seed); path=[]
    for r in describe(s,f,4000):
        if r[1]=='extinct': path.append('extinct'); break
        k=f'{r[1]}x{r[2]} M{r[3]} s{r[4]}'
        if not path or path[-1].split('@')[0]!=k: path.append(f'{k}@{r[0]//1000}k')
    return ps,dt,seed,path,float(describe(s[-1:],f[-1:],0)[0][6])
if __name__=='__main__':
    jobs=[(ps,dt,1) for ps in (0,4,8,12) for dt in (1,2,4,8)]+[(ps,8,2) for ps in (0,4,8,12)]
    with ProcessPoolExecutor(16) as ex:
        for ps,dt,seed,path,z in ex.map(job,jobs): print(f'set {ps:2d} dt {dt} seed {seed} zeta {z:5.1f}',' -> '.join(path))
