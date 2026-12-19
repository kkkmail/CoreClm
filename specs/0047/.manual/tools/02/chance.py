"""How large a first copier can chance find? Longest chain m for which (number of tries) x (chance of one try) = 1, so m = log10(tries) / cost, with the cost of one part in decades
    cost = f * (H + hand) / ln 10 + log10(1/g)
H = entropy of the pool of blocks (exp H = effective number of block types); hand = -(1 - gly) * ln((1+|eta|)/2), only blocks that have a hand pay it; f = share of the parts that must be
exactly right; g = chance that a growing chain gets one more block (Flory: mean length = (1+g)/(1-g)). Pool: mean relative abundances, Higgs & Pudritz 2009, Table 2 as recomputed
in .artifacts/02/research/chance-size.md."""
import math
AA=dict(Gly=1.0,Ala=.4970,Asp=.1633,Glu=.1153,Val=.0724,Pro=.0437,Ser=.0286,Ile=.0226,Leu=.0116,Thr=.0008); NT=dict(A=1,C=1,G=1,U=1)
def H(p): t=sum(p.values()); return -sum(x/t*math.log(x/t) for x in p.values() if x>0)
def hand(p,eta): return (1-p.get('Gly',0)/sum(p.values()))*-math.log((1+abs(eta))/2)
def g_of(mean): return (mean-1)/(mean+1)
def cost(p,eta,f,mean): return (f*(H(p)+hand(p,eta))+math.log(1/g_of(mean)))/math.log(10)
if __name__=='__main__':
    print(f'ten early amino acids: effective number exp(H) = {math.exp(H(AA)):.2f}; with both hands {math.exp(H(AA)+hand(AA,0)):.2f}; nucleotides 4, with both hands 8')
    for name,p in (('amino acids',AA),('nucleotides',NT)):
        print(f'\n{name}: longest chain found once, at 10^30 / 10^40 / 10^50 tries (cost per part in decades); ee = 0 and ee = 1')
        for f in (1.0,.4):
            for mean in (2,10):
                print(f'  share that must be right {f:3.1f}, mean chain {mean:2d}: '+' | '.join(f"ee={e}: cost {cost(p,e,f,mean):.2f} -> "+' / '.join(f'{t/cost(p,e,f,mean):.0f}' for t in (30,40,50)) for e in (0,1)))
    c=[cost(AA,0,f,m) for f in (1,.4) for m in (2,10)]; print('\nten times more tries adds',' to '.join(f'{1/x:.1f}' for x in (max(c),min(c))),'parts')
    print('gain in length from a one-handed pool, all parts fixed, mean 10:',round(cost(AA,0,1,10)/cost(AA,1,1,10),2),'x (amino acids)',round(cost(NT,0,1,10)/cost(NT,1,1,10),2),'x (nucleotides)')
    print('short tapes are everywhere: tries needed for one given chain of 5, 10, 15 parts, mean chain 2: 10^'+', 10^'.join(f'{n*cost(AA,0,1,2):.0f}' for n in (5,10,15)))
    print('\nQT45: abundance 9.5e-17 in random pools -> one per',f'{1/9.5e-17:.1e}','random 45-mers =',f'{1/9.5e-17/6.022e23*45*330*1e3:.2f}','mg; decades',round(-math.log10(9.5e-17),1),'; against 45 letters x log10(4) =',round(45*math.log10(4),1))
    for e,n in ((.059,45),(.026,288),(.109,182)): print(f'  copier of {n} letters with error {e}: advantage needed if all letters matter {math.exp(-n*math.log(1-e)):.3g}, if 40% matter {math.exp(-.4*n*math.log(1-e)):.3g}')
