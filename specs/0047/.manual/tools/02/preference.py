"""Smallest preference b with which a first tape survives: (1 + s) * q^n > 1 with q = 1/(1 + (A-1)/b), so b > (A-1) / ((1+s)^(1/n) - 1).
s = how much faster a compartment with the tape grows, n = letters that matter. Also b from measured copying without enzymes: error e at A = 4 gives b = 3(1-e)/e."""
import math
b=lambda A,n,s:(A-1)/((1+s)**(1/n)-1)
for n in (5,10,20):
    print(f'n = {n}'); [print(f'  growth x{1+s:<4}: '+'  '.join(f'A={A}: {b(A,n,s):6.1f}' for A in (2,4,12))) for s in (.1,.5,1,3,10)]
print('measured:',{e:round(3*(1-e)/e,1) for e in (.058,.063,.076,.11,.168,.181)},'; as energy in kT:',{x:round(math.log(x),1) for x in (2,10,15,50)})
print('a later copier pays once the rest of the tape is longer than d/ln 10:',{d:round(d/math.log(10)) for d in (15,30,50,100,150,300)})
