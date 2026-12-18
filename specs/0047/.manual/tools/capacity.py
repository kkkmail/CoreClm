"""Closed-form check: for load kappa = mu(A)/log2(A), the best zeta and R depend on the encoding only through kappa (costs aside)."""
import numpy as np, math
Z0=50/3; h=lambda z:1+z/Z0+(z/Z0)**2/2
for k in (.2,.1,.06,.05,.04,.02,.01,.005,.0025):
    z=np.linspace(0,2000,2000001); R=h(z)*np.exp(-k*z); i=R.argmax(); print(f'kappa={k:<7} zeta*={z[i]:7.1f}  R={R[i]:8.2f}  kappa*zeta*={k*z[i]:.2f}')
print('threshold kappa for any information at all: h\'(0)/h(0) =',1/Z0)
print('letters: mu(A)/mu(4) must stay below log2(A)/2 for A to beat 4:',{A:round(math.log2(A)/2,3) for A in (2,3,5,6,8,10,12)})
