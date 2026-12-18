import re,sys
sys.stdout.reconfigure(encoding='utf-8')
f,p,w,k=sys.argv[1],sys.argv[2],int(sys.argv[3]),int(sys.argv[4])
t=re.sub(r'\s+',' ',open('ft/'+f,encoding='utf-8',errors='replace').read()); last=-9999;n=0
for m in re.finditer(p,t,re.I):
    if m.start()-last<w: continue
    last=m.start(); n+=1; print(' >>',t[max(0,m.start()-w):m.end()+w])
    if n>=k: break
if not n: print(' (none)')
