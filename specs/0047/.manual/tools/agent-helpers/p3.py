import sys,re
a=open(sys.argv[1]+'/anderson.txt',encoding='utf8').read(); a=re.sub(r'\s+',' ',a)
for m in re.finditer(r'\d+\.\d ?(\(|±|%|\x06|6)|Table \d|efficienc',a):
    pass
for k in ('Table 1','Table 2','Table 3','68','30.2','11.2','5.7'):
    for m in list(re.finditer(re.escape(k),a))[:4]: print(k,'::',a[max(0,m.start()-260):m.end()+420],'\n')
