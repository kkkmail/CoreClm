import sys,re,html
d=sys.argv[1]
t=open(f'{d}/baranov2.xml',encoding='utf8',errors='replace').read(); b=html.unescape(re.sub(r'\s+',' ',re.sub(r'<[^>]+>',' ',t)))
i=b.find('Codon Size Reduction as the Origin'); print(b[i:i+3800]); print('-----')
for m in re.finditer(r'(size penalt|penal|smaller genome|economi|resource|energy|cost|faster replic|replicat\w+ (rate|speed|faster)|advantage|decoding apparatus|accura)',b): print('*',b[max(0,m.start()-180):m.end()+220].replace('\n',' '),'\n')
