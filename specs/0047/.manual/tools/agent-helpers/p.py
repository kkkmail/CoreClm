import sys,re,html
d=sys.argv[1]
def txt(f):
    t=open(f'{d}/{f}',encoding='utf8',errors='replace').read(); return html.unescape(re.sub(r'\s+',' ',re.sub(r'<[^>]+>',' ',t)))
t=txt('PMC3063752.xml'); print('takeuchi',len(t))
for m in re.finditer(r'0\.81|0\.94',t): print('*',t[max(0,m.start()-600):m.end()+500],'\n')
for s in re.split(r'(?<=[.?!]) ',t):
    if re.search(r'(slow(er|s)?|efficien|multiplicat)',s,re.I) and re.search(r'(DNA-like|transcription|division of labor|dual|trade)',s,re.I): print('-',s[:350])
b=txt('baranov2.xml'); print('=====baranov',len(b))
for s in re.split(r'(?<=[.?!]) ',b):
    if re.search(r'(shorten|reduc|decreas|shrink|longer codon|long codon|complementary interactions)',s,re.I) and re.search('codon|complement',s,re.I): print('-',s[:450])
try:
    import pypdf; r=pypdf.PdfReader(f'{d}/anderson.pdf'); a=' '.join((p.extract_text() or '') for p in r.pages); open(f'{d}/anderson.txt','w',encoding='utf8').write(a); print('anderson',len(a))
except Exception as e: print('pdf',e)
