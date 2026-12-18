import urllib.request,re,html,concurrent.futures as c,os,json
P="PMC2682656 PMC3185426 PMC8053118 PMC7263177 PMC5745554 PMC6003772 PMC10945747 PMC5557888 PMC3063752 PMC2857888 PMC10603101 PMC9094753 PMC7582391 PMC4239201".split()
def get(u): return urllib.request.urlopen(urllib.request.Request(u,headers={'User-Agent':'bibcheck/1.0'}),timeout=60).read().decode('utf-8','replace')
def f(p):
    t='';src=''
    try: t=get(f'https://www.ebi.ac.uk/europepmc/webservices/rest/{p}/fullTextXML');src='epmc'
    except Exception as e: src=f'epmc {e}; '
    if len(t)<5000:
        try:
            j=json.loads(get(f'https://www.ncbi.nlm.nih.gov/research/bionlp/RESTful/pmcoa.cgi/BioC_json/{p}/unicode'))
            j=j if isinstance(j,list) else [j]
            t='\n'.join(q.get('text','') for x in j for d in x['documents'] for q in d['passages']);src+='bioc'
        except Exception as e: src+=f'bioc {e}'
    t=re.sub(r'[ \t\r\n]+',' ',html.unescape(re.sub('<[^>]+>',' ',t)))
    open(f'ft/{p}.txt','w',encoding='utf-8').write(t); return f'{p} {src} {len(t)}'
with c.ThreadPoolExecutor(4) as x:
    for r in x.map(f,P): print(r)
