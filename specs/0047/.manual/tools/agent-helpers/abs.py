import json,urllib.request,urllib.parse,concurrent.futures as c,re
Q={'kim2020':'DOI:"10.1021/jacs.9b11239"','murphy2000':'EXT_ID:10775656','joyce1984':'EXT_ID:6462250','kozlov1998':'DOI:"10.1073/pnas.95.23.13448"','gardner2003':'EXT_ID:12816657','szathmary1991':'EXT_ID:1719561','anderson2002':'DOI:"10.1016/s1074-5521(02)00094-7"','debenedictis':'DOI:"10.7554/eLife.76941"','baranov':'DOI:"10.1371/journal.pone.0005708"','tupper':'DOI:"10.3390/life7040041"','butler':'DOI:"10.1103/PhysRevE.80.032901"','frankfroese':'DOI:"10.1007/s11084-018-9559-4"','kawabe12letter':'TITLE:"12-letter supernumerary DNA"','soto':'DOI:"10.1016/0303-2647(85)90072-3"','jerome':'DOI:"10.1073/pnas.2208261119"','wu2005':'DOI:"10.1007/s00239-004-0224-3"','takeuchi2017':'DOI:"10.1038/s41467-017-00243-x"','markovitch':'DOI:"10.1162/artl_a_00064"'}
def f(kv):
    k,q=kv
    u='https://www.ebi.ac.uk/europepmc/webservices/rest/search?format=json&resultType=core&pageSize=2&query='+urllib.parse.quote(q)
    try:
        r=json.load(urllib.request.urlopen(urllib.request.Request(u,headers={'User-Agent':'bibcheck/1.0'}),timeout=40))['resultList']['result']
        return '\n'.join(f"### {k} | {x.get('title')} | {x.get('pmcid')} {x.get('doi')}\n{re.sub('<[^>]+>','',x.get('abstractText') or 'NO ABSTRACT')}" for x in r[:1]) or k+' none'
    except Exception as e: return f'{k} ERR {e}'
with c.ThreadPoolExecutor(5) as x:
    for r in x.map(f,Q.items()): print(r,'\n')
