import json,sys,re
for r in json.load(open(sys.argv[1],encoding='utf8'))['resultList']['result'][:int(sys.argv[2]) if len(sys.argv)>2 else 8]:
    a=re.sub('<[^>]+>','',r.get('abstractText') or '')
    print('##',r.get('title'),'|',(r.get('authorString') or '')[:80],r.get('pubYear'),r.get('doi'),r.get('pmcid'),r.get('isOpenAccess'));print('  ',a[:1500])
