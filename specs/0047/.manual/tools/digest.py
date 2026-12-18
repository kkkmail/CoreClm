import json,sys,re
raw=open(sys.argv[1],encoding='utf-8').read()
try: d=json.loads(raw)
except Exception:
    i=raw.find('[{"topics"'); d=json.JSONDecoder().raw_decode(raw[i:])[0]
if isinstance(d,dict): d=d.get('result',d)
if isinstance(d,str): d=json.loads(d)
from collections import Counter
tot=Counter()
for n,g in enumerate(d):
    v={x['id']:x for x in (g['check'] or {}).get('verdicts',[])}
    for f in g['found']:
        o=open(f"dig_{f['topic']}.md",'w',encoding='utf-8'); o.write(f"# {f['topic']}\n")
        for x in f['findings']:
            c=v.get(x['id']); tot[(c or {}).get('verdict','NO VERDICT')]+=1
            o.write(f"\n## {x['id']} [{(c or {}).get('verdict','NO VERDICT')}] ({x['access']})\n{x['citation']} | {x['url']}\n")
            if c and c['correctedCitation']: o.write(f"CIT FIX: {c['correctedCitation']}\n")
            o.write(("CLAIM: "+(c['correctedClaim'] if c and c['correctedClaim'] else x['claim']))+"\n")
            o.write("BEARING: "+x['bearing']+"\n")
        o.write("\n# EQUATIONS\n"+"\n".join('- '+e for e in f['modelEquations'])+"\n# AGAINST\n"+"\n".join('- '+e for e in f['against'])+"\n# NOT FOUND\n"+"\n".join('- '+e for e in f['notFound'])+"\n")
        o.close()
    open(f"dig_missing_{n}.md",'w',encoding='utf-8').write("\n".join('- '+m for m in (g['check'] or {}).get('missing',[])))
print(tot)
