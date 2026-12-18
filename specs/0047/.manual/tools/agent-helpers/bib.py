import json,urllib.request,concurrent.futures as c
D="""1 10.1073/pnas.97.8.4112
2 10.1098/rsif.2018.0159
3 10.1073/pnas.0912628107
4 10.1162/artl_a_00064
5 10.1038/s41467-017-00243-x
6 10.1371/journal.pcbi.1002024
7 10.1021/jacs.9b11239
8 10.3390/life7040041
9 10.1016/0022-2836(68)90392-6
10 10.1098/rspb.2003.2355
11 10.1007/s00239-004-0224-3
12 10.1186/1745-6150-4-44
13 10.1007/s11084-006-9041-6
14 10.1186/1745-6150-4-16
15 10.1016/0303-2647(85)90072-3
16 10.1016/j.jtbi.2007.07.029
17 10.3390/ijms21197392
18 10.1103/PhysRevLett.134.068402
19 10.1093/protein/13.3.149
20 10.1038/310602a0
21 10.1021/ja100780p
22 10.1093/nar/gkab173
23 10.1093/nar/gkr525
24 10.7554/eLife.35255
25 10.1073/pnas.2321592121
26 10.1021/jacs.9b08808
27 10.1073/pnas.2208261119
28 10.1038/nature13900
29 10.1371/journal.pone.0005708
30 10.1073/pnas.0603780103""".splitlines()
def f(l):
    n,d=l.split(' ',1)
    try:
        r=urllib.request.Request('https://api.crossref.org/works/'+urllib.request.quote(d,safe=''),headers={'User-Agent':'bibcheck/1.0'})
        m=json.load(urllib.request.urlopen(r,timeout=40))['message']
        return f"{n} {'/'.join(a.get('family','?') for a in m.get('author',[]))[:90]} | {m['title'][0][:90]} | {(m.get('container-title') or ['?'])[0]} {m.get('volume')}:{m.get('page') or m.get('article-number')} ({m['issued']['date-parts'][0][0]})"
    except Exception as e: return f"{n} {d} ERR {e}"
with c.ThreadPoolExecutor(5) as x:
    for r in x.map(f,D): print(r)
