import json,urllib.request,urllib.parse,time
D="10.1162/artl_a_00064 10.1038/s41467-017-00243-x 10.1371/journal.pcbi.1002024 10.1016/0022-2836(68)90392-6 10.1007/s11084-006-9041-6 10.1186/1745-6150-4-16 10.1016/0303-2647(85)90072-3 10.3390/ijms21197392 10.1103/PhysRevLett.134.068402 10.1093/protein/13.3.149 10.1038/310602a0 10.1021/ja100780p 10.1093/nar/gkab173 10.1093/nar/gkr525 10.7554/eLife.35255 10.1073/pnas.2321592121 10.1021/jacs.9b08808 10.1073/pnas.2208261119 10.1038/nature13900 10.1371/journal.pone.0005708 10.1073/pnas.0603780103".split()
for d in D:
    for a in range(3):
        try:
            m=json.load(urllib.request.urlopen(urllib.request.Request('https://api.crossref.org/works/'+urllib.parse.quote(d,safe=''),headers={'User-Agent':'bibcheck/1.0'}),timeout=30))['message']
            print(d,'|','/'.join(x.get('family','?') for x in m.get('author',[]))[:70],'|',m['title'][0][:70].replace('\n',' '),'|',(m.get('container-title') or ['?'])[0],m.get('volume'),m.get('page') or m.get('article-number'),m['issued']['date-parts'][0][0]); break
        except Exception as e:
            if '429' not in str(e) or a==2: print(d,'ERR',e); break
            time.sleep(3)
