import re,sys,html
t=open(sys.argv[1],encoding='utf8').read()
t=re.sub(r'<(/?)(p|title|sec|caption|td|tr|article-title)[^>]*>','\n',t);t=re.sub('<[^>]+>','',t);t=html.unescape(t)
print(re.sub(r'\n\s*\n+','\n',t))
