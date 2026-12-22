"""Static verification of the current source documentation; not an R parser."""
import csv,re,sys,json
from pathlib import Path
from html.parser import HTMLParser
root=Path(sys.argv[1] if len(sys.argv)>1 else '.').resolve()
with (root/'docs/10A/api_coverage.csv').open(encoding='utf-8') as h: rows=list(csv.DictReader(h))
exports=re.findall(r'^export\(([^)]+)\)',(root/'NAMESPACE').read_text(),re.M)
assert len(exports)==len(set(exports))==len(rows)
assert set(exports)=={r['function'] for r in rows}
for r in rows:
    f=r['function']; path=root/r['source']; s=path.read_text(); line=int(r['line'])
    assert re.match(re.escape(f)+r'\s*<-\s*function\s*\(',s.splitlines()[line-1])
    assert '\\alias{'+f+'}' in (root/r['help']).read_text()
    assert (root/'vignettes'/(r['owner']+'.Rmd')).exists() or r['owner_status'].startswith('planned')
class Links(HTMLParser):
    def __init__(self): super().__init__(); self.href=[]
    def handle_starttag(self,t,a):
        if t=='a': self.href.extend(v for k,v in a if k=='href')
p=root/'docs/index.html'; l=Links(); l.feed(p.read_text())
assert all((p.parent/x).exists() for x in l.href)
print(json.dumps({'exports_mapped':len(rows),'relative_links_checked':len(l.href),'R_runtime':'NOT RUN'},indent=2))
