from pathlib import Path
from bs4 import BeautifulSoup
from urllib.parse import urlsplit,unquote
import csv,json,sys,hashlib,tarfile,re
from functools import lru_cache
root=Path(sys.argv[1]).resolve(); out=Path(sys.argv[2]).resolve(); old=Path(sys.argv[3]).resolve()
files=[root/'docs/index.html',root/'docs/10C/index.html',*sorted((root/'docs/10E').rglob('*.html'))]
@lru_cache(None)
def parsed(f):return BeautifulSoup(f.read_text(),'html.parser')
@lru_cache(None)
def ids(f):return {a.get('id') for a in parsed(f).find_all(id=True)}
issues=[]; total=0
for f in files:
 for a in parsed(f).find_all('a',href=True):
  href=a['href']; u=urlsplit(href)
  if u.scheme or u.netloc:continue
  total+=1; dest=(f.parent/unquote(u.path)).resolve() if u.path else f
  if not dest.exists():issues.append((str(f.relative_to(root)),href,'missing'))
  elif u.fragment and dest.suffix=='.html' and dest.is_file() and unquote(u.fragment) not in ids(dest):issues.append((str(f.relative_to(root)),href,'missing anchor'))
with tarfile.open(old) as t:
 prior={m.name.removeprefix('rsmFlow/'):hashlib.sha256(t.extractfile(m).read()).hexdigest() for m in t.getmembers() if m.isfile()}
current={str(p.relative_to(root)):hashlib.sha256(p.read_bytes()).hexdigest() for p in root.rglob('*') if p.is_file()}
removed=sorted(prior.keys()-current.keys()); added=sorted(current.keys()-prior.keys()); changed=sorted(k for k in prior.keys()&current.keys() if prior[k]!=current[k]);
core=[k for k in changed+removed if k.startswith(('R/','tests/','man/','inst/')) or k=='NAMESPACE']
result=dict(html_files=len(files),local_links=total,link_issues=issues,removed=removed,added=added,changed=changed,core_changes=core,api_runtime='NOT RUN')
(out/'documentation_audit.json').write_text(json.dumps(result,ensure_ascii=False,indent=2)+'\n'); print(json.dumps({k:v if k not in ['added','changed'] else len(v) for k,v in result.items()},ensure_ascii=False,indent=2))
if issues or removed or core:sys.exit(1)
