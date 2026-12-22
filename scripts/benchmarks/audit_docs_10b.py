"""Lexical documentation audit, not R parsing or runtime validation."""
import csv, re, json, sys, hashlib
from pathlib import Path
from html.parser import HTMLParser
root=Path(sys.argv[1]).resolve(); out=Path(sys.argv[2]).resolve(); out.mkdir(parents=True,exist_ok=True)
rows=list(csv.DictReader((root/'docs/10A/api_coverage.csv').open(encoding='utf-8')))
exports=re.findall(r'^export\(([^)]+)\)',(root/'NAMESPACE').read_text(),re.M)
assert len(exports)==len(set(exports))==len(rows) and set(exports)=={x['function'] for x in rows}
files=sorted((root/'vignettes').glob('*.Rmd')); assert len(files)==12
texts={p.stem:p.read_text(encoding='utf-8') for p in files}
blocks={n:re.findall(r'^```\{r([^\n]*)\}\s*\n(.*?)^```',s,re.M|re.S) for n,s in texts.items()}
assert all(sum(x.startswith(' setup,') for x,_ in a)==1 for a in blocks.values())
# Comment-only mentions distinguished from executable-looking lexical calls.
def code(a): return '\n'.join(re.sub(r'^\s*#.*$','',s,flags=re.M) for _,s in a)
def call(f,s): return bool(re.search(r'(?<![\w.])'+re.escape(f)+r'\s*\(',s))
allcode={n:code(a) for n,a in blocks.items()}
maincode={n:code([(h,s) for h,s in a if re.search(r'\beval\s*=\s*TRUE\b',h) and not h.startswith(' setup,')]) for n,a in blocks.items()}
for r in rows:
 f=r['function']; assert re.match(re.escape(f)+r'\s*<-\s*function\s*\(', (root/r['source']).read_text().splitlines()[int(r['line'])-1]); assert '\\alias{'+f+'}' in (root/r['help']).read_text()
 r['owner_status']='authored; runtime pending'; r['mentioned_in']=';'.join(n for n,s in texts.items() if re.search(r'(?<![\w.])'+re.escape(f)+r'(?![\w.])',s)); r['owner_call_present']=call(f,allcode[r['owner']]); r['owner_main_call_present']=call(f,maincode[r['owner']]); r['any_main_call_present']=any(call(f,s) for s in maincode.values()); r['runtime']='NOT RUN'
keys=set(re.findall(r'@\w+\{([^,]+),',(root/'vignettes/references.bib').read_text())); citations=set(re.findall(r'(?<!\w)@([A-Z][A-Za-z0-9]+)', '\n'.join(texts.values())))
assert keys==citations
unknown=set(re.findall(r'\b(rsm_[A-Za-z0-9_]+|run_rsm_app)\s*\(', '\n'.join(allcode.values())))-set(exports); assert not unknown,unknown
class Links(HTMLParser):
 def __init__(self): super().__init__(); self.href=[]
 def handle_starttag(self,t,a):
  if t=='a': self.href.extend(v for k,v in a if k=='href')
p=root/'docs/index.html'; l=Links(); l.feed(p.read_text()); assert all((p.parent/x).exists() for x in l.href); assert all('../vignettes/'+n+'.Rmd' in l.href for n in texts)
with (out/'api_coverage.csv').open('w',encoding='utf-8',newline='') as f:
 w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
with (out/'vignette_inventory.csv').open('w',encoding='utf-8',newline='') as f:
 w=csv.writer(f);w.writerow(['vignette','source_lines','chunks','main_chunks_including_session','supplementary_chunks','runtime','sha256'])
 for p in files:
  a=blocks[p.stem]; n=sum(bool(re.search(r'\beval\s*=\s*TRUE\b',h)) and not h.startswith(' setup,') for h,_ in a)
  w.writerow([p.name,len(texts[p.stem].splitlines()),len(a),n,len(a)-n-1,'NOT RUN',hashlib.sha256(p.read_bytes()).hexdigest()])
result={'vignettes':len(files),'revised':9,'new':3,'exports':len(rows),'with_mention':sum(bool(r['mentioned_in']) for r in rows),'owner_noncomment_call':sum(r['owner_call_present'] for r in rows),'owner_main_call':sum(r['owner_main_call_present'] for r in rows),'any_main_call':sum(r['any_main_call_present'] for r in rows),'main_chunks_including_session':sum(sum(bool(re.search(r'\beval\s*=\s*TRUE\b',h)) and not h.startswith(' setup,') for h,_ in a) for a in blocks.values()),'all_chunks':sum(map(len,blocks.values())),'bibliography_keys':len(keys),'unresolved_citation_keys':sorted(citations-keys),'unused_keys':sorted(keys-citations),'unknown_public_call_names':sorted(unknown),'portal_links_checked':len(l.href),'R_runtime':'NOT RUN'}
(out/'documentation_audit.json').write_text(json.dumps(result,indent=2)+'\n'); print(json.dumps(result,indent=2))
