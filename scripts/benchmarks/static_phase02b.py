import pathlib,re,json,sys,collections,zipfile,hashlib
root=pathlib.Path(sys.argv[1]); out=pathlib.Path(sys.argv[2]); out.mkdir(parents=True,exist_ok=True)
R=list(root.glob('R/*.R')); T=list(root.glob('tests/testthat/*.R')); S=list(root.glob('scripts/*.R'))
# lexical delimiter scan; not the R parser
issues=[]
def scan(p,s):
 stack=[]; q=None; esc=False; comment=False
 for i,c in enumerate(s):
  if comment:
   if c=='\n':comment=False
   continue
  if q:
   if esc:esc=False
   elif c=='\\':esc=True
   elif c==q:q=None
   continue
  if c=='#':comment=True
  elif c in "\"'`":q=c
  elif c in '([{':stack.append(c)
  elif c in ')]}':
   if not stack or stack.pop()!='([{'[')]}'.index(c)]:
    issues.append(f'{p}: mismatched delimiter at {i}');return
 if stack or q:issues.append(f'{p}: unterminated quote/delimiter')
for p in R+T+S:scan(p,p.read_text())
for p in root.glob('vignettes/*.Rmd'):
 for n,s in enumerate(re.findall(r'^```\{r[^\n]*\}\s*\n(.*?)^```',p.read_text(),re.M|re.S)):scan(f'{p} chunk {n}',s)
ns=(root/'NAMESPACE').read_text(); exports=re.findall(r'^export\(([^)]+)\)',ns,re.M); s3=re.findall(r'^S3method\(([^,]+),([^)]+)\)',ns,re.M)
defs=collections.Counter(n for p in R for n in re.findall(r'^\s*([.A-Za-z][.\w]*)\s*<-\s*function\s*\(',p.read_text(),re.M))
# filter indented local functions from duplicate audit: top-level only
D=collections.Counter(n for p in R for n in re.findall(r'^([.A-Za-z][.\w]*)\s*<-\s*function\s*\(',p.read_text(),re.M))
alias=set(n for p in root.glob('man/*.Rd') for n in re.findall(r'\\alias\{([^}]+)\}',p.read_text()))
missing=[x for x in exports if D[x]!=1]; undocumented=[x for x in exports if x not in alias]; missing_s3=[f'{a}.{b}' for a,b in s3 if D[f'{a}.{b}']!=1]
result=dict(version=re.search(r'^Version:\s*(.+)$',(root/'DESCRIPTION').read_text(),re.M).group(1),R_files=len(R),R_lines=sum(len(x.read_text().splitlines()) for x in R),test_files=len(T),test_cases=sum(len(re.findall(r'test_that\s*\(',x.read_text())) for x in T),Rd_files=len(list(root.glob('man/*.Rd'))),vignettes=len(list(root.glob('vignettes/*.Rmd'))),exports=len(exports),S3_methods=len(s3),delimiter_issues=issues,missing_or_duplicate_exports=missing,undocumented_exports=undocumented,missing_S3=missing_s3,duplicate_top_level=[n for n,c in D.items() if c>1],R_runtime='NOT RUN')
(out/'phase02b_static.json').write_text(json.dumps(result,indent=2)+'\n');print(json.dumps(result,indent=2))
if any([issues,missing,undocumented,missing_s3,result['duplicate_top_level']]):sys.exit(1)
