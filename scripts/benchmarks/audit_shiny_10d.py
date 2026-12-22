"""Static checks only: does not execute R, Shiny or browser."""
import collections, hashlib, json, pathlib, re, sys
root=pathlib.Path(sys.argv[1]); out=pathlib.Path(sys.argv[2]); old=pathlib.Path(sys.argv[3])
s=(root/'inst/shiny/app.R').read_text(); ns=(root/'NAMESPACE').read_text(); ex=set(re.findall(r'^export\(([^)]+)\)',ns,re.M))
issues=[]
def scan(text):
    q=None; esc=False; comment=False; st=[]
    for i,c in enumerate(text):
        if comment:
            if c=='\n':comment=False
        elif q:
            if esc:esc=False
            elif c=='\\':esc=True
            elif c==q:q=None
        elif c=='#':comment=True
        elif c in "'\"`":q=c
        elif c in '([{':st.append(c)
        elif c in ')]}':
            if not st or st.pop()!='([{'[')]}'.index(c)]:return f'mismatch at {i}'
    return 'unterminated string/delimiter' if st or q else None
for p in [root/'inst/shiny/app.R',root/'inst/shiny-legacy/app.R']:
    problem=scan(p.read_text())
    if problem:issues.append(f'{p.name}: {problem}')
inputs=re.findall(r"(?:radioButtons|fileInput|selectInput|selectizeInput|numericInput|checkboxInput|actionButton)\('([^']+)'",s)
outputs=re.findall(r"(?:verbatimTextOutput|tableOutput|plotOutput|uiOutput|downloadButton|plotlyOutput)\('([^']+)'",s)
server_outputs=re.findall(r'output\$([A-Za-z_][A-Za-z0-9_]*)\s*<-',s)
refs=set(re.findall(r'input\$([A-Za-z_][A-Za-z0-9_]*)',s))
api=set(re.findall(r'\b(rsm_[A-Za-z0-9_]+)\s*\(',s))
for label,ids in [('inputs',inputs),('outputs',outputs),('server outputs',server_outputs)]:
    if len(ids)!=len(set(ids)):issues.append('duplicate '+label)
if refs-set(inputs):issues.append('unmapped input references: '+str(sorted(refs-set(inputs))))
if set(outputs)!=set(server_outputs):issues.append('output mismatch: '+str(sorted(set(outputs)^set(server_outputs))))
if api-ex:issues.append('nonexported API calls: '+str(sorted(api-ex)))
if not (root/'inst/shiny/www/rsm.css').is_file():issues.append('missing stylesheet')
if not (root/'inst/shiny-legacy/app.R').read_bytes()==(old/'inst/shiny/app.R').read_bytes():issues.append('legacy app modified')
oldfiles={str(p.relative_to(old)):p for p in old.rglob('*') if p.is_file()}; newfiles={str(p.relative_to(root)):p for p in root.rglob('*') if p.is_file()}
removed=sorted(oldfiles.keys()-newfiles.keys()); changed=sorted(k for k in oldfiles.keys()&newfiles.keys() if oldfiles[k].read_bytes()!=newfiles[k].read_bytes()); added=sorted(newfiles.keys()-oldfiles.keys())
if removed:issues.append('removed files: '+str(removed))
if any(k.startswith('R/') and k!='R/shiny.R' for k in changed):issues.append('unexpected statistical R change')
# Static ID scan cannot infer dynamic input names; document their indexed prefixes.
result=dict(tabs=len(re.findall(r"tabPanel\('",s)),static_inputs=len(inputs),output_bindings=len(outputs),api_calls=len(api),api_names=sorted(api),dynamic_input_prefixes=['cost_','goal_','low_','high_'],legacy_sha256=hashlib.sha256((root/'inst/shiny-legacy/app.R').read_bytes()).hexdigest(),added=added,changed=changed,removed=removed,issues=issues,r_runtime='NOT RUN',browser='NOT RUN')
out.mkdir(parents=True,exist_ok=True); (out/'shiny_static.json').write_text(json.dumps(result,indent=2,ensure_ascii=False)+'\n'); print(json.dumps(result,indent=2,ensure_ascii=False)); sys.exit(bool(issues))
