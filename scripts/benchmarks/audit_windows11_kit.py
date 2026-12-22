"""Independent static checks only; does not execute R or PowerShell."""
import csv, hashlib, json, pathlib, re, sys, tarfile, zipfile
old, root, ev = map(pathlib.Path, sys.argv[1:4]); ev.mkdir(exist_ok=True,parents=True)
def inv(p): return {str(x.relative_to(p)):hashlib.sha256(x.read_bytes()).hexdigest() for x in p.rglob('*') if x.is_file()}
a,b=inv(old),inv(root); removed=sorted(a.keys()-b.keys()); added=sorted(b.keys()-a.keys()); changed=sorted(k for k in a.keys()&b.keys() if a[k]!=b[k]); protected=[k for k in removed+changed if k.startswith(('R/','man/','tests/','inst/shiny/','inst/shiny-legacy/')) or k=='NAMESPACE']
s=(root/'scripts/VALIDATE_WINDOWS11.R').read_text(); ps=(root/'scripts/windows11/VALIDAR_WINDOWS11.ps1').read_text(); md=(root/'docs/11A/GATES.md').read_text(); ids=set(re.findall(r'G\d{2}_[a-z_]+',s)); declared=set(re.findall(r'G\d{2}_[a-z_]+',md)); refs=set(re.findall(r"'([A-Z][A-Z0-9_]+\.R)'",s)); missing=sorted(f for f in refs if not (root/'scripts'/f).is_file());
assert not removed and not protected and len(ids)==23 and ids==declared and not missing
rows=list(csv.DictReader((root/'scripts/windows11/REVISAO_MANUAL.csv').open())); assert all(r['status']=='PENDING' and r['gate'] in ids for r in rows)
# Spec fixtures: this is a reference truth table for future R execution, not a test of R code.
fixtures=[(0,False,False,'PASS'),(0,True,False,'REVIEW'),(0,False,True,'REVIEW'),(0,True,True,'REVIEW'),(1,False,False,'FAIL'),(127,True,True,'FAIL')]
for code,warn,review,expected in fixtures:
    ref='FAIL' if code else ('REVIEW' if warn or review else 'PASS'); assert ref==expected
with (ev/'policy_reference_cases.csv').open('w',newline='') as f:
    w=csv.writer(f);w.writerow(['exit_code','warning_detected','manual_review_required','expected_status']);w.writerows(fixtures)
assert "record('G23_release','BLOCKED'" in s and 'NOT APPROVED' in ps and 'NOT APPROVED' in s
# Scan the new nested R worker using the same lexical principle as the package static audit.
def balanced(txt):
    stack=[]; q=None; esc=False; comment=False
    for c in txt:
        if comment:
            if c=='\n': comment=False
            continue
        if q:
            if esc: esc=False
            elif c=='\\': esc=True
            elif c==q: q=None
            continue
        if c=='#': comment=True
        elif c in "'\"`": q=c
        elif c in '([{': stack.append(c)
        elif c in ')]}':
            if not stack or stack.pop()!='([{'[')]}'.index(c)]: return False
    return not stack and q is None
assert balanced((root/'scripts/windows11/worker.R').read_text())
assert 'Get-FileHash' in ps and ps.index('if ($actual -ne $expected)')<ps.index('-xzf $archive')
assert 'R_LIBS_USER' in ps and 'empty-site' in ps and 'reports.zip' in ps
report=dict(removed=removed,added=added,changed=changed,protected_changes=protected,gates=len(ids),manual_checklist_rows=len(rows),reference_policy_cases=len(fixtures),referenced_validators=sorted(refs),missing_validators=missing,worker_lexical_delimiters='PASS',R_runtime='NOT RUN',PowerShell_runtime='NOT RUN',policy_fixtures='Python specification only, not R execution')
(ev/'audit_11a.json').write_text(json.dumps(report,indent=2)+'\n'); print(json.dumps(report,indent=2))
