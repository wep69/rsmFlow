"""Independent fixture: extract literal escape mapping from R source, not an R execution."""
from pathlib import Path
import ast, re, json, shutil, subprocess, tempfile, sys
root = Path(sys.argv[1]); out=Path(sys.argv[2]); out.mkdir(parents=True,exist_ok=True)
s=(root/'R/scientific_tables.R').read_text()
line=next(x for x in s.splitlines() if 'special <- setNames' in x)
items=[ast.literal_eval(x) for x in re.findall(r"'(?:\\.|[^'\\])*'", line)]
assert len(items)==24
mapping=dict(zip(items[12:],items[:12]))
expected={'\\':r'\textbackslash{}','{':r'\{','}':r'\}','%':r'\%','&':r'\&','#':r'\#','$':r'\$','_':r'\_','^':r'\textasciicircum{}','~':r'\textasciitilde{}','<':r'\textless{}','>':r'\textgreater{}'}
assert mapping==expected
esc=lambda x: ''.join(mapping.get(c,c) for c in x)
# Build an independently assembled fixture using the same tabular conventions and escaping.
fixture='\n'.join([r'\documentclass{article}',r'\begin{document}',r'\begin{table}[htbp]',r'\centering',r'\caption{'+esc('Produção & qualidade: R²')+'}',r'\begin{tabular}{lr}',r'\hline',esc('Termo')+' & '+esc('Valor de p')+r' \\',r'\hline',esc('N&P_#%${}~^\\')+' & '+esc('< 0,001')+r' \\',esc('Temperatura > 20')+' & NA'+r' \\',r'\hline',r'\end{tabular}',r'\par\smallskip',r'\par\noindent\footnotesize '+esc('NA: indisponível; 50% das observações.'),r'\end{table}',r'\end{document}'])+'\n'
(out/'latex_fixture.tex').write_text(fixture,encoding='utf8')
exe=shutil.which('xelatex'); result={'escape_mappings_checked':len(mapping),'mismatches':0,'fixture_assembled_in_python':True,'R_execution':False,'xelatex_exit_code':None}
if exe:
    with tempfile.TemporaryDirectory() as tmp:
        p=Path(tmp)/'fixture.tex'; p.write_text(fixture)
        q=subprocess.run([exe,'-interaction=nonstopmode','-halt-on-error',p.name],cwd=tmp,stdout=subprocess.PIPE,stderr=subprocess.STDOUT,text=True,timeout=25)
        result['xelatex_exit_code']=q.returncode; result['pdf_created']= (Path(tmp)/'fixture.pdf').exists()
        (out/'latex_fixture_compile.log').write_text(q.stdout)
        assert q.returncode==0 and result['pdf_created'],q.stdout
(out/'latex_fixture_validation.json').write_text(json.dumps(result,indent=2)+'\n')
print(json.dumps(result,indent=2))
