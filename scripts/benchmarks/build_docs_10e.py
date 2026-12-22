"""Generate non-executed reading editions; never run R chunks."""
from pathlib import Path
import re, subprocess, html, csv, sys, tempfile
root=Path(sys.argv[1]).resolve() if len(sys.argv)>1 else Path.cwd()
out=root/'docs/10E'; (out/'vinhetas').mkdir(parents=True,exist_ok=True)
style='''body{max-width:960px;margin:2rem auto;padding:0 1.3rem;font:16px/1.65 system-ui,sans-serif;color:#233940}h1,h2,h3{color:#174e53;line-height:1.25}pre{background:#eef4f3;padding:1rem;overflow:auto}code{font-size:.9em}table{border-collapse:collapse;width:100%}td,th{border-bottom:1px solid #bbc9ca;padding:.55rem;text-align:left}a{color:#075d75}.notice{background:#fff3d9;padding:1rem;border-left:4px solid #a76e13}'''
notice='''<p class="notice"><strong>10E · Edição de leitura estática / Static reading edition.</strong> Nenhum bloco R foi executado nesta conversão. Não é uma vinheta renderizada pelo knitr. / No R chunk was executed; this is not a knitr-rendered vignette.</p>'''
rows=[]; links=[]
with tempfile.TemporaryDirectory() as tmp:
  css=Path(tmp)/'style.css'; css.write_text(style)
  for f in sorted((root/'vignettes').glob('*.Rmd')):
    t=f.read_text(); title=re.search(r'^title: "(.*)"$',t,re.M)
    title=title.group(1) if title else f.stem
    # Preserve chunk options as comments in the reading copy, not as executable metadata.
    t=re.sub(r'^```\{r([^\n]*)\}\s*$',lambda m:'```r\n# chunk options: '+m.group(1).strip() if m.group(1).strip() else '```r',t,flags=re.M)
    dest=out/'vinhetas'/f'{f.stem}.html'
    proc=subprocess.run(['pandoc','-f','markdown','-t','html5','--standalone','--citeproc','--metadata','lang=en','--bibliography',str(root/'vignettes/references.bib')],input=t,text=True,capture_output=True,cwd=root/'vignettes')
    if proc.returncode: raise RuntimeError(f'{f}: {proc.stderr}')
    s=proc.stdout.replace('</head>',f'<style>{style}</style></head>'); s=re.sub(r'(<body[^>]*>)',lambda m:m.group(1)+notice,s,count=1)
    dest.write_text(s); rows.append((f.name,dest.name,proc.returncode,len(proc.stderr.splitlines()),'NOT RUN'))
    links.append(f'<li><a href="vinhetas/{dest.name}">{html.escape(title)}</a> · <a href="../../vignettes/{f.name}">Rmd</a></li>')
  for f in sorted((out/'propostas').glob('*.md')):
    proc=subprocess.run(['pandoc','-f','markdown','-t','html5','--standalone','--metadata','lang=pt-BR','--metadata',f'title={f.stem}'],input=f.read_text(),text=True,capture_output=True,check=True)
    f.with_suffix('.html').write_text(proc.stdout.replace('</head>',f'<style>{style}</style></head>'))
with (out/'reading_inventory.csv').open('w',newline='') as file:
  w=csv.writer(file);w.writerow(['source','reading_html','pandoc_exit','stderr_lines','R_runtime']);w.writerows(rows)
proposals=''.join(f'<li><a href="propostas/{f.name}">{html.escape(f.stem)}</a> · <a href="propostas/{f.with_suffix(".md").name}">Markdown</a></li>' for f in sorted((out/'propostas').glob('*.html')))
(out/'index.html').write_text(f'<!doctype html><html lang="pt-BR"><meta charset="utf-8"><title>rsmFlow 10E</title><style>{style}</style><body><h1>rsmFlow 0.99.0.9004 · Documentação consolidada</h1>{notice}<p><a href="../index.html">Portal principal</a> · <a href="../10C/index.html">Materiais PDF/HTML</a> · <a href="../10D/SHINY_GUIDE.md">Shiny</a> · <a href="RELEASE_GATES.md">Gates</a> · <a href="../10B/api_coverage.csv">API</a> · <a href="../../scripts/benchmarks/PROTOCOL_09E.md">ADEMP</a></p><h2>12 vinhetas / Reading editions</h2><ol>{"".join(links)}</ol><h2>Propostas científicas (não executadas)</h2><p><a href="propostas/Propostas_artigos_rsmFlow_10E.docx">Documento Word consolidado</a></p><ul>{proposals}</ul><p><a href="reading_inventory.csv">Inventário</a></p></body></html>')
print('Generated',len(rows),'reading editions,',len(list((out/'propostas').glob('*.html'))),'proposal HTML files.')
