"""Audit rendered materials; not R execution or a complete PDF visual inspection."""
from pathlib import Path
import re,sys,json,csv,hashlib,zipfile
from bs4 import BeautifulSoup
import fitz
from PIL import Image,ImageDraw
root=Path(sys.argv[1]).resolve(); out=Path(sys.argv[2]).resolve(); out.mkdir(parents=True,exist_ok=True)
materials=root/'docs/10C'; exports=set(re.findall(r'^export\(([^)]+)\)',(root/'NAMESPACE').read_text(),re.M))
rows=[]; names=set(); links=0; imgs=[]; blocks=0
for f in sorted(materials.glob('*.html')):
 soup=BeautifulSoup(f.read_text(),'html.parser')
 for a in soup.select('a[href]'):
  v=a['href']; links+=1
  if not v.startswith('https://doi.org/'): assert (f.parent/v).exists(),v
  else: assert v.removeprefix('https://doi.org/') in (root/'vignettes/references.bib').read_text(),v
 if f.stem=='index': continue
 pdf=f.with_suffix('.pdf'); doc=fitz.open(pdf); expected=6 if f.stem.startswith('manual') else 1
 assert len(doc)==expected,(pdf,len(doc))
 text='\n'.join(p.get_text() for p in doc); assert '\ufffd' not in text
 pre=soup.select('pre code'); blocks+=len(pre)
 for c in soup.select('code'):
  n=set(re.findall(r'\b(rsm_\w+)\s*\(',c.get_text())); assert n<=exports,n-exports; names|=n
  for x in n: assert x in text,(f.name,x)
 # Verify all printed text blocks stay inside the page, allowing footer margin.
 for i,p in enumerate(doc):
  assert len(p.get_text().strip())>200,(pdf,i)
  for x0,y0,x1,y1,*_ in p.get_text('blocks'):
   assert x0>=0 and y0>=0 and x1<=p.rect.width+.5 and y1<=p.rect.height+.5,(pdf,i,(x0,y0,x1,y1))
  render=out/'renders'; render.mkdir(exist_ok=True); img=render/f'{f.stem}_{i+1}.png'; p.get_pixmap(matrix=fitz.Matrix(1.5,1.5),alpha=False).save(img)
  im=Image.open(img).convert('RGB'); im.thumbnail((320,453)); tile=Image.new('RGB',(340,480),'#e9eeee'); tile.paste(im,((340-im.width)//2,5)); ImageDraw.Draw(tile).text((8,461),img.stem,fill='black'); imgs.append(tile)
 rows.append(dict(material=f.stem,language=soup.html['lang'],pages=len(doc),code_blocks=len(pre),html_sha256=hashlib.sha256(f.read_bytes()).hexdigest(),pdf_sha256=hashlib.sha256(pdf.read_bytes()).hexdigest()))
 assert len(soup.select('.page'))==expected
# Confirm the example is exactly the six Portuguese manual code blocks, excluding the introductory comment.
pt=BeautifulSoup((materials/'manual_pt.html').read_text(),'html.parser'); script='\n\n'.join(c.get_text() for c in pt.select('pre code'))+'\n'
assert (materials/'exemplo_manual.R').read_text().split('\n',1)[1]==script
for i in range(0,len(imgs),8):
 sheet=Image.new('RGB',(1360,960),'white')
 for j,im in enumerate(imgs[i:i+8]):sheet.paste(im,((j%4)*340,(j//4)*480))
 sheet.save(out/f'contact_{i//8+1}.png')
with (out/'materials_inventory.csv').open('w',newline='',encoding='utf-8') as f:
 w=csv.DictWriter(f,fieldnames=list(rows[0]));w.writeheader();w.writerows(rows)
report=dict(materials=len(rows),pdf_pages=sum(r['pages'] for r in rows),html_code_blocks=blocks,unique_public_calls=len(names),functions=sorted(names),local_and_doi_links=links,manual_script_matches=True,nonempty_pdf_pages=True,text_bounds_check='PASS',R_runtime='NOT RUN')
(out/'materials_audit.json').write_text(json.dumps(report,indent=2)+'\n'); print(json.dumps(report,indent=2))
