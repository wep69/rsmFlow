from pathlib import Path
import re,sys
from docx import Document
from docx.shared import Inches,Pt,RGBColor
from docx.oxml import OxmlElement
from docx.oxml.ns import qn
from docx.enum.text import WD_ALIGN_PARAGRAPH
from docx.enum.style import WD_STYLE_TYPE
root=Path(sys.argv[1]); out=Path(sys.argv[2]); d=Document(); sec=d.sections[0]
sec.page_width=Inches(8.27);sec.page_height=Inches(11.69);sec.top_margin=Inches(.75);sec.bottom_margin=Inches(.75);sec.left_margin=Inches(.85);sec.right_margin=Inches(.85)
normal=d.styles['Normal'];normal.font.name='Calibri';normal.font.size=Pt(11);normal.paragraph_format.space_after=Pt(6);normal.paragraph_format.line_spacing=1.08
for name,size in [('Title',22),('Heading 1',17),('Heading 2',12)]:
 s=d.styles[name];s.font.name='Calibri';s.font.size=Pt(size);s.font.color.rgb=RGBColor.from_string('174E53');s.paragraph_format.space_before=Pt(10);s.paragraph_format.space_after=Pt(5)
header=sec.header.paragraphs[0];header.text='rsmFlow  |  PROPOSTAS CIENTÍFICAS  |  10E';header.runs[0].font.size=Pt(9);header.runs[0].font.color.rgb=RGBColor.from_string('526A6F')
footer=sec.footer.paragraphs[0];footer.alignment=WD_ALIGN_PARAGRAPH.RIGHT;footer.add_run('Propostas de estudo · versão 0.99.0.9004  |  ').font.size=Pt(9);field=OxmlElement('w:fldSimple');field.set(qn('w:instr'),'PAGE');footer._p.append(field)
d.core_properties.title='rsmFlow: três propostas de artigos científicos';d.core_properties.subject='Subfase 10E: protocolos e condições de submissão';d.core_properties.author='';d.core_properties.keywords='RSM, experimentação, simulação, bootstrap'
def add_runs(p,t):
 for s in re.split(r'(\*\*.*?\*\*|`[^`]+`)',t):
  if s.startswith('**') and s.endswith('**'):p.add_run(s[2:-2]).bold=True
  elif s.startswith('`') and s.endswith('`'):r=p.add_run(s[1:-1]);r.font.name='Consolas';r.font.size=Pt(10)
  else:p.add_run(s)
for i,f in enumerate(sorted((root/'docs/10E/propostas').glob('*.md'))):
 if i:d.add_page_break()
 for line in f.read_text().splitlines():
  if not line.strip():continue
  if line.startswith(('## Estrutura e entregáveis','## Análise e apresentação','Methods: residual')):d.add_page_break()
  if line.startswith('# '):d.add_heading(line[2:],0)
  elif line.startswith('## '):d.add_heading(line[3:],2)
  elif line.startswith('- '):add_runs(d.add_paragraph(style='List Bullet'),line[2:])
  else:add_runs(d.add_paragraph(),line)
d.save(out)
