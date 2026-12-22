"""Local Windows release assistant. No network or upload. Python 3.10+.
Review, prepare an unapproved 1.0.0 candidate, then collect exact approved artifacts.
"""
import argparse, datetime as dt, json, re, shutil, sys, tarfile, tempfile, zipfile
from pathlib import Path
import corrigir_local as c

REVIEWABLE = {'G08_check', 'G12_graphics', 'G13_benchmarks', 'G18_roxygen_audit'}
MANUAL = {'G19_browser','G20_visual','G21_science','G22_recipes'}
# Additional explicit decisions for automatic REVIEW gates.
EXTRA = [
 ('G08_check','Review complete R CMD check log: no ERROR or WARNING; explain each NOTE, if any'),
 ('G12_graphics','Review phase 08 validator outputs and actual exported files; no unresolved failures'),
 ('G13_benchmarks','Review phase 09 raw results, failed fits, convergence, simulations and scientific scope'),
 ('G18_roxygen_audit','Review generated versus original help and NAMESPACE; resolve material discrepancies'),
]
KIT_FILES = ('VALIDAR_WINDOWS11.ps1','INICIAR_VALIDACAO.cmd','LEIA_ME.md','REVISAO_MANUAL.csv','GATES.md','corrigir_local.py','PLANO_CORRECAO_EXEMPLO.json','liberar_local.py','PUBLICACAO_LOCAL.md')

def write_json(path, obj):
    with path.open('x',encoding='utf-8') as f:
        json.dump(obj,f,ensure_ascii=False,indent=2); f.write('\n')

def review_items(kit, final):
    rows=c.csv_rows((kit/'REVISAO_MANUAL.csv').read_bytes(),['gate','item'])
    items=[(r['gate'],r['item']) for r in rows if final or r['gate']!='G23_release']+EXTRA
    c.require(len(items)==len(set(items)),'Duplicate review item')
    return items

def report_info(kit, report):
    archive,_=c.manifest(kit)
    final=archive.name.startswith('rsmFlow_1.0.0_')
    info=c.inspect(kit,report)
    return archive, final, info

def template(kit, report, output):
    _, final, info=report_info(kit,report)
    obj={'source_sha256':info['source_sha256'],'reports_sha256':info['reports_sha256'],
         'stage':'final' if final else 'development','reviewer':'','date':'',
         'decisions':[{'gate':g,'item':i,'status':'PENDING','evidence':'','reason':''} for g,i in review_items(kit,final)],
         'accept_scientific_scope':False,'accept_no_publication':False}
    write_json(output,obj)
    return {'status':'REVIEW_REQUIRED','output':str(output),'missing_gates':info['missing_gates']}

def verify(kit, report, review):
    archive,final,info=report_info(kit,report)
    c.require(not info['missing_gates'],'Missing required gates')
    gates={r['gate']:r for r in info['gates']}
    c.require(set(gates)==c.GATES,'Unexpected diagnostic gate; investigate and rerun')
    for g,row in gates.items():
        s=row['status']
        allowed=({'PASS','REVIEW'} if g in REVIEWABLE else
                 {'PENDING'} if g in MANUAL else {'BLOCKED'} if g=='G23_release' else {'PASS'})
        c.require(s in allowed, f'Unresolved gate: {g} ({s})')
    # R CMD check: independently reject ERROR/WARNING status even when manually reviewed.
    with zipfile.ZipFile(report) as z:
        names={c.safe_path(i.filename):i for i in z.infolist() if not i.is_dir()}
        def read(path):
            c.require(path in names and names[path].file_size<=20*1024**2,f'Missing or oversized {path}')
            return z.read(names[path])
        log=read('evidence/check/rsmFlow.Rcheck/00check.log').decode('utf-8-sig',errors='replace')
        status=re.findall(r'^Status:\s*(.+)$',log,re.M)
        c.require(len(status)==1 and (status[0].strip()=='OK' or re.fullmatch(r'\d+ NOTEs?',status[0].strip())), 'R CMD check has unresolved or unrecognized status')
        launcher=read('evidence/launcher.txt').decode('utf-8-sig',errors='replace')
        c.require(re.search(r'^Exit: 3;',launcher,re.M),'Launcher did not finish diagnostic run normally')
        if final:
            rows=c.csv_rows(read('evidence/binary_status.csv'),['status','build','install','smoke'])
            c.require(len(rows)==1 and rows[0]['status']=='PASS' and all(rows[0][a]=='0' for a in ('build','install','smoke')),'Windows binary gate not passed')
            c.require(b'BINARY_SMOKE_OK' in read('evidence/logs/binary_smoke.log'),'Missing binary smoke marker')
            for n in ('evidence/build/rsmFlow_1.0.0.tar.gz','evidence/binary/rsmFlow_1.0.0.zip'):
                c.require(n in names and names[n].file_size>0,'Missing built artifact: '+n)
    c.require(c.sha(report)==info['reports_sha256'],'Report changed during review')
    obj=json.loads(review.read_text(encoding='utf-8-sig'))
    c.require(obj.get('source_sha256')==info['source_sha256'] and obj.get('reports_sha256')==info['reports_sha256'] and obj.get('stage')==('final' if final else 'development'),'Review does not match run/source/stage')
    c.require(isinstance(obj.get('reviewer'),str) and obj['reviewer'].strip(),'Identify local reviewer')
    day=dt.date.fromisoformat(obj.get('date','')); c.require(day<=dt.date.today(),'Invalid review date')
    decisions=obj.get('decisions'); c.require(isinstance(decisions,list),'Missing decisions')
    expected=set(review_items(kit,final)); got=[(r['gate'],r['item']) for r in decisions]
    c.require(len(got)==len(expected) and set(got)==expected,'Incomplete or altered manual review inventory')
    for r in decisions:
        c.require(r.get('status')=='PASS' and all(isinstance(r.get(a),str) and r[a].strip() for a in ('evidence','reason')),'Manual item not approved: '+r['item'])
    c.require(obj.get('accept_scientific_scope') is True and obj.get('accept_no_publication') is True,'Explicit scope and no-publication confirmations required')
    return archive, final, info, obj

def candidate(kit,report,review,output):
    archive,final,info,decision=verify(kit,report,review)
    c.require(not final,'Already a candidate; use final collection after new validation')
    c.require(not output.exists() and output.parent.is_dir(),'Choose a new folder under an existing directory')
    with tempfile.TemporaryDirectory(dir=output.parent) as temp:
        tmp=Path(temp); root=c.unpack_source(archive,tmp/'src')
        desc=root/'DESCRIPTION'; s=desc.read_text(encoding='utf-8')
        s,n=re.subn(r'^Version: 0\.99\.1\.9002$', 'Version: 1.0.0',s,flags=re.M); c.require(n==1,'Version edit ambiguous'); desc.write_text(s,encoding='utf-8')
        for fn,pattern,repl in [('README.md',r'^# rsmFlow 0\.99\.1\.9002$', '# rsmFlow 1.0.0'),('INSTALLATION.md',r'^# Installation and local validation: rsmFlow 0\.99\.1\.9002$', '# Installation and local validation: rsmFlow 1.0.0')]:
            p=root/fn; text,n=re.subn(pattern,repl,p.read_text(encoding='utf-8'),flags=re.M); c.require(n==1,'Metadata edit ambiguous: '+fn); p.write_text(text,encoding='utf-8')
        p=root/'NEWS.md'; p.write_text('# rsmFlow 1.0.0\n\n* Version 1.0.0 candidate. Release requires local approval of the exact built package; see installed LIMITATIONS.md.\n\n'+p.read_text(encoding='utf-8'),encoding='utf-8')
        stage=tmp/'kit'; stage.mkdir()
        for name in KIT_FILES: shutil.copyfile(kit/name,stage/name)
        name='rsmFlow_1.0.0_11C_candidate_source_snapshot.tar.gz'
        with tarfile.open(stage/name,'w:gz') as t: t.add(root,arcname='rsmFlow')
        digest=c.sha(stage/name)
        (stage/'SOURCE_SHA256.txt').write_text(f'{digest}  {name}\n',encoding='ascii')
        write_json(stage/'DEVELOPMENT_REVIEW.json',decision)
        write_json(stage/'CANDIDATE_ORIGIN.json',{'candidate_sha256':digest,'development_source_sha256':info['source_sha256'],'development_reports_sha256':info['reports_sha256'],'development_review_sha256':c.sha(stage/'DEVELOPMENT_REVIEW.json'),'status':'REVALIDATION_REQUIRED'})
        c.require(not output.exists(),'Output appeared during staging'); stage.rename(output)
    return {'status':'REVALIDATION_REQUIRED','candidate_sha256':digest,'output':str(output),'publication':'NOT_PERFORMED'}

def collect(kit,report,review,output):
    archive,final,info,decision=verify(kit,report,review)
    c.require(final,'Prepare and validate 1.0.0 candidate first')
    origin=json.loads((kit/'CANDIDATE_ORIGIN.json').read_text(encoding='utf-8'))
    c.require(origin['candidate_sha256']==info['source_sha256'] and origin['development_review_sha256']==c.sha(kit/'DEVELOPMENT_REVIEW.json') and origin['status']=='REVALIDATION_REQUIRED','Candidate lineage mismatch')
    prior=json.loads((kit/'DEVELOPMENT_REVIEW.json').read_text(encoding='utf-8'))
    c.require(prior['source_sha256']==origin['development_source_sha256'] and prior['reports_sha256']==origin['development_reports_sha256'],'Development review lineage mismatch')
    c.require(not output.exists() and output.parent.is_dir(),'Choose a new release folder')
    with tempfile.TemporaryDirectory(dir=output.parent) as temp:
        stage=Path(temp)/'release'; stage.mkdir(); hashes={}
        with zipfile.ZipFile(report) as z:
            names={c.safe_path(i.filename):i for i in z.infolist() if not i.is_dir()}
            for prefix,name in [('build','rsmFlow_1.0.0.tar.gz'),('binary','rsmFlow_1.0.0.zip')]:
                dest=stage/name
                with z.open(names['evidence/'+prefix+'/'+name]) as src,dest.open('xb') as dst: shutil.copyfileobj(src,dst)
                hashes[name]=c.sha(dest)
        c.require(c.sha(report)==info['reports_sha256'],'Report changed during collection')
        # Source and binary metadata must both identify exactly 1.0.0.
        with tarfile.open(stage/'rsmFlow_1.0.0.tar.gz','r:gz') as t:
            m=t.getmember('rsmFlow/DESCRIPTION'); c.require(m.isfile() and m.size<1024**2,'Invalid source DESCRIPTION')
            c.require(re.search(rb'^Version:\s*1\.0\.0\s*$',t.extractfile(m).read(),re.M),'Built source version mismatch')
        with zipfile.ZipFile(stage/'rsmFlow_1.0.0.zip') as z:
            names={c.safe_path(i.filename):i for i in z.infolist() if not i.is_dir()}; m=names['rsmFlow/DESCRIPTION']; c.require(m.file_size<1024**2,'Invalid binary DESCRIPTION')
            c.require(re.search(rb'^Version:\s*1\.0\.0\s*$',z.read(m),re.M),'Binary version mismatch')
        (stage/'SHA256SUMS.txt').write_text(''.join(f'{v}  {n}\n' for n,v in hashes.items()),encoding='ascii')
        write_json(stage/'FINAL_LOCAL_APPROVAL.json',{'status':'LOCAL_APPROVAL_RECORDED','G23_release':'PASS_LOCAL','source_snapshot_sha256':info['source_sha256'],'reports_sha256':info['reports_sha256'],'artifacts':hashes,'review':decision,'development_origin':origin,'publication':'NOT_PERFORMED','scope':'Windows local validation only; no third-party acceptance or scientific universal guarantee'})
        shutil.copyfile(kit/'PUBLICACAO_LOCAL.md',stage/'PUBLICACAO_LOCAL.md')
        c.require(not output.exists(),'Output appeared during collection'); stage.rename(output)
    return {'status':'LOCAL_APPROVAL_RECORDED','output':str(output),'publication':'NOT_PERFORMED'}

def main():
    c.require(sys.platform=='win32','Run only on local Windows PC')
    p=argparse.ArgumentParser(description=__doc__); p.add_argument('--kit',type=Path,default=Path(__file__).resolve().parent); sub=p.add_subparsers(dest='command',required=True)
    t=sub.add_parser('revisao'); t.add_argument('reports',type=Path); t.add_argument('output',type=Path)
    for name,token in [('candidato','GERAR_CANDIDATO_LOCAL'),('liberar','LIBERAR_ARTEFATOS_LOCALMENTE')]:
        q=sub.add_parser(name); q.add_argument('reports',type=Path); q.add_argument('review',type=Path); q.add_argument('output',type=Path); q.add_argument('--confirmar',required=True,choices=[token])
    a=p.parse_args(); kit=a.kit.resolve()
    res=template(kit,a.reports,a.output) if a.command=='revisao' else (candidate if a.command=='candidato' else collect)(kit,a.reports,a.review,a.output.resolve())
    print(json.dumps(res,ensure_ascii=False,indent=2))
if __name__=='__main__':
    try: main()
    except Exception as exc:
        print(f'BLOCKED: {exc}',file=sys.stderr); sys.exit(2)
