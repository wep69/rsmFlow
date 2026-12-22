"""Local-only repair assistant for rsmFlow. Python 3.10+, standard library.
No network, no generated patches, no evaluation of patch content, no release.
"""
import argparse, csv, hashlib, io, json, re, shutil, sys, tarfile, tempfile, zipfile
from pathlib import Path, PurePosixPath

VERSION = '0.99.1.9002'
GATES = {'G01_environment','G02_parse','G03_dependencies','G04_toolchain','G05_install_source','G06_build','G07_install_tar','G08_check','G09_tests','G10_smoke','G11_psock','G12_graphics','G13_benchmarks','G14_vignettes_html','G15_vignettes_pdf','G16_materials','G17_shiny_server','G18_roxygen_audit','G19_browser','G20_visual','G21_science','G22_recipes','G23_release'}
STATES = {'PASS','FAIL','REVIEW','PENDING','BLOCKED'}
MAX_BYTES = 8 * 1024**3
MAX_FILES = 100000
HEX = re.compile(r'[0-9a-fA-F]{64}\Z')
NAME = re.compile(r'rsmFlow_(?:0\.99\.1\.9002_11C(?:_repair_[a-z0-9-]{1,40})?|1\.0\.0_11C_candidate)_source_snapshot\.tar\.gz\Z')


def require(ok, msg):
    if not ok:
        raise ValueError(msg)


def sha_stream(stream):
    h = hashlib.sha256()
    for chunk in iter(lambda: stream.read(1024 * 1024), b''):
        h.update(chunk)
    return h.hexdigest()


def sha(path):
    with path.open('rb') as f:
        return sha_stream(f)


def safe_path(raw):
    raw = raw.replace('\\', '/')
    parts = raw.rstrip('/').split('/')
    require(parts and all(p not in ('', '.', '..') and not re.search(r'[<>:"|?*\x00-\x1f]', p) and p[-1] not in '. ' and p.split('.')[0].upper() not in {'CON','PRN','AUX','NUL',*(f'COM{i}' for i in range(1,10)),*(f'LPT{i}' for i in range(1,10))} for p in parts), f'Unsafe path: {raw!r}')
    return '/'.join(parts)


def unique(names):
    folded = [n.casefold() for n in names]
    require(len(folded) == len(set(folded)), 'Duplicate or case-colliding paths')


def manifest(kit):
    line = (kit / 'SOURCE_SHA256.txt').read_text(encoding='utf-8-sig').strip()
    m = re.fullmatch(r'([0-9a-fA-F]{64})\s+\*?([^\r\n]+)', line)
    require(m and NAME.fullmatch(m[2]), 'Unexpected 11C source manifest')
    p = kit / m[2]
    require(sha(p) == m[1].lower(), 'Source archive digest mismatch')
    return p, m[1].lower()


def csv_rows(data, fields):
    r = csv.DictReader(io.StringIO(data.decode('utf-8-sig')))
    require(r.fieldnames is not None and set(fields) <= set(r.fieldnames) and len(r.fieldnames) == len(set(r.fieldnames)), 'Invalid CSV header')
    rows = list(r)
    require(all(None not in row and all(v is not None for v in row.values()) for row in rows), 'Malformed CSV rows')
    return rows


def inspect(kit, report):
    _, source_sha = manifest(kit)
    before = sha(report)
    with zipfile.ZipFile(report) as z:
        infos = z.infolist()
        require(len(infos) <= MAX_FILES and sum(i.file_size for i in infos) <= MAX_BYTES, 'Evidence archive exceeds safety limits')
        paths = [safe_path(i.filename) for i in infos]
        unique(paths)
        require(all(p == 'evidence' or p.startswith('evidence/') for p in paths), 'Expected evidence/ prefix')
        files = {p.removeprefix('evidence/'): i for p, i in zip(paths, infos) if not i.is_dir()}
        require('evidence_index.csv' in files and 'SOURCE_SHA256.txt' in files, 'Missing evidence index or source identity')
        def read(n):
            require(n in files and files[n].file_size <= 20*1024**2, f'Missing or oversized metadata: {n}')
            return z.read(files[n])
        require(read('SOURCE_SHA256.txt').decode('utf-8-sig').strip() == (kit/'SOURCE_SHA256.txt').read_text(encoding='utf-8-sig').strip(), 'Report belongs to a different source snapshot')
        rows = csv_rows(read('evidence_index.csv'), ['path','bytes','sha256'])
        indexed = [safe_path(r['path']) for r in rows]
        unique(indexed)
        require(set(indexed) == set(files)-{'evidence_index.csv'}, 'Incomplete evidence index or unexpected files')
        for r, name in zip(rows, indexed):
            require(HEX.fullmatch(r['sha256']) and int(r['bytes']) == files[name].file_size, f'Invalid index entry: {name}')
            with z.open(files[name]) as f:
                require(sha_stream(f) == r['sha256'].lower(), f'Evidence digest mismatch: {name}')
        gates = csv_rows(read('gates.csv'), ['gate','status','detail','log']) if 'gates.csv' in files else []
        unique([r['gate'] for r in gates])
        require(all(r['status'] in STATES for r in gates), 'Unknown gate status')
        # Additional diagnostic failures (e.g. artifact_copy) are retained.
        missing = sorted(GATES - {r['gate'] for r in gates})
    require(sha(report) == before, 'Report changed during inspection')
    return {'source_sha256':source_sha, 'reports_sha256':before, 'indexed_files':len(rows), 'gates':gates, 'missing_gates':missing, 'publication':'NOT_AUTHORIZED', 'note':'Integrity/triage only. No gate approval is inferred.'}


def unpack_source(archive, dest):
    with tarfile.open(archive, 'r:gz') as t:
        members = t.getmembers()
        require(len(members)<=MAX_FILES and sum(m.size for m in members)<=MAX_BYTES, 'Source exceeds safety limits')
        names = [safe_path(m.name) for m in members]
        unique(names)
        require(all((p=='rsmFlow' or p.startswith('rsmFlow/')) and (m.isdir() or m.isfile()) for p,m in zip(names,members)), 'Unexpected source path or type')
        for p,m in zip(names,members):
            path = dest.joinpath(*PurePosixPath(p).parts)
            if m.isdir(): path.mkdir(parents=True,exist_ok=True)
            else:
                path.parent.mkdir(parents=True,exist_ok=True)
                with t.extractfile(m) as f, path.open('xb') as o: shutil.copyfileobj(f,o)
    root = dest/'rsmFlow'
    require(re.search(r'^Version: '+re.escape('1.0.0' if archive.name.startswith('rsmFlow_1.0.0_') else VERSION)+r'\s*$',(root/'DESCRIPTION').read_text(encoding='utf-8'),re.M), 'Unexpected source version')
    return root


def allowed(p):
    # Only replacement of existing implementation or help files. No test, gate,
    # validator, metadata, dependency, namespace, or publication-policy edits.
    return bool(re.fullmatch(r'R/[^/]+\.R|man/[^/]+\.Rd|inst/shiny(?:-legacy)?/(?:[^/]+\.R|www/[^/]+\.(?:css|js))',p))


def apply(kit, report, plan_file, output):
    require(not output.exists(), 'Output directory already exists')
    info = inspect(kit,report)
    archive, digest = manifest(kit)
    require(not archive.name.startswith('rsmFlow_1.0.0_'), 'Return to development kit for corrections; never patch final candidate')
    plan = json.loads(plan_file.read_text(encoding='utf-8-sig'))
    require(plan.get('source_sha256') == digest and plan.get('reports_sha256') == info['reports_sha256'], 'Plan is not bound to the source/report pair')
    rid = plan.get('repair_id','')
    require(re.fullmatch(r'[a-z0-9-]{1,40}',rid) and isinstance(plan.get('reviewer'),str) and plan['reviewer'].strip(), 'Missing repair ID or reviewer')
    changes = plan.get('changes')
    require(isinstance(changes,list) and 0<len(changes)<=100, 'Expected 1 to 100 explicit replacements')
    names = [safe_path(c['path']) for c in changes]; unique(names)
    require(all(allowed(p) for p in names), 'Change outside replacement allowlist')
    failed = {r['gate'] for r in info['gates'] if r['status'] in {'FAIL','REVIEW'}}
    payload_base = plan_file.resolve().parent
    with tempfile.TemporaryDirectory(dir=output.parent) as tmp:
        tmp = Path(tmp); root = unpack_source(archive,tmp/'src')
        records = []
        for c,p in zip(changes,names):
            require(c.get('gate') in failed and isinstance(c.get('reason'),str) and c['reason'].strip() and isinstance(c.get('regression'),str) and c['regression'].strip(), f'Missing failure link, rationale or regression plan: {p}')
            dst = root.joinpath(*PurePosixPath(p).parts)
            require(dst.is_file() and HEX.fullmatch(c['before_sha256']) and sha(dst)==c['before_sha256'].lower(), f'Original file mismatch: {p}')
            src = payload_base.joinpath(*PurePosixPath(safe_path(c['payload'])).parts).resolve()
            require(src.is_relative_to(payload_base) and src.is_file() and src.stat().st_size<=20*1024**2 and HEX.fullmatch(c['after_sha256']) and sha(src)==c['after_sha256'].lower() and c['before_sha256'].lower()!=c['after_sha256'].lower(), f'Invalid replacement: {p}')
            # Read bytes once, check again, then replace only the disposable copy.
            data=src.read_bytes(); require(hashlib.sha256(data).hexdigest()==c['after_sha256'].lower(), 'Replacement changed')
            dst.write_bytes(data); records.append(dict(c,path=p))
        staged=tmp/'kit'; staged.mkdir()
        for name in ('VALIDAR_WINDOWS11.ps1','INICIAR_VALIDACAO.cmd','LEIA_ME.md','REVISAO_MANUAL.csv','GATES.md','corrigir_local.py','PLANO_CORRECAO_EXEMPLO.json','liberar_local.py','PUBLICACAO_LOCAL.md'):
            shutil.copyfile(kit/name,staged/name)
        name=f'rsmFlow_{VERSION}_11C_repair_{rid}_source_snapshot.tar.gz'
        with tarfile.open(staged/name,'w:gz') as t: t.add(root,arcname='rsmFlow')
        new_sha=sha(staged/name)
        (staged/'SOURCE_SHA256.txt').write_text(f'{new_sha}  {name}\n',encoding='ascii')
        (staged/'REPAIR_JOURNAL.json').write_text(json.dumps({'prior_source_sha256':digest,'reports_sha256':info['reports_sha256'],'new_source_sha256':new_sha,'reviewer':plan['reviewer'],'repair_id':rid,'changes':records,'status':'REVALIDATION_REQUIRED'},ensure_ascii=False,indent=2),encoding='utf-8')
        # No validation carried over. Copy only after all staging steps succeeded.
        require(not output.exists(),'Output appeared during staging')
        staged.rename(output)
    return {'status':'REVALIDATION_REQUIRED','output':str(output),'sha256':new_sha,'publication':'NOT_AUTHORIZED'}


def main():
    p=argparse.ArgumentParser(description=__doc__)
    p.add_argument('--kit',type=Path,default=Path(__file__).resolve().parent)
    sub=p.add_subparsers(dest='cmd',required=True)
    a=sub.add_parser('diagnosticar'); a.add_argument('reports',type=Path); a.add_argument('--saida',type=Path,required=True)
    a=sub.add_parser('aplicar'); a.add_argument('reports',type=Path); a.add_argument('plano',type=Path); a.add_argument('saida',type=Path); a.add_argument('--confirmar',required=True,choices=['APLICAR_LOCALMENTE'])
    args=p.parse_args()
    require(sys.platform=='win32','Execute this assistant only on the local Windows PC')
    kit=args.kit.resolve()
    if args.cmd=='diagnosticar':
        result=inspect(kit,args.reports)
        with args.saida.open('x',encoding='utf-8') as f: json.dump(result,f,ensure_ascii=False,indent=2)
    else:
        result=apply(kit,args.reports,args.plano,args.saida.resolve())
    print(json.dumps(result,ensure_ascii=False,indent=2))

if __name__=='__main__':
    try: main()
    except Exception as exc:
        print(f'ERROR: {exc}',file=sys.stderr); sys.exit(2)
