"""Validate physical source references and metadata; no native compilation."""
from pathlib import Path
import re, json, csv, sys, zipfile, collections
ROOT=Path(__file__).resolve().parents[1]
NEW=set(); NEW_COPIES=set()
new_file=ROOT/'docs/reference/v2_extensions.json'
if new_file.exists():
    x=json.loads(new_file.read_text()); NEW={a['program'] for a in x['programs']}; NEW_COPIES=set(x['copybooks'])
M=json.loads((ROOT/'docs/reference/model.json').read_text())
def body(p):
    return '\n'.join(line[7:72] for line in p.read_text().splitlines() if len(line)>6 and line[6] not in '*/')
def norm(q):
    return re.sub(r'\s+',' ',re.sub(r'\s*([(),])\s*',r'\1',q)).strip()
def queries(p):
    return [norm(q) for q in re.findall(r'EXEC SQL\s+(.*?)\s*END-EXEC',body(p),re.S) if not re.match(r'\s*(INCLUDE|COMMIT|ROLLBACK)\b',q)]
def validate():
    failures=[]; programs={}; copies={}
    def check(ok,msg):
        if not ok: failures.append(msg)
    for ext,dest in [('cbl',programs),('cpy',copies)]:
        for p in ROOT.rglob('*.'+ext):
            if ext == 'cbl' and re.fullmatch(r'[A-Z][A-Z0-9][123479]C[2-9]\d{3}',p.stem): continue
            if ext == 'cbl' and p.stem in NEW: continue
            if ext == 'cpy' and p.stem in NEW_COPIES: continue
            check(p.stem not in dest,f'Duplicate member: {p.stem}')
            dest[p.stem]=p
            check(all(len(l)<=72 for l in p.read_text().splitlines()),f'Fixed-form width: {p}')
    refs=0
    for name,p in programs.items():
        t=body(p)
        check(bool(re.search(r'PROGRAM-ID\.\s*'+name+r'\.',t)),f'PROGRAM-ID {name}')
        for target in re.findall(r"(?:CALL\s+|PROGRAM\(\s*)'([A-Z0-9]+)'",t):
            refs+=1;check(target in programs,f'Missing program {name} -> {target}')
        for target in re.findall(r'\bCOPY\s+([A-Z0-9]+)\.',t):
            refs+=1;check(target in copies,f'Missing copy {name} -> {target}')
        for tbl in re.findall(r'SYNTH\.([A-Z0-9_]+)',t):
            refs+=1;check(tbl in M['tables'],f'Missing table {name} -> {tbl}')
    for c in M['cases'].values():
        p=programs[c['service']];t=body(p)
        links=re.findall(r"PROGRAM\(\s*'([A-Z0-9]+)'",t)
        check(links==[M['cases'][d['key']]['service'] for d in c['deps']],f'LINK order {p.stem}')
        if c['statements']:
            check(queries(programs[c['dao']])==[norm(s['q']) for s in c['statements']],f'SQL drift {c["dao"]}')
        check('SYNCPOINT' not in t,f'Internal commit {p.stem}')
        rulebody=' '.join(body(programs[c['rule']]).split())
        for r in c['all_rules']:
            check('IF '+r['cond'] in rulebody and r['err'] in rulebody,f'Rule drift {c["rule"]}: {r["cond"]}')
    for b in M['batches']:
        check(queries(programs[b['program']])==[norm(q) for q in b['queries']],f'Batch SQL drift {b["program"]}')
        check((ROOT/next(k for k,v in M['apps'].items() if v[0]==b['a'])/'src/jcl'/f'{b["job"]}.jcl').exists(),f'Missing JCL {b["job"]}')
    for p in (ROOT/'00_catalog').glob('*.xlsx'):
        with zipfile.ZipFile(p) as z:check(z.testzip() is None,f'Broken XLSX {p.name}')
    check(len(list((ROOT/'00_catalog').glob('*.xlsx')))==3,'Missing catalogs')
    for n,t in M['tables'].items():
        check(bool(list(ROOT.rglob(n+'.sql'))),f'Missing DDL {n}')
    # Native recursion would be erroneous for this model.
    def walk(key,seen):
        if key in seen:failures.append('Cycle: '+str(seen+[key]));return
        for d in M['cases'][key]['deps']:walk(d['key'],seen+[key])
    for k in M['cases']:walk(k,[])
    report={'programs':len(programs),'copybooks':len(copies),'references_checked':refs,'services':len(M['cases']),'batches':len(M['batches']),'tables':len(M['tables']),'errors':failures,'native_compile':False}
    return report
if __name__=='__main__':
    r=validate();print(json.dumps(r,ensure_ascii=False,indent=2));sys.exit(bool(r['errors']))
