"""Verify physical V2 ZIP without extraction. Full read, CRC and SHA-256 checks.
Does not parse or compile native COBOL. Python standard library only.
"""
from pathlib import Path
import zipfile,csv,io,hashlib,json,sys,collections

def validate(path):
 p='altamira-sintetico/'; errors=[]; loc=collections.Counter(); nums=collections.Counter(); sha_checked=0; checked=0
 with zipfile.ZipFile(path) as z:
  infos=z.infolist(); paths={x.filename for x in infos}
  if len(paths)!=len(infos):errors.append('duplicate archive members')
  def data(n):return z.read(p+n)
  def csvrows(n):return list(csv.DictReader(io.StringIO(data(n).decode('utf-8-sig'))))
  report=json.loads(data('docs/validation/v2_static.json'))
  manifests=csvrows('docs/reference/scale_inventory.csv')+csvrows('docs/reference/scale_extra_inventory.csv'); core=csvrows('docs/reference/file_inventory.csv')
  expected={r['path']:r for r in core}; expected.update({r['path']:r for r in manifests})
  programs={Path(n).stem for n in paths if n.endswith('.cbl')}; copies={Path(n).stem for n in paths if n.endswith('.cpy')}; includes={Path(n).stem for n in paths if '/dclgen_structures/' in n}; tables={Path(n).stem for n in paths if '/ddl/' in n and n.endswith('.sql')}
  for r in manifests:
   for col in ('direct_target','cross_target','target'):
    if r.get(col) and r[col] not in programs:errors.append(f'{r["path"]} missing {col}: {r[col]}')
   if r.get('role')=='SCALE_POLICY':
    n=r['program']; c=n[:2]+'NC'+n[4:]
    if c not in copies:errors.append(f'{n} missing {c}')
    if r['type'] in ('2C','4C'):
     for v in (n[:2]+'GTPOL',n[:2]+'TCPOL'):
      if v not in includes:errors.append(f'{n} missing {v}')
     if n[:2]+'_POLICY' not in tables:errors.append(f'{n} missing table')
  missing=[n for n in expected if p+n not in paths]
  if missing:errors+=['missing '+x for x in missing]
  for info in infos:
   if info.is_dir():continue
   n=info.filename.removeprefix(p)
   try:b=z.read(info)
   except Exception as e:errors.append(f'CRC/read {n}: {e}');continue
   checked+=1
   row=expected.get(n)
   if row:
    sha_checked+=1
    if hashlib.sha256(b).hexdigest()!=row['sha256']:errors.append('sha256 '+n)
    if row.get('bytes') and int(row['bytes'])!=len(b):errors.append('bytes '+n)
    if row.get('physical_lines') and b.count(b'\n')!=int(row['physical_lines']):errors.append('line count '+n)
   if n.endswith('.cbl'):
    app=n.split('/')[0];loc[app]+=b.count(b'\n');nums[app]+=1
  if sum(loc.values())!=report['cobol_lines']:errors.append('total LOC mismatch')
  if sum(nums.values())!=report['cobol_programs']:errors.append('program count mismatch')
  for a,s in report['apps'].items():
   if loc[a]!=s['total_cobol_lines'] or nums[a]!=s['total_programs']:errors.append('app counts '+a)
  errors+=report['static_errors']
  return {'zip':str(path),'files_checked_crc':checked,'sha256_checked':sha_checked,'cobol_programs':sum(nums.values()),'physical_cobol_lines':sum(loc.values()),'BG_lines':loc['BG'],'BG_family_lines':sum(loc[a] for a in ['BG','BL','BO','BP','BQ','BX','PQ','YY']),'uncompressed_bytes':sum(x.file_size for x in infos),'zip_bytes':Path(path).stat().st_size,'errors':errors,'native_compile':False}
if __name__=='__main__':
 if len(sys.argv)!=2:raise SystemExit('Usage: python validate_full_zip.py PATH_TO_ZIP')
 report=validate(sys.argv[1]);print(json.dumps(report,ensure_ascii=False,indent=2));sys.exit(bool(report['errors']))
