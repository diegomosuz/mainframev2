"""Portable model: executes SQL extracted from actual COBOL plus declarative rules.
Not a COBOL interpreter; no CICS binary layout, locking, DB2 decimal semantics or native compiler.
"""
from pathlib import Path
import sys, sqlite3, re, datetime, json
ROOT=Path(__file__).resolve().parents[1];sys.path.insert(0,str(ROOT/'tools'))
from validate_repository import queries, M
wanted={x['dao'] for x in M['cases'].values() if x['dao']} | {x['program'] for x in M['batches']}
PROGRAMS={p.stem:p for p in ROOT.rglob('*.cbl') if p.stem in wanted}
CASES=M['cases']; BATCH={b['key']:b for b in M['batches']}
class Reject(Exception):pass
def sqladapt(q):
    q=q.replace('SYNTH.','')
    q=re.sub(r'CURRENT DATE\s*-\s*(\d+) DAYS',lambda m:f"date('now','-{m[1]} days')",q)
    q=q.replace('CURRENT DATE',"date('now')")
    q=re.sub(r'\s*WITH RS USE AND KEEP UPDATE LOCKS\s*$', '',q)
    q=re.sub(r':(CX|WS)-([A-Z]+)',r':\1_\2',q)
    return q
def value(s,d):
    s=s.strip()
    if s=='SPACES':return ''
    if s=='ZERO':return 0
    if s=='CC-VERSION':return '01'
    if s.startswith("'"):return s[1:-1]
    if s in d:return d[s]
    return float(s)
def predicate(c,d):
    for dis in c.split(' OR '):
        ok=True
        for term in dis.split(' AND '):
            a,op,b=re.fullmatch(r'(.+?) (NOT =|>=|<=|>|<|=) (.+)',term).groups();x,y=value(a,d),value(b,d)
            ok=ok and {'=':lambda:x==y,'NOT =':lambda:x!=y,'>':lambda:x>y,'<':lambda:x<y,'>=':lambda:x>=y,'<=':lambda:x<=y}[op]()
        if ok:return True
    return False
class Engine:
    def __init__(self):
        self.db=sqlite3.connect(':memory:');self.db.execute('PRAGMA foreign_keys=ON')
        self.db.executescript(sqladapt((ROOT/'deployment/schema.sql').read_text()));self.db.executescript(sqladapt((ROOT/'deployment/seed.sql').read_text()));self.trace=[]
    def raw(self,q):return self.db.execute(q).fetchall()
    def run(self,key,**kwargs):
        c=CASES[key];assert c['terminal'], 'Internal services cannot be invoked at the boundary'
        d={'CX-'+n:0 if 'COMP-3' in p else '' for n,p,_ in M['fields']};d.update({'CX-VERSION':'01','CX-USER':'SYNADMIN','CX-BRANCH':'0001','CX-OP':c['tr']});d.update({'CX-'+k:v for k,v in kwargs.items()});self.trace=[]
        try:
            self.db.execute('BEGIN');self._service(key,d)
            if c['write'] and d['CX-REF']:self._service('ac_audit',d)
            self.db.commit();d['CX-RESULT']='000000'
        except Reject as e:self.db.rollback();d['CX-RESULT']=str(e)
        except Exception:self.db.rollback();raise
        return {k.removeprefix('CX-'):v for k,v in d.items() if k.startswith('CX-')}
    def _service(self,key,d):
        c=CASES[key];self.trace.append(c['service'])
        for r in c['all_rules']:
            if predicate(r['cond'],d):raise Reject(r['err'])
        if key!='ac_auth':self._dep(c['deps'][0],d)
        for dep in c['before']:self._dep(dep,d)
        if c['statements']:
            actual=queries(PROGRAMS[c['dao']]);assert len(actual)==len(c['statements'])
            for q,s in zip(actual,c['statements']):self._sql(q,d,s)
        for dep in c['after']:self._dep(dep,d)
    def _dep(self,dep,d):
        child=d.copy()
        for f,v in dep['sets'].items():child['CX-'+f]=value(v,d)
        self._service(dep['key'],child)
        for f in dep['keep']:d['CX-'+f]=child['CX-'+f]
    def _sql(self,q,d,s):
        into=[]
        if q.startswith('SELECT'):
            match=re.search(r'\s*INTO\s+(.+?)\s+FROM\s*',q,re.S)
            if match:into=[v.strip()[1:] for v in match[1].split(',')];q=q[:match.start()]+' FROM '+q[match.end():]
        q=sqladapt(q);args={k.replace('-','_'):v for k,v in d.items()}
        try:
            cur=self.db.execute(q,args)
        except sqlite3.IntegrityError as e:
            if 'UNIQUE constraint' in str(e):raise Reject('AC0009') from e
            raise Reject('AC0007') from e
        except sqlite3.Error as e:raise RuntimeError(f'SQL not portable: {q}: {e}') from e
        if into:
            row=cur.fetchone()
            if row is None:raise Reject(s['err'])
            if cur.fetchone() is not None:raise Reject('AC0007')
            d.update(zip(into,row))
        if s.get('rows') and cur.rowcount==0:raise Reject(s['err'])
        if s.get('check') and predicate(s['check'][0],d):raise Reject(s['check'][1])
    def batch(self,key):
        b=BATCH[key];d={}
        try:
            self.db.execute('BEGIN')
            for q in queries(PROGRAMS[b['program']]):self._sql(q,d,{'err':'AC0007'})
            self.db.commit();return d
        except Exception:self.db.rollback();raise
