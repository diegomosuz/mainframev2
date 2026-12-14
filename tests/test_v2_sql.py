"""SQLite-based checks of selected V2 SQL extracted from COBOL; not a CICS/COBOL emulator."""
import unittest,re,sqlite3
from pathlib import Path
from semantic_engine import Engine,sqladapt
from validate_repository import queries
ROOT=Path(__file__).resolve().parents[1]
def source(p):return next(ROOT.glob('*/src/cobol_artifacts/programs/'+p+'.cbl'))
def qlist(p):return queries(source(p))
def adapt(q):
 q=sqladapt(q);q=re.sub(r':(OP|FR)-([A-Z]+)',r':\1_\2',q);return q
class TestV2(unittest.TestCase):
 def setUp(self):
  self.e=Engine();self.addCleanup(self.e.db.close);self.db=self.e.db
  self.db.executescript(sqladapt((ROOT/'deployment/schema_v2.sql').read_text()));self.db.executescript(sqladapt((ROOT/'deployment/seed_v2.sql').read_text()))
 def select(self,p,match,args):
  q=next(q for q in qlist(p) if match in q and q.startswith('SELECT'))
  q=re.sub(r'\s+INTO\s+.+?\s+FROM\s+',' FROM ',q)
  return self.db.execute(adapt(q),args).fetchall()
 def test_tc_known(self):self.assertEqual(self.select('TC2C0010','TC_CORP',{'OP_TABLE':'0563','OP_CODE':'BG01'}),[('HABILITADO',)])
 def test_tc_unknown(self):self.assertEqual(self.select('TC2C0010','TC_CORP',{'OP_TABLE':'0563','OP_CODE':'XXXXX'}),[])
 def test_tc_product_denied(self):self.assertEqual(self.select('TC2C0010','TC_CORP',{'OP_TABLE':'0219','OP_CODE':'IN0001'}),[('DENEGADO',)])
 def test_auxiliary_customer(self):self.assertEqual(self.select('BG2C0510','QGDTCCT',{'CX_CUSTOMER':'CLI000000001'}),[('RETAIL',)])
 def test_package_allowed(self):self.assertEqual(self.select('PQ2C0010','PQ_PACKAGE',{'OP_CODE':'PK0001','OP_PRODUCT':'AH0001'}),[(0.1,)])
 def test_package_denied(self):self.assertEqual(self.select('PQ2C0010','PQ_PACKAGE',{'OP_CODE':'PK0001','OP_PRODUCT':'IN0001'}),[])
 def create_accounts(self):
  for a,c in [('A1','CLI000000001'),('A2','CLI000000002')]:
   self.assertEqual(self.e.run('bg_open',ACCOUNT=a,CUSTOMER=c,PRODUCT='AH0001',CURRENCY='ARS',REF='OPEN'+a)['RESULT'],'000000')
  self.assertEqual(self.e.run('bg_credit',ACCOUNT='A1',AMOUNT=100,CURRENCY='ARS',REF='FUND')['RESULT'],'000000')
 def stage(self,amount=30,target='A2',blocked=False):
  self.create_accounts();self.db.execute("INSERT INTO BGDTVTP VALUES ('XFER','A1',?,'ARS',?,'TRASPA','2000-01-01','P')",(target,amount))
  q=next(q for q in qlist('BP4C0010') if q.startswith('INSERT INTO SYNTH.BP_OPERATION'));self.db.execute(adapt(q),{'FR_REF':'XFER','FR_ACCOUNT':'A1','FR_TARGET':target,'FR_CODE':'TRASPA','FR_CURRENCY':'ARS','WS_AMOUNT':amount})
  if blocked:self.db.execute("INSERT INTO BQ_NOTICE VALUES ('A1','NOTICE','B','A','2099-12-31')")
  self.db.commit()
  return dict(OP_REF='XFER',OP_ACCOUNT='A1',OP_TARGET=target,OP_CURRENCY='ARS',OP_AMOUNT=amount)
 def impact(self,args):
  qs=[q for q in qlist('BO4C0010') if q.startswith(('UPDATE','INSERT'))]
  self.db.execute('BEGIN')
  try:
   for q in qs:
    cur=self.db.execute(adapt(q),args)
    if q.startswith('UPDATE') and cur.rowcount!=1:raise ValueError('ROWCOUNT')
   self.db.commit();return True
  except (ValueError,sqlite3.Error):self.db.rollback();return False
 def test_batch_transfer(self):
  d=self.stage();self.assertTrue(self.impact(d));self.assertEqual(self.e.raw('SELECT ACCOUNT_ID,BALANCE FROM BG_ACCOUNT ORDER BY ACCOUNT_ID'),[('A1',70),('A2',30)]);self.assertEqual(self.e.raw("SELECT COUNT(*),SUM(AMOUNT) FROM BA_ENTRY WHERE REF_ID='XFER'"),[(4,0)]);self.assertEqual(self.e.raw('SELECT STATE FROM BP_OPERATION'),[('C',)]);self.assertEqual(self.e.raw('SELECT STATE FROM BGDTVTP'),[('C',)]);self.assertFalse(self.impact(d))
 def test_batch_rollback_missing_destination(self):
  d=self.stage(target='MISSING');self.assertFalse(self.impact(d));self.assertEqual(self.e.raw("SELECT BALANCE FROM BG_ACCOUNT WHERE ACCOUNT_ID='A1'"),[(100,)]);self.assertEqual(self.e.raw('SELECT STATE FROM BP_OPERATION'),[('P',)])
 def test_batch_rollback_insufficient(self):
  d=self.stage(amount=101);self.assertFalse(self.impact(d));self.assertEqual(self.e.raw('SELECT STATE FROM BGDTVTP'),[('P',)])
 def test_batch_rollback_notice(self):
  d=self.stage(blocked=True);self.assertFalse(self.impact(d));self.assertEqual(self.e.raw("SELECT COUNT(*) FROM BG_MOVEMENT WHERE REF_ID='XFER'"),[(0,)])
if __name__=='__main__':unittest.main()
