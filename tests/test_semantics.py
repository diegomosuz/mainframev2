import unittest, datetime
from semantic_engine import Engine
class TestBG(unittest.TestCase):
    def setUp(self):
        self.e=Engine();self.counter=0
        self.open('A1','CLI000000001');self.open('A2','CLI000000002','CC0001')
    def runop(self,key,expected='000000',**kw):
        self.counter+=1;kw.setdefault('REF',f'REF-{self.counter:05}');r=self.e.run(key,**kw);self.assertEqual(r['RESULT'],expected,(key,r,self.e.trace));return r
    def open(self,a,customer,product='AH0001',expected='000000'):
        return self.runop('bg_open',expected,ACCOUNT=a,CUSTOMER=customer,PRODUCT=product,CURRENCY='ARS')
    def money(self,key,amount,account='A1',expected='000000',**kw):return self.runop(key,expected,ACCOUNT=account,CURRENCY='ARS',AMOUNT=amount,**kw)
    def balance(self,a='A1'):return self.runop('bg_read',ACCOUNT=a)
    def test_open_and_read(self):
        self.assertEqual(self.balance()['BALANCE'],0);self.assertEqual(self.balance('A2')['AVAILABLE'],1000)
        self.open('A1','CLI000000001',expected='AC0009')
    def test_kyc_inactive(self):self.open('A3','CLI000000003',expected='AI0001')
    def test_kyc_expired(self):self.open('A3','CLI000000004',expected='AI0001')
    def test_aml_restriction(self):self.open('A3','CLI000000005',expected='AL0001')
    def test_inactive_product(self):self.open('A3','CLI000000001','IN0001',expected='AS0001')
    def test_unauthorized(self):self.runop('bg_block','AC0001',ACCOUNT='A1',USER='SYNUSER1')
    def test_debit_credit_accounting(self):
        self.money('bg_credit',100);self.money('bg_debit',30);self.assertEqual(self.balance()['BALANCE'],70)
        self.assertEqual(self.e.raw('SELECT COUNT(*),SUM(AMOUNT) FROM BA_ENTRY'),[(4,0)])
    def test_insufficient_rollback(self):
        self.money('bg_debit',1,expected='BG0002');self.assertEqual(self.e.raw('SELECT COUNT(*) FROM BG_MOVEMENT'),[(0,)])
    def test_duplicate_rollback(self):
        self.money('bg_credit',100,REF='DUP');self.money('bg_credit',100,expected='AC0009',REF='DUP');self.assertEqual(self.balance()['BALANCE'],100)
    def test_product_limit(self):self.money('bg_credit',100001,expected='AS0002')
    def test_aml_threshold(self):self.money('bg_credit',1000001,expected='AL0002')
    def test_overdraft(self):
        self.money('bg_debit',1000,'A2');self.assertEqual(self.balance('A2')['BALANCE'],-1000);self.money('bg_debit',1,'A2',expected='BG0002')
    def test_transfer(self):
        self.money('bg_credit',100);self.money('by_transfer',40,TARGET='A2');self.assertEqual(self.balance()['BALANCE'],60);self.assertEqual(self.balance('A2')['BALANCE'],40);self.assertEqual(self.e.raw('SELECT STATE FROM BY_TRANSFER'),[('C',)])
    def test_transfer_rollback(self):
        self.money('bg_credit',100);self.runop('bg_block',ACCOUNT='A2');self.money('by_transfer',40,TARGET='A2',expected='BG0001');self.assertEqual(self.balance()['BALANCE'],100);self.assertEqual(self.e.raw('SELECT COUNT(*) FROM BY_TRANSFER'),[(0,)])
    def test_transfer_same_account(self):self.money('bg_transfer',20,TARGET='A1',expected='BG0004')
    def test_hold_capture(self):
        self.money('bg_credit',100);self.money('bg_hold',30,REF='H1',DATE='2099-12-31');r=self.balance();self.assertEqual((r['BALANCE'],r['HELD'],r['AVAILABLE']),(100,30,70));self.money('bg_capture',30,RELATED='H1');r=self.balance();self.assertEqual((r['BALANCE'],r['HELD'],r['AVAILABLE']),(70,0,70))
    def test_release_blocked(self):
        self.money('bg_credit',100);self.money('bg_hold',30,REF='H1',DATE='2099-12-31');self.runop('bg_block',ACCOUNT='A1');self.money('bg_release',30,RELATED='H1');self.assertEqual(self.balance()['HELD'],0)
    def test_hold_wrong_amount(self):
        self.money('bg_credit',100);self.money('bg_hold',30,REF='H1',DATE='2099-12-31');self.money('bg_capture',31,RELATED='H1',expected='BG0005');self.assertEqual(self.balance()['HELD'],30)
    def test_hold_expiry(self):
        self.money('bg_credit',100);self.money('bg_hold',30,REF='H1',DATE='2099-12-31');self.e.db.execute("UPDATE BG_HOLD SET EXPIRY='2000-01-01'");self.e.db.commit();self.e.batch('bg_expire');self.assertEqual(self.balance()['HELD'],0)
    def test_reverse_once(self):
        self.money('bg_credit',100);self.money('bg_debit',30,REF='ORIG');self.money('bg_reverse',0,RELATED='ORIG');self.assertEqual(self.balance()['BALANCE'],100);self.money('bg_reverse',0,RELATED='ORIG',expected='AC0009');self.assertEqual(self.balance()['BALANCE'],100)
    def test_closure_balance(self):self.money('bg_credit',10);self.runop('bg_close','BG0003',ACCOUNT='A1')
    def test_closure_and_terminal_state(self):
        self.runop('bg_close',ACCOUNT='A1');self.assertEqual(self.balance()['STATE'],'C');self.runop('bg_unblock','BG0001',ACCOUNT='A1')
    def test_card_blocks_closure(self):
        self.runop('am_issue',REF='CARD',ACCOUNT='A1',CUSTOMER='CLI000000001',AMOUNT=100);self.runop('bg_close','AM0001',ACCOUNT='A1');self.runop('am_cancel',REF='CARD');self.runop('bg_close',ACCOUNT='A1')
    def test_loan_blocks_closure(self):
        self.money('ap_disburse',100,CUSTOMER='CLI000000001',REF='LOAN');self.money('bg_debit',100);self.runop('bg_close','AP0001',ACCOUNT='A1')
    def test_loan_payment(self):
        self.money('ap_disburse',100,CUSTOMER='CLI000000001',REF='LOAN');self.money('ap_pay',100,RELATED='LOAN');self.assertEqual(self.balance()['BALANCE'],0);self.runop('bg_close',ACCOUNT='A1')
    def test_card_capture(self):
        self.money('bg_credit',100);self.runop('am_issue',REF='CARD',ACCOUNT='A1',CUSTOMER='CLI000000001',AMOUNT=100);self.money('am_purchase',20,REF='PUR',RELATED='CARD',DATE='2099-12-31');self.money('am_capture',20,RELATED='PUR');self.assertEqual(self.balance()['BALANCE'],80)
    def test_cash(self):
        self.money('bk_deposit',100);self.money('bk_withdraw',40);self.assertEqual(self.balance()['BALANCE'],60);self.assertEqual(self.e.raw('SELECT CASH FROM BK_TILL'),[(100060,)])
    def test_cash_rollback(self):
        self.money('bk_withdraw',30,expected='BG0002');self.assertEqual(self.e.raw('SELECT CASH FROM BK_TILL'),[(100000,)]);self.assertEqual(self.e.raw('SELECT COUNT(*) FROM BK_CASHLOG'),[(0,)])
    def test_owner(self):
        self.runop('bg_addowner',ACCOUNT='A1',CUSTOMER='CLI000000002');self.runop('bg_removeowner','BG0007',ACCOUNT='A1',CUSTOMER='CLI000000001');self.runop('bg_removeowner',ACCOUNT='A1',CUSTOMER='CLI000000002');self.runop('bg_restoreowner',ACCOUNT='A1',CUSTOMER='CLI000000002')
    def test_change_branch(self):self.runop('bg_change',ACCOUNT='A1',BRANCH='0001');self.assertEqual(self.e.raw("SELECT BRANCH_ID FROM BG_ACCOUNT WHERE ACCOUNT_ID='A1'"),[('0001',)])
    def test_limit(self):
        self.money('bg_limit',500,'A2');self.assertEqual(self.balance('A2')['LIMIT'],500);self.money('bg_limit',1001,'A2',expected='BG0002')
    def test_fee(self):self.money('bg_credit',100);self.money('bg_fee',0);self.assertEqual(self.balance()['BALANCE'],90)
    def test_dormancy(self):
        self.e.db.execute("UPDATE BG_ACCOUNT SET UPDATE_DATE='2000-01-01' WHERE ACCOUNT_ID='A1'");self.e.db.commit();self.runop('bg_dormant',ACCOUNT='A1');self.assertEqual(self.balance()['STATE'],'D');self.runop('bg_reactivate',ACCOUNT='A1');self.assertEqual(self.balance()['STATE'],'A')
    def test_extract_and_recon(self):
        self.money('bg_credit',100);self.runop('by_statement',ACCOUNT='A1',REF='STAT');self.e.batch('bg_eod');self.e.batch('ba_eod');self.e.batch('bg_reconcile');self.e.batch('bg_extract');self.assertEqual(self.e.raw('SELECT DIFFERENCE FROM BG_RECON'),[(0,),(0,)]);self.assertEqual(self.e.raw('SELECT COUNT(*) FROM BG_STMT_LINE'),[(1,)])
    def test_all_batches_empty_or_seed(self):
        from semantic_engine import BATCH
        for k in BATCH:self.e.batch(k)

class TestOtherApps(unittest.TestCase):
    def setUp(self):self.e=Engine();self.n=0
    def op(self,k,expected='000000',**kw):
        self.n+=1;kw.setdefault('REF',f'OTHER-{self.n}');r=self.e.run(k,**kw);self.assertEqual(r['RESULT'],expected,(k,r));return r
    def test_ac_admin(self):
        code='BG02';self.op('ac_grant',RELATED='TESTUSR',PRODUCT=code)
        self.op('bg_read','AC0008',ACCOUNT='NONE',USER='TESTUSR')
        self.op('ac_revoke',RELATED='TESTUSR',PRODUCT=code)
        self.op('bg_read','AC0001',ACCOUNT='NONE',USER='TESTUSR')
    def test_audit_read(self):
        self.op('ai_create',REF='AUDIT',CUSTOMER='NEWCLI',DATE='2099-12-31');r=self.op('ac_auditread',REF='AUDIT',PRODUCT='AI02');self.assertTrue(r['DATE'])
    def test_customer_lifecycle(self):
        self.op('ai_create',CUSTOMER='NEWCLI',DATE='2099-12-31');self.op('ai_renew',CUSTOMER='NEWCLI',DATE='2098-12-31');self.op('ai_suspend',CUSTOMER='NEWCLI');self.assertEqual(self.op('ai_read',CUSTOMER='NEWCLI')['STATE'],'I');self.op('ai_reactivate',CUSTOMER='NEWCLI');self.assertEqual(self.op('ai_read',CUSTOMER='NEWCLI')['STATE'],'A')
    def test_aml_lifecycle(self):
        kw={'CUSTOMER':'CLI000000001'};self.op('al_add',**kw);self.op('al_release',**kw);self.op('al_restrict',**kw);self.op('al_event',AMOUNT=123,**kw);self.assertEqual(self.e.batch('al_daily')['WS-COUNT'],1)
    def test_product_lifecycle(self):
        kw={'PRODUCT':'NEW001','CURRENCY':'ARS'};self.op('as_create',AMOUNT=1000,LIMIT=50,HELD=2,**kw);self.op('as_change',AMOUNT=2000,LIMIT=100,HELD=3,**kw);self.op('as_disable',**kw);self.op('as_enable',**kw);self.assertEqual(self.e.raw("SELECT MAX_AMOUNT,OD_LIMIT,FEE FROM AS_PRODUCT WHERE PRODUCT_ID='NEW001'"),[(2000,100,3)])
    def test_cash_lifecycle(self):
        self.op('bk_close',CURRENCY='ARS',AMOUNT=100000);self.op('bk_reopen',CURRENCY='ARS',AMOUNT=100000);self.op('bk_open',CURRENCY='USD',AMOUNT=100);self.assertEqual(self.op('bk_read',CURRENCY='USD')['BALANCE'],100)
    def test_accounting_queries_and_archive(self):
        self.op('bg_open',ACCOUNT='A1',CUSTOMER='CLI000000001',PRODUCT='AH0001',CURRENCY='ARS');self.op('bg_credit',ACCOUNT='A1',CURRENCY='ARS',AMOUNT=100,REF='C1');self.op('ba_check',ACCOUNT='A1',KIND='C',REF='C1');self.assertEqual(self.op('ba_count',REF='C1')['AVAILABLE'],2);self.assertEqual(self.op('ba_total',ACCOUNT='A1',CURRENCY='ARS')['BALANCE'],-100)
        self.e.batch('ba_eod');self.assertEqual(self.op('ba_trial',DATE=datetime.date.today().isoformat(),CURRENCY='ARS')['BALANCE'],0)
        self.e.db.execute("UPDATE BA_ENTRY SET EVENT_DATE='2000-01-01'");self.e.db.commit();self.e.batch('b1_archive');self.assertEqual(self.op('b1_read',ACCOUNT='A1',REF='C1')['AVAILABLE'],2);self.assertEqual(self.op('b1_count',ACCOUNT='A1',DATE='2000-01-01')['AVAILABLE'],2);self.op('b1_export',ACCOUNT='A1',REF='EXP');self.op('b1_cancel',REF='EXP');self.assertEqual(self.op('b1_status',REF='EXP')['STATE'],'C')
    def test_currency_mismatch(self):
        self.op('bg_open',ACCOUNT='A1',CUSTOMER='CLI000000001',PRODUCT='AH0001',CURRENCY='ARS');self.op('bg_credit','BG0001',ACCOUNT='A1',CURRENCY='USD',AMOUNT=10)

if __name__=='__main__':unittest.main()
