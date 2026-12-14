import zipfile,csv,io,json,time,hashlib,os,argparse
from pathlib import Path
BASE=Path(__file__).resolve().parent; OUT=BASE.parent/'altamira_core_bancario_v2.zip'; ROOT='altamira-sintetico/'
# Volumetria aproximada; se suma el nucleo funcional conservado.
A=[('BG','BG','cuentas',1990000),('BL','BL','codigos operacion',220000),('BO','BO','impactacion',280000),('BP','BP','lanzamiento OPS',240000),('BQ','BQ','chequeras bloqueos',230000),('BX','BX','incidencias',230000),('PQ','PQ','paquetes',180000),('YY','YY','tareas',120000),('AC','AC','facultades',4000000),('AI','AI','clientes',4200000),('AL','AL','restricciones',3000000),('AM','AM','medios pago',5300000),('AP','AP','prestamos',6000000),('AS','AS','productos',4000000),('BA(1)','B1','historico contable',3000000),('BA','BA','contabilidad',5400000),('BE','BE','titulos',4000000),('BK','BK','caja',3000000),('BS','BS','riesgo Basilea',2400000),('BT(1)','BT','banca telefonica',1800000),('BY','BY','business transfers',4000000),('TC','TC','tablas corporativas',1400000),('AR','AR','arquitectura (alias sintetico)',800000),('QG','QG','auxiliar supuesto',600000)]
A=[(f,p,t,g+(59980000-sum(x[3] for x in A) if p=='AP' else 0)) for f,p,t,g in A]
DOM=dict(BG='APERTURA DEBITO CREDITO RETENCION CIERRE SOBREGIRO REVERSO EXTRACTO',BL='CATALOGO VIGENCIA SIGNO CANAL',BO='IMPACTO CONTABIL FECHA REVERSO',BP='LANZAMIENTO LOTE PRIORIDAD REINTENTO',BQ='CHEQUERA BLOQUEO AVISO CHEQUE',BX='INCIDENCIA REGULARIZACION RECHAZO ESCALADO',PQ='PAQUETE BONIFICACION ELEGIBILIDAD BAJA',YY='TAREA ASIGNACION VENCIMIENTO CIERRE',AC='FACULTAD FIRMA AUDITORIA SEGREGACION',AI='IDENTIDAD KYC CLIENTE SEGMENTO',AL='LISTA ALERTA MONITOREO UMBRAL',AM='AUTORIZACION COMPRA TARJETA LIQUIDACION',AP='DESEMBOLSO CUOTA MORA PREPAGO GARANTIA',AS='PRODUCTO TARIFA MONEDA SUBPRODUCTO',B1='ARCHIVO RETENCION EXPORTACION RECUPERACION',BA='ASIENTO CONCILIACION CIERRE DIVISA',BE='CUSTODIA LIQUIDACION CUPON POSICION',BK='CAJA RETIRO DEPOSITO ARQUEO',BS='EXPOSICION PONDERACION CAPITAL GARANTIA',BT='IDENTIFICACION CONSULTA CANAL ORDEN',BY='TRANSFERENCIA BENEFICIARIO LOTE LIQUIDACION',TC='VIGENCIA CODIGO DOMINIO VALOR',AR='ERROR TRAZA CONTROL CANCELACION',QG='REFERENCIA CLAVE VIGENCIA CONSULTA')
CROSS={'BG':['TC','BL','PQ','BQ','AI'],'BL':['TC','AS'],'BO':['BG','BA','TC'],'BP':['BL','BO','BQ'],'BQ':['BG','TC'],'BX':['BG','YY'],'PQ':['AS','BG'],'YY':['AC','BG'],'AC':['TC','AR'],'AI':['AL','TC'],'AL':['TC','AI'],'AM':['BG','TC'],'AP':['BG','BA'],'AS':['TC','AI'],'B1':['BA','BG'],'BA':['BG','TC'],'BE':['BG','BA'],'BK':['BG','BA'],'BS':['BG','AP'],'BT':['BG','AI'],'BY':['BG','BL'],'TC':['AR'],'AR':['TC'],'QG':['TC','BG']}
TYPES=['1C','2C','3C','4C','7C','9C']; DEST={'1C':'2C','2C':'7C','3C':'4C','4C':'9C'}
def build(p,k,n,branches,domain):
 name=f'{p}{k}{n:04d}'; db=k in ('2C','4C'); dest=DEST.get(k); seq=n%4==0
 s=['IDENTIFICATION DIVISION.',f'PROGRAM-ID. {name}.','*ALTAMIRA LAB - MATRIZ SINTETICA DE '+domain,'*VARIANTE VOLUMETRICA / NO REGLA PRODUCTIVA','*COBOL OBJETIVO '+('6.x' if n%7==0 else '4.2'),'*2026-12-14 ALTA MATRIZ PARAMETRICA','ENVIRONMENT DIVISION.','DATA DIVISION.','WORKING-STORAGE SECTION.','01 WS-RESP PIC S9(9) COMP.','01 WS-LENGTH PIC S9(4) COMP.',f'COPY {p}NC{n:04d}.','01 WS-PGM PIC X(8).']
 if db:s+=['EXEC SQL INCLUDE SQLCA END-EXEC.',f'EXEC SQL INCLUDE {p}GTPOL END-EXEC.',f'EXEC SQL INCLUDE {p}TCPOL END-EXEC.']
 s+=['LINKAGE SECTION.','01 DFHCOMMAREA.','   COPY ARNC0100.','PROCEDURE DIVISION USING DFHCOMMAREA.',"    MOVE '000000' TO VP-RESULT",'    MOVE ZERO TO VP-RATE','    IF VP-POLICY = SPACES',f"        MOVE '{p}{n:06d}' TO VP-POLICY",'    END-IF','    IF VP-AMOUNT < ZERO',"        MOVE 'VP0001' TO VP-RESULT",'        GOBACK','    END-IF','    PERFORM 1000-DECISION',"    IF VP-RESULT NOT = '000000' GOBACK END-IF"]
 if dest:
  if k=='1C':s+=['    MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH','    EXEC CICS LINK',f"      PROGRAM('{p}{dest}{n:04d}')",'      COMMAREA(DFHCOMMAREA) LENGTH(WS-LENGTH)','      RESP(WS-RESP) END-EXEC','    IF WS-RESP NOT = DFHRESP(NORMAL)',"        MOVE 'VP0005' TO VP-RESULT",'    END-IF']
  else:s+=[f"    CALL '{p}{dest}{n:04d}' USING DFHCOMMAREA"]
  s+=["    IF VP-RESULT NOT = '000000' GOBACK END-IF"]
 cross=''
 if db and n%3==0:
  partner=CROSS[p][n%len(CROSS[p])]; cross=partner+k+'0900'
  if n%5==0:s += [f"    MOVE '{cross}' TO WS-PGM",'    CALL WS-PGM USING DFHCOMMAREA']
  elif k=='2C':s += ['    MOVE LENGTH OF DFHCOMMAREA TO WS-LENGTH','    EXEC CICS LINK',f"      PROGRAM('{cross}')",'      COMMAREA(DFHCOMMAREA) LENGTH(WS-LENGTH)','      RESP(WS-RESP) END-EXEC','    IF WS-RESP NOT = DFHRESP(NORMAL)',"        MOVE 'VP0005' TO VP-RESULT",'    END-IF']
  else:s += [f"    CALL '{cross}' USING DFHCOMMAREA"]
  s += ["    IF VP-RESULT NOT = '000000' GOBACK END-IF"]
 if db:s+=['    PERFORM 2000-PARAMETRO']
 if p in ('B1','AC','BK','AI','AL') and n%9==0:
  s=[v.replace("IF VP-RESULT NOT = '000000' GOBACK END-IF","IF VP-RESULT NOT = '000000' GO TO 9000-FIN END-IF") for v in s]
  s+=['9000-FIN.']
 s+=['    GOBACK.','1000-DECISION.','    EVALUATE VP-SEGMENT']+branches+['      WHEN OTHER',"        MOVE 'VP0006' TO VP-RESULT",'    END-EVALUATE.']
 if db:s+=['2000-PARAMETRO.','    EXEC SQL SELECT MINIMUM, MAXIMUM, RATE','      INTO :WS-MIN, :WS-MAX, :WS-RATE',f'      FROM SYNTH.{p}_POLICY','      WHERE POLICY_ID = :VP-POLICY','        AND SEGMENT = :VP-SEGMENT','    END-EXEC','    EVALUATE SQLCODE','      WHEN ZERO','        IF VP-AMOUNT < WS-MIN OR VP-AMOUNT > WS-MAX',"            MOVE 'VP0004' TO VP-RESULT",'        ELSE MOVE WS-RATE TO VP-RATE END-IF','      WHEN 100',"        MOVE 'VP0006' TO VP-RESULT",'      WHEN OTHER',"        MOVE 'VP0007' TO VP-RESULT",'    END-EVALUATE.']
 lines=[('      '+v if v.startswith('*') else '       '+v) for v in s]; assert max(map(len,lines))<=72
 data=('\n'.join(v.ljust(72)+f'{(i+1)*10:08d}' for i,v in enumerate(lines)) if seq else '\n'.join(lines))+'\n'
 return name,data.encode('ascii'),len(lines),dest,cross

def rules(n,r):
 a=[]
 for j in range(r):
  lo=(n*13+j*7)%1000; hi=lo+1000+(n*17+j*37)%80000; rate=(n*7+j*11)%5000; ch='TDS'[(j+n)%3]
  a += [f'      WHEN {j+1:03d}',f'        MOVE {lo} TO WS-MIN',f'        MOVE {hi} TO WS-MAX',f'        MOVE {rate/10000:.4f} TO WS-RATE',"        IF VP-STATE NOT = 'A'","            MOVE 'VP0002' TO VP-RESULT",f"        ELSE IF VP-CHANNEL NOT = '{ch}'","            MOVE 'VP0003' TO VP-RESULT",'        ELSE IF VP-AMOUNT < WS-MIN','             OR VP-AMOUNT > WS-MAX',"            MOVE 'VP0004' TO VP-RESULT",'        ELSE','            MOVE WS-RATE TO VP-RATE','        END-IF END-IF END-IF']
 return a

def generate(out=OUT):
 start=time.time(); stats={}; manifest=io.StringIO(); w=csv.writer(manifest);w.writerow(['path','app','program','type','physical_lines','sha256','policy_family','direct_target','cross_target','role'])
 with zipfile.ZipFile(out,'w',compression=zipfile.ZIP_DEFLATED,compresslevel=4,allowZip64=True) as z:
  for folder,p,title,goal in A:
   loc=num=0;n=2000; ds=DOM[p].split()
   while loc<goal:
    r=min(105,max(1,round(((goal-loc)/6-45)/14))); branches=rules(n,r); domain=ds[n%len(ds)]
    cp=f'      * MATRIZ {domain} / GRUPO {p}{n:04d}\n       01 WS-MAX PIC S9(13)V99 COMP-3.\n       01 WS-MIN PIC S9(13)V99 COMP-3.\n       01 WS-RATE PIC 9(3)V9(4) COMP-3.\n       78 WS-POLICY-CODE VALUE \'{p}{n:06d}\'.\n'
    z.writestr(ROOT+f'{folder}/src/cobol_artifacts/copybooks/{p}NC{n:04d}.cpy',cp)
    for k in TYPES:
     name,data,count,dest,cross=build(p,k,n,branches,domain); path=f'{folder}/src/cobol_artifacts/programs/{name}.cbl'; z.writestr(ROOT+path,data);w.writerow([path,folder,name,k,count,hashlib.sha256(data).hexdigest(),domain,f'{p}{dest}{n:04d}' if dest else '',cross, 'SCALE_POLICY']);loc+=count;num+=1
    n+=1
   stats[folder]={'prefix':p,'description':title,'target':goal,'scale_cobol_lines':loc,'scale_programs':num};print(folder,loc,num,round(time.time()-start,1),flush=True)
  z.writestr(ROOT+'docs/reference/scale_inventory.csv',manifest.getvalue())
  z.writestr(ROOT+'tools/generate_scale.py',Path(__file__).read_bytes())
 (out.parent/'scale_stats.json').write_text(json.dumps(stats,indent=2,ensure_ascii=False))
 print('DONE',sum(x['scale_cobol_lines'] for x in stats.values()),out.stat().st_size,flush=True)
if __name__=='__main__':
 ap=argparse.ArgumentParser();ap.add_argument('--output',type=Path,default=OUT);args=ap.parse_args();generate(args.output)
