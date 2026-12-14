> **Anexo de regresión V1 migrado a V2.** Los nombres técnicos fueron renumerados; las cifras y denominaciones históricas no representan el corpus V2. Ver los documentos V2 en la raíz de docs.

# BG — Cuentas: referencia funcional y técnica

## 1. Modelo de dominio y reglas transversales
- `BG_ACCOUNT`: estado A activa, B bloqueada, D inactiva, C cancelada (baja lógica, sin reactivación). `BALANCE` saldo contable; `HELD` suma de retenciones activas; `OD_LIMIT` sobregiro contractual; disponible = BALANCE − HELD + OD_LIMIT.
- `BG_OWNER`: titular principal registrado en cuenta y cotitulares, estado A/I. No se puede retirar titular principal.
- `BG_MOVEMENT`: referencia + cuenta + naturaleza D/C; importes positivos, saldo se actualiza con signo según naturaleza. No se modifica el movimiento original.
- `BG_HOLD`: A activa, R liberada, C consumida. Captura y liberación integrales, no parciales.
- `BG_REVERSAL`: unicidad por referencia original y cuenta, y por nueva referencia y cuenta. Solo reverso de débito.
- `BG_SNAPSHOT`, `BG_RECON`, `BG_STATEMENT`, `BG_STMT_LINE`: históricos, diferencias y solicitudes/materialización de extractos.
- Autorización de origen AC, usuario CICS y sucursal, propagación del resultado al propietario de la UOW. No se persiste en caso de error; las referencias únicas evitan doble contabilización, pero un duplicado devuelve error (no replay idempotente).
- Se verifica titular principal para AML/KYC de movimientos; la política de titularidad para canales se aplica en AM/AP, no se modela autenticación bancaria de cliente final.
- Reglas sintéticas, no certificadas como Altamira oficial. Los valores por defecto, umbrales, estado de productos, ventanas y políticas son supuestos.

## 2. Inventario BG — 29 servicios y 6 procesos batch
| Código | Transacción | Caso de uso | Modalidad |
|---|---|---|---|
| BG2C0010 | BG01 | Alta de cuenta | Escritura |
| BG2C0020 | BG02 | Consultar cuenta y saldos | Consulta/validación |
| BG2C0030 | — | Validar cuenta operativa | Consulta/validación |
| BG2C0040 | — | Validar titularidad | Consulta/validación |
| BG2C0050 | BG05 | Modificar datos de cuenta | Escritura |
| BG2C0060 | BG06 | Bloquear cuenta | Escritura |
| BG2C0070 | BG07 | Desbloquear cuenta | Escritura |
| BG2C0080 | BG08 | Marcar cuenta inactiva | Escritura |
| BG2C0090 | BG09 | Reactivar cuenta inactiva | Escritura |
| BG2C0100 | — | Bloquear fila para mantenimiento | Consulta/validación |
| BG2C0110 | BG11 | Baja lógica de cuenta | Escritura |
| BG2C0120 | BG12 | Alta de cotitular | Escritura |
| BG2C0130 | BG13 | Baja de cotitular | Escritura |
| BG2C0140 | BG14 | Reactivar cotitular | Escritura |
| BG2C0150 | BG15 | Débito en cuenta | Escritura |
| BG2C0160 | BG16 | Crédito en cuenta | Escritura |
| BG2C0170 | BG17 | Transferencia entre cuentas | Escritura |
| BG2C0180 | BG18 | Constituir retención | Escritura |
| BG2C0190 | BG19 | Liberar retención | Escritura |
| BG2C0200 | BG20 | Consumir retención | Escritura |
| BG2C0210 | BG21 | Reversar débito | Escritura |
| BG2C0220 | BG22 | Consultar movimiento | Consulta/validación |
| BG2C0230 | BG23 | Consultar retención | Consulta/validación |
| BG2C0240 | BG24 | Modificar sobregiro contractual | Escritura |
| BG2C0250 | BG25 | Cobrar comisión parametrizada | Escritura |
| BG2C0260 | BG26 | Solicitar estado de cuenta | Escritura |
| BG2C0270 | BG27 | Consultar estado de solicitud | Consulta/validación |
| BG2C0280 | BG28 | Consultar saldo histórico | Consulta/validación |
| BG2C0290 | BG29 | Consultar diferencia de conciliación | Consulta/validación |

## 3. Casos de uso y evidencia de reglas (ground truth)

### BG2C0010 — Alta de cuenta
Crea cuenta activa con saldo y retenciones cero, límite de sobregiro del producto y titular principal.
- Entrada: ACCOUNT, CUSTOMER, PRODUCT, CURRENCY, BRANCH, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0010.cbl`, `BG7C0010.cbl`, `BG2C1010.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-CUSTOMER = SPACES` → `AC0003`: CUSTOMER obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-PRODUCT = SPACES` → `AC0003`: PRODUCT obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT NOT = 0` → `AC0003`: Apertura con saldo cero; fondeo por crédito separado.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - LINK `AS2C0010` (AS): Recuperar sobregiro contractual; devuelve LIMIT.
  - SQL: `INSERT INTO SYNTH.BG_ACCOUNT VALUES (:CX-ACCOUNT,:CX-CUSTOMER,:CX-PRODUCT,:CX-CURRENCY,:CX-BRANCH,'A',0,0,:CX-LIMIT,CURRENT DATE,CURRENT DATE)`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
  - SQL: `INSERT INTO SYNTH.BG_OWNER VALUES (:CX-ACCOUNT,:CX-CUSTOMER,'A')`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, AS2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0020 — Consultar cuenta y saldos
Devuelve titular, producto, moneda, estado, saldo contable, retenciones, sobregiro y disponible.
- Entrada: ACCOUNT; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0020.cbl`, `BG7C0020.cbl`, `BG2C1020.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT CUSTOMER_ID,PRODUCT_ID,CURRENCY,STATE,BALANCE,HELD,OD_LIMIT,BALANCE-HELD+OD_LIMIT,UPDATE_DATE INTO :CX-CUSTOMER,:CX-PRODUCT,:CX-CURRENCY,:CX-STATE,:CX-BALANCE,:CX-HELD,:CX-LIMIT,:CX-AVAILABLE,:CX-DATE FROM SYNTH.BG_ACCOUNT WHERE ACCOUNT_ID=:CX-ACCOUNT`.
    - SQLCODE 100: `AC0008`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0030 — Validar cuenta operativa
Exige estado A y moneda coincidente cuando viene informada.
- Entrada: ACCOUNT; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0030.cbl`, `BG7C0030.cbl`, `BG2C1030.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT STATE INTO :CX-STATE FROM SYNTH.BG_ACCOUNT WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A' AND (:CX-CURRENCY='' OR CURRENCY=:CX-CURRENCY) WITH RS USE AND KEEP UPDATE LOCKS`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0040 — Validar titularidad
Comprueba titular principal o cotitular activo y cuenta no cancelada.
- Entrada: ACCOUNT, CUSTOMER; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0040.cbl`, `BG7C0040.cbl`, `BG2C1040.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CUSTOMER = SPACES` → `AC0003`: CUSTOMER obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT O.STATE INTO :CX-STATE FROM SYNTH.BG_OWNER O JOIN SYNTH.BG_ACCOUNT A ON A.ACCOUNT_ID=O.ACCOUNT_ID WHERE O.ACCOUNT_ID=:CX-ACCOUNT AND O.CUSTOMER_ID=:CX-CUSTOMER AND O.STATE='A' AND A.STATE<>'C'`.
    - SQLCODE 100: `BG0007`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0050 — Modificar datos de cuenta
Modifica sucursal de cuenta activa; moneda, titular principal y producto no se modifican por este servicio.
- Entrada: ACCOUNT, BRANCH, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0050.cbl`, `BG7C0050.cbl`, `BG2C1050.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET BRANCH_ID=:CX-BRANCH,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0001`.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0060 — Bloquear cuenta
Transición activa a bloqueada; preserva saldo y retenciones.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0060.cbl`, `BG7C0060.cbl`, `BG2C1060.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET STATE='B',UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0001`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0070 — Desbloquear cuenta
Transición B a A tras validar cliente y listas; no levanta cierre ni inactividad.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0070.cbl`, `BG7C0070.cbl`, `BG2C1070.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET STATE='A',UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='B'`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0001`.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0080 — Marcar cuenta inactiva
Transición A a D si no hubo actualización durante 365 días y no tiene retenciones.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0080.cbl`, `BG7C0080.cbl`, `BG2C1080.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET STATE='D',UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A' AND UPDATE_DATE<=CURRENT DATE - 365 DAYS AND HELD=0`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0001`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0090 — Reactivar cuenta inactiva
Transición D a A previa validación KYC y AML.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0090.cbl`, `BG7C0090.cbl`, `BG2C1090.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET STATE='A',UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='D'`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0001`.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0100 — Bloquear fila para mantenimiento
Retiene lock de actualización de cuenta elegible hasta syncpoint.
- Entrada: ACCOUNT; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0100.cbl`, `BG7C0100.cbl`, `BG2C1100.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT STATE INTO :CX-STATE FROM SYNTH.BG_ACCOUNT WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE<>'C' WITH RS USE AND KEEP UPDATE LOCKS`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0110 — Baja lógica de cuenta
Cancela cuenta A/B/D si saldo contable y retenciones son cero, no hay tarjetas ni préstamos vigentes. Conserva histórico.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0110.cbl`, `BG7C0110.cbl`, `BG2C1110.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0100` (BG): Serializar cierre frente a altas de vínculos.
  - LINK `AM2C0010` (AM): Consultar tarjetas activas o bloqueadas.
  - LINK `AP2C0010` (AP): Consultar préstamos vigentes.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET STATE='C',UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE IN ('A','B','D') AND BALANCE=0 AND HELD=0 AND NOT EXISTS (SELECT 1 FROM SYNTH.AM_CARD WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE IN ('A','B')) AND NOT EXISTS (SELECT 1 FROM SYNTH.AP_LOAN WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A')`.
    - SQLCODE 100: `BG0003`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0003`.
  - SQL: `UPDATE SYNTH.BG_OWNER SET STATE='I' WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A'`.
    - SQLCODE 100: `BG0003`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0003`.
- Cierre transitivo de servicios: AC2C0010, AM2C0010, AP2C0010, BG2C0100.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0120 — Alta de cotitular
Vincula cliente activo a cuenta operativa.
- Entrada: ACCOUNT, CUSTOMER, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0120.cbl`, `BG7C0120.cbl`, `BG2C1120.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CUSTOMER = SPACES` → `AC0003`: CUSTOMER obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0030` (BG): Validar estado activo y moneda cuando informada.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - SQL: `INSERT INTO SYNTH.BG_OWNER VALUES (:CX-ACCOUNT,:CX-CUSTOMER,'A')`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, BG2C0030.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0130 — Baja de cotitular
Inhabilita vínculo de cotitular; nunca elimina titular principal.
- Entrada: ACCOUNT, CUSTOMER, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0130.cbl`, `BG7C0130.cbl`, `BG2C1130.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CUSTOMER = SPACES` → `AC0003`: CUSTOMER obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0030` (BG): Validar estado activo y moneda cuando informada.
  - SQL: `UPDATE SYNTH.BG_OWNER SET STATE='I' WHERE ACCOUNT_ID=:CX-ACCOUNT AND CUSTOMER_ID=:CX-CUSTOMER AND STATE='A' AND NOT EXISTS (SELECT 1 FROM SYNTH.BG_ACCOUNT A WHERE A.ACCOUNT_ID=:CX-ACCOUNT AND A.CUSTOMER_ID=:CX-CUSTOMER)`.
    - SQLCODE 100: `BG0007`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0007`.
- Cierre transitivo de servicios: AC2C0010, BG2C0030.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0140 — Reactivar cotitular
Reactiva un vínculo previamente inhabilitado previa validación de cliente.
- Entrada: ACCOUNT, CUSTOMER, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0140.cbl`, `BG7C0140.cbl`, `BG2C1140.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CUSTOMER = SPACES` → `AC0003`: CUSTOMER obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0030` (BG): Validar estado activo y moneda cuando informada.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - SQL: `UPDATE SYNTH.BG_OWNER SET STATE='A' WHERE ACCOUNT_ID=:CX-ACCOUNT AND CUSTOMER_ID=:CX-CUSTOMER AND STATE='I'`.
    - SQLCODE 100: `BG0007`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0007`.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, BG2C0030.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0150 — Débito en cuenta
Debita importe positivo solo en cuenta activa y misma moneda, con fondos disponibles incluyendo sobregiro; registra movimiento y contabilidad.
- Entrada: REF, ACCOUNT, CURRENCY; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0150.cbl`, `BG7C0150.cbl`, `BG2C1150.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT <= ZERO` → `AC0004`: Importe estrictamente positivo.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - LINK `AS2C0010` (AS): Validar producto, moneda y máximo por operación.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET BALANCE=BALANCE-:CX-AMOUNT,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A' AND CURRENCY=:CX-CURRENCY AND BALANCE-HELD+OD_LIMIT>=:CX-AMOUNT`.
    - SQLCODE 100: `BG0002`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0002`.
  - SQL: `INSERT INTO SYNTH.BG_MOVEMENT VALUES (:CX-REF,:CX-ACCOUNT,'D',:CX-AMOUNT,:CX-CURRENCY,CURRENT DATE,:CX-RELATED)`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
  - LINK `BA2C0010` (BA): Registrar dos partidas contables de signo opuesto; parámetros sustituidos: {'KIND': "'D'"}.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0160 — Crédito en cuenta
Acredita importe positivo en cuenta activa y moneda coincidente; exige KYC y validación de producto y AML; genera partidas.
- Entrada: REF, ACCOUNT, CURRENCY; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0160.cbl`, `BG7C0160.cbl`, `BG2C1160.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT <= ZERO` → `AC0004`: Importe estrictamente positivo.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - LINK `AS2C0010` (AS): Validar producto, moneda y máximo por operación.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET BALANCE=BALANCE+:CX-AMOUNT,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A' AND CURRENCY=:CX-CURRENCY`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0001`.
  - SQL: `INSERT INTO SYNTH.BG_MOVEMENT VALUES (:CX-REF,:CX-ACCOUNT,'C',:CX-AMOUNT,:CX-CURRENCY,CURRENT DATE,:CX-RELATED)`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
  - LINK `BA2C0010` (BA): Registrar dos partidas contables de signo opuesto; parámetros sustituidos: {'KIND': "'C'"}.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0170 — Transferencia entre cuentas
Debita origen y acredita destino, misma moneda y referencia. Un fallo revierte ambas piernas.
- Entrada: REF, ACCOUNT, TARGET, CURRENCY; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0170.cbl`, `BG7C0170.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-TARGET = SPACES` → `AC0003`: TARGET obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT <= ZERO` → `AC0004`: Importe estrictamente positivo.
  - `CX-ACCOUNT = CX-TARGET` → `BG0004`: Origen y destino distintos.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0150` (BG): Debitar origen.
  - LINK `BG2C0160` (BG): Acreditar destino; sustituye {'ACCOUNT': 'CX-TARGET'}.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010, BG2C0020, BG2C0150, BG2C0160.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0180 — Constituir retención
Reserva fondos sin alterar saldo contable, con vencimiento no anterior a la fecha actual.
- Entrada: REF, ACCOUNT, CURRENCY, DATE; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0180.cbl`, `BG7C0180.cbl`, `BG2C1180.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-DATE = SPACES` → `AC0003`: DATE obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT <= ZERO` → `AC0004`: Importe estrictamente positivo.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - LINK `AS2C0010` (AS): Validar producto, moneda y máximo por operación.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET HELD=HELD+:CX-AMOUNT,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A' AND CURRENCY=:CX-CURRENCY AND BALANCE-HELD+OD_LIMIT>=:CX-AMOUNT AND DATE(:CX-DATE)>=CURRENT DATE`.
    - SQLCODE 100: `BG0002`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0002`.
  - SQL: `INSERT INTO SYNTH.BG_HOLD VALUES (:CX-REF,:CX-ACCOUNT,:CX-AMOUNT,'A',DATE(:CX-DATE))`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, AS2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0190 — Liberar retención
Libera íntegramente retención activa, incluso cuenta bloqueada, sin asiento contable.
- Entrada: REF, ACCOUNT, CURRENCY, RELATED; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0190.cbl`, `BG7C0190.cbl`, `BG2C1190.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-RELATED = SPACES` → `AC0003`: RELATED obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT <= ZERO` → `AC0004`: Importe estrictamente positivo.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `UPDATE SYNTH.BG_HOLD SET STATE='R' WHERE REF_ID=:CX-RELATED AND ACCOUNT_ID=:CX-ACCOUNT AND AMOUNT=:CX-AMOUNT AND STATE='A'`.
    - SQLCODE 100: `BG0005`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0005`.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET HELD=HELD-:CX-AMOUNT,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE IN ('A','B','D') AND CURRENCY=:CX-CURRENCY AND HELD>=:CX-AMOUNT`.
    - SQLCODE 100: `BG0005`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0005`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0200 — Consumir retención
Consume retención activa no vencida, reduce saldo y retenido en el mismo importe, contabiliza débito sin volver a exigir fondos libres.
- Entrada: REF, ACCOUNT, CURRENCY, RELATED; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0200.cbl`, `BG7C0200.cbl`, `BG2C1200.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-RELATED = SPACES` → `AC0003`: RELATED obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT <= ZERO` → `AC0004`: Importe estrictamente positivo.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AI2C0010` (AI): Verificar cliente activo y KYC vigente.
  - LINK `AL2C0010` (AL): Aplicar restricciones y umbral AML.
  - LINK `AS2C0010` (AS): Validar producto, moneda y máximo por operación.
  - SQL: `UPDATE SYNTH.BG_HOLD SET STATE='C' WHERE REF_ID=:CX-RELATED AND ACCOUNT_ID=:CX-ACCOUNT AND AMOUNT=:CX-AMOUNT AND STATE='A' AND EXPIRY>=CURRENT DATE`.
    - SQLCODE 100: `BG0005`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0005`.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET HELD=HELD-:CX-AMOUNT,BALANCE=BALANCE-:CX-AMOUNT,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A' AND CURRENCY=:CX-CURRENCY AND HELD>=:CX-AMOUNT`.
    - SQLCODE 100: `BG0005`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0005`.
  - SQL: `INSERT INTO SYNTH.BG_MOVEMENT VALUES (:CX-REF,:CX-ACCOUNT,'D',:CX-AMOUNT,:CX-CURRENCY,CURRENT DATE,:CX-RELATED)`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
  - LINK `BA2C0010` (BA): Registrar dos partidas contables de signo opuesto; parámetros sustituidos: {'KIND': "'D'"}.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0210 — Reversar débito
Reversa íntegramente débito original de cuenta; recupera importe original; prohíbe duplicidad de reverso. Crédito compensatorio, sin borrar movimiento.
- Entrada: REF, ACCOUNT, CURRENCY, RELATED; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0210.cbl`, `BG7C0210.cbl`, `BG2C1210.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-RELATED = SPACES` → `AC0003`: RELATED obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-REF = CX-RELATED` → `BG0006`: Referencia de reverso distinta del original.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT AMOUNT INTO :CX-AMOUNT FROM SYNTH.BG_MOVEMENT WHERE REF_ID=:CX-RELATED AND ACCOUNT_ID=:CX-ACCOUNT AND CURRENCY=:CX-CURRENCY AND KIND='D'`.
    - SQLCODE 100: `BG0006`; -803: `AC0009`; otros: `AC0007`.
  - SQL: `INSERT INTO SYNTH.BG_REVERSAL VALUES (:CX-RELATED,:CX-ACCOUNT,:CX-REF)`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT SET BALANCE=BALANCE+:CX-AMOUNT,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND CURRENCY=:CX-CURRENCY AND STATE IN ('A','B','D')`.
    - SQLCODE 100: `BG0001`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0001`.
  - SQL: `INSERT INTO SYNTH.BG_MOVEMENT VALUES (:CX-REF,:CX-ACCOUNT,'C',:CX-AMOUNT,:CX-CURRENCY,CURRENT DATE,:CX-RELATED)`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
  - LINK `BA2C0010` (BA): Registrar dos partidas contables de signo opuesto; parámetros sustituidos: {'KIND': "'C'"}.
- Cierre transitivo de servicios: AC2C0010, BA2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0220 — Consultar movimiento
Recupera importe, moneda, fecha y referencia relacionada por cuenta/referencia/naturaleza.
- Entrada: ACCOUNT, REF, KIND; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0220.cbl`, `BG7C0220.cbl`, `BG2C1220.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-KIND = SPACES` → `AC0003`: KIND obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-KIND NOT = 'C' AND CX-KIND NOT = 'D'` → `AC0003`: Naturaleza C o D.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT AMOUNT,CURRENCY,EVENT_DATE,RELATED INTO :CX-AMOUNT,:CX-CURRENCY,:CX-DATE,:CX-RELATED FROM SYNTH.BG_MOVEMENT WHERE ACCOUNT_ID=:CX-ACCOUNT AND REF_ID=:CX-REF AND KIND=:CX-KIND`.
    - SQLCODE 100: `AC0008`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0230 — Consultar retención
Devuelve importe, estado y vencimiento.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0230.cbl`, `BG7C0230.cbl`, `BG2C1230.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT AMOUNT,STATE,EXPIRY INTO :CX-AMOUNT,:CX-STATE,:CX-DATE FROM SYNTH.BG_HOLD WHERE ACCOUNT_ID=:CX-ACCOUNT AND REF_ID=:CX-REF`.
    - SQLCODE 100: `AC0008`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0240 — Modificar sobregiro contractual
Cambia límite sin romper disponibilidad actual y sin superar máximo de sobregiro del producto.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0240.cbl`, `BG7C0240.cbl`, `BG2C1240.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
  - `CX-AMOUNT < 0` → `AC0003`: Límite no negativo.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - SQL: `UPDATE SYNTH.BG_ACCOUNT AS A SET OD_LIMIT=:CX-AMOUNT,UPDATE_DATE=CURRENT DATE WHERE ACCOUNT_ID=:CX-ACCOUNT AND STATE='A' AND BALANCE-HELD+:CX-AMOUNT>=0 AND EXISTS (SELECT 1 FROM SYNTH.AS_PRODUCT P WHERE P.PRODUCT_ID=A.PRODUCT_ID AND P.CURRENCY=A.CURRENCY AND P.STATE='A' AND P.OD_LIMIT>=:CX-AMOUNT)`.
    - SQLCODE 100: `BG0002`; -803: `AC0009`; otros: `AC0007`. Actualización de cero filas: `BG0002`.
- Cierre transitivo de servicios: AC2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0250 — Cobrar comisión parametrizada
Obtiene comisión de producto y debita el valor recuperado; no admite comisión cero.
- Entrada: REF, ACCOUNT, CURRENCY; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0250.cbl`, `BG7C0250.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-CURRENCY = SPACES` → `AC0003`: CURRENCY obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Recuperar titular principal y producto de la cuenta; devuelve CUSTOMER, PRODUCT.
  - LINK `AS2C0010` (AS): Consultar comisión configurada; sustituye {'AMOUNT': 'ZERO'}; devuelve HELD.
  - LINK `BG2C0150` (BG): Aplicar débito de comisión; sustituye {'AMOUNT': 'CX-HELD'}.
- Cierre transitivo de servicios: AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010, BG2C0020, BG2C0150.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0260 — Solicitar estado de cuenta
Registra solicitud persistente de extracto para cuenta existente, inclusive cerrada.
- Entrada: ACCOUNT, REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0260.cbl`, `BG7C0260.cbl`, `BG2C1260.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - LINK `BG2C0020` (BG): Validar existencia de cuenta.
  - SQL: `INSERT INTO SYNTH.BG_STATEMENT VALUES (:CX-REF,:CX-ACCOUNT,CURRENT DATE,'P')`.
    - SQLCODE 100: `AC0010`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010, BG2C0020.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0270 — Consultar estado de solicitud
Devuelve cuenta, fecha de solicitud y estado.
- Entrada: REF; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0270.cbl`, `BG7C0270.cbl`, `BG2C1270.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-REF = SPACES` → `AC0005`: REF obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT ACCOUNT_ID,REQUEST_DATE,STATE INTO :CX-ACCOUNT,:CX-DATE,:CX-STATE FROM SYNTH.BG_STATEMENT WHERE REF_ID=:CX-REF`.
    - SQLCODE 100: `AC0008`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0280 — Consultar saldo histórico
Consulta saldo contable, retenido y estado al cierre de fecha.
- Entrada: ACCOUNT, DATE; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0280.cbl`, `BG7C0280.cbl`, `BG2C1280.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-DATE = SPACES` → `AC0003`: DATE obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT BALANCE,HELD,STATE INTO :CX-BALANCE,:CX-HELD,:CX-STATE FROM SYNTH.BG_SNAPSHOT WHERE ACCOUNT_ID=:CX-ACCOUNT AND SNAP_DATE=DATE(:CX-DATE)`.
    - SQLCODE 100: `AC0008`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

### BG2C0290 — Consultar diferencia de conciliación
Consulta diferencia entre saldo operativo y contabilidad para fecha.
- Entrada: ACCOUNT, DATE; además VERSION, OP, USER, BRANCH.
- Evidencia: `BG/src/cobol_artifacts/programs/BG2C0290.cbl`, `BG7C0290.cbl`, `BG2C1290.cbl`.
- Validaciones explícitas:
  - `CX-VERSION NOT = CC-VERSION` → `AC0002`: Version del contrato V01.
  - `CX-ACCOUNT = SPACES` → `AC0003`: ACCOUNT obligatorio.
  - `CX-BRANCH = SPACES` → `AC0003`: BRANCH obligatorio.
  - `CX-DATE = SPACES` → `AC0003`: DATE obligatorio.
  - `CX-OP = SPACES` → `AC0003`: OP obligatorio.
  - `CX-USER = SPACES` → `AC0003`: USER obligatorio.
- Flujo ordenado:
  - LINK `AC2C0010` (AC): Validar facultad de origen.
  - SQL: `SELECT DIFFERENCE INTO :CX-BALANCE FROM SYNTH.BG_RECON WHERE ACCOUNT_ID=:CX-ACCOUNT AND RUN_DATE=DATE(:CX-DATE)`.
    - SQLCODE 100: `AC0008`; -803: `AC0009`; otros: `AC0007`.
- Cierre transitivo de servicios: AC2C0010.
- Resultado: `000000` si todo el flujo se completa; error de validación, dependencia o Db2 aborta UOW en gateway. Las consultas no generan asiento.

## 4. Interacciones salientes directas BG → otros aplicativos
| Origen | Destino | Aplicativo | Motivo |
|---|---|---|---|
| BG2C0010 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0010 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0010 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0010 | AS2C0010 | AS | Recuperar sobregiro contractual |
| BG2C0020 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0030 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0040 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0050 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0050 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0060 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0070 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0070 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0070 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0080 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0090 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0090 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0090 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0100 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0110 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0110 | AM2C0010 | AM | Consultar tarjetas activas o bloqueadas |
| BG2C0110 | AP2C0010 | AP | Consultar préstamos vigentes |
| BG2C0120 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0120 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0120 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0130 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0140 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0140 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0140 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0150 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0150 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0150 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0150 | AS2C0010 | AS | Validar producto, moneda y máximo por operación |
| BG2C0150 | BA2C0010 | BA | Registrar dos partidas contables de signo opuesto |
| BG2C0160 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0160 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0160 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0160 | AS2C0010 | AS | Validar producto, moneda y máximo por operación |
| BG2C0160 | BA2C0010 | BA | Registrar dos partidas contables de signo opuesto |
| BG2C0170 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0180 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0180 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0180 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0180 | AS2C0010 | AS | Validar producto, moneda y máximo por operación |
| BG2C0190 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0200 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0200 | AI2C0010 | AI | Verificar cliente activo y KYC vigente |
| BG2C0200 | AL2C0010 | AL | Aplicar restricciones y umbral AML |
| BG2C0200 | AS2C0010 | AS | Validar producto, moneda y máximo por operación |
| BG2C0200 | BA2C0010 | BA | Registrar dos partidas contables de signo opuesto |
| BG2C0210 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0210 | BA2C0010 | BA | Registrar dos partidas contables de signo opuesto |
| BG2C0220 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0230 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0240 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0250 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0250 | AS2C0010 | AS | Consultar comisión configurada |
| BG2C0260 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0270 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0280 | AC2C0010 | AC | Validar facultad de la operacion de origen |
| BG2C0290 | AC2C0010 | AC | Validar facultad de la operacion de origen |

## 5. Interacciones entrantes directas otros aplicativos → BG
| Origen | App | Destino BG | Motivo |
|---|---|---|---|
| AM2C0020 | AM | BG2C0040 | Validar titular |
| AM2C0020 | AM | BG2C0030 | Validar cuenta activa |
| AM2C0050 | AM | BG2C0180 | Reservar fondos de la compra |
| AM2C0060 | AM | BG2C0200 | Consumir retención y contabilizar débito |
| AM2C0070 | AM | BG2C0190 | Liberar retención de compra |
| AP2C0020 | AP | BG2C0040 | Validar cuenta del prestatario |
| AP2C0020 | AP | BG2C0030 | Serializar alta de préstamo con cierre |
| AP2C0020 | AP | BG2C0160 | Acreditar desembolso |
| AP2C0030 | AP | BG2C0150 | Debitar cuota |
| B12C0020 | B1 | BG2C0020 | Validar existencia de cuenta |
| BY2C0010 | BY | BG2C0170 | Ejecutar transferencia entre cuentas |
| BY2C0040 | BY | BG2C0020 | Obtener saldos y estado |
| BY2C0050 | BY | BG2C0260 | Registrar solicitud de extracto |
| BK2C0020 | BK | BG2C0160 | Acreditar depósito |
| BK2C0030 | BK | BG2C0150 | Debitar retiro |

## 6. Interacciones transitivas y a nivel de datos
Las siguientes cadenas son alcanzables por el código; no representan necesariamente ejecución exitosa (hay guard clauses).
| Origen externo | Servicios BG alcanzables | Otros servicios externos alcanzables |
|---|---|---|
| AM2C0020 | BG2C0030, BG2C0040 | AC2C0010 |
| AM2C0050 | BG2C0020, BG2C0180 | AC2C0010, AI2C0010, AL2C0010, AS2C0010 |
| AM2C0060 | BG2C0020, BG2C0200 | AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010 |
| AM2C0070 | BG2C0190 | AC2C0010 |
| AP2C0020 | BG2C0020, BG2C0030, BG2C0040, BG2C0160 | AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010 |
| AP2C0030 | BG2C0020, BG2C0150 | AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010 |
| B12C0020 | BG2C0020 | AC2C0010 |
| BY2C0010 | BG2C0020, BG2C0150, BG2C0160, BG2C0170 | AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010, BY2C0020 |
| BY2C0040 | BG2C0020 | AC2C0010 |
| BY2C0050 | BG2C0020, BG2C0260 | AC2C0010 |
| BK2C0020 | BG2C0020, BG2C0160 | AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010 |
| BK2C0030 | BG2C0020, BG2C0150 | AC2C0010, AI2C0010, AL2C0010, AS2C0010, BA2C0010 |

### Acceso SQL cruzado (incluye jobs)
| Programa | Tabla | Operación SQL |
|---|---|---|
| BG2C1110 | AM_CARD | UPDATE |
| BG2C1110 | AP_LOAN | UPDATE |
| BG2C1240 | AS_PRODUCT | UPDATE |
| AS4C0020 | BG_ACCOUNT | SELECT |
| AM4C0010 | BG_HOLD | UPDATE |
| BG4C0040 | BA_ENTRY | INSERT |
| BY4C0010 | BG_MOVEMENT | SELECT |
| BK4C0010 | BG_MOVEMENT | SELECT |

### Integridad referencial
| Tabla | Tabla relacionada | Clave |
|---|---|---|
| BG_ACCOUNT | AI_CUSTOMER | CUSTOMER_ID -> CUSTOMER_ID |
| BG_ACCOUNT | AS_PRODUCT | PRODUCT_ID, CURRENCY -> PRODUCT_ID, CURRENCY |
| BG_OWNER | BG_ACCOUNT | ACCOUNT_ID -> ACCOUNT_ID |
| BG_OWNER | AI_CUSTOMER | CUSTOMER_ID -> CUSTOMER_ID |
| BG_HOLD | BG_ACCOUNT | ACCOUNT_ID -> ACCOUNT_ID |
| BG_MOVEMENT | BG_ACCOUNT | ACCOUNT_ID -> ACCOUNT_ID |
| AM_CARD | BG_ACCOUNT | ACCOUNT_ID -> ACCOUNT_ID |
| AP_LOAN | BG_ACCOUNT | ACCOUNT_ID -> ACCOUNT_ID |

## 7. Procesos batch y dependencias de cierre
Se ejecutan en ventana controlada sin transacciones online concurrentes para modificaciones masivas. Planificador externo no incluido; orden en batch_schedule.csv.

### BG4C0010 / BGJ0FU00 — Vencimiento de retenciones
Libera retenciones anteriores al día hábil actual; actualiza suma retenida y estado en una sola transacción. Ventana batch exclusiva.
- Predecesores: ninguno.
- SQL: `UPDATE SYNTH.BG_ACCOUNT AS A SET HELD=HELD-(SELECT SUM(H.AMOUNT) FROM SYNTH.BG_HOLD H WHERE H.ACCOUNT_ID=A.ACCOUNT_ID AND H.STATE='A' AND H.EXPIRY<CURRENT DATE),UPDATE_DATE=CURRENT DATE WHERE EXISTS (SELECT 1 FROM SYNTH.BG_HOLD H WHERE H.ACCOUNT_ID=A.ACCOUNT_ID AND H.STATE='A' AND H.EXPIRY<CURRENT DATE)`.
- SQL: `UPDATE SYNTH.BG_HOLD SET STATE='R' WHERE STATE='A' AND EXPIRY<CURRENT DATE`.
- Sucesor: `AM4C0010` (AM) — Cancelar compras vencidas.
- Sucesor: `BG4C0020` (BG) — Inactivación masiva.
- Sucesor: `BG4C0060` (BG) — Conciliar retenciones.

### BG4C0020 / BGJ0FU01 — Inactivación masiva
Inactiva cuentas sin actividad por 365 días y sin retenciones; mantiene fondos.
- Predecesores: bg_expire.
- SQL: `UPDATE SYNTH.BG_ACCOUNT SET STATE='D',UPDATE_DATE=CURRENT DATE WHERE STATE='A' AND HELD=0 AND UPDATE_DATE<=CURRENT DATE - 365 DAYS`.
- Sucesor: `BG4C0030` (BG) — Snapshot de cierre.

### BG4C0030 / BGJ0FU02 — Snapshot de cierre
Reconstruye snapshot de fecha actual para todas las cuentas. Reejecución idempotente.
- Predecesores: bg_dormancy.
- SQL: `DELETE FROM SYNTH.BG_SNAPSHOT WHERE SNAP_DATE=CURRENT DATE`.
- SQL: `INSERT INTO SYNTH.BG_SNAPSHOT SELECT CURRENT DATE,ACCOUNT_ID,BALANCE,HELD,STATE FROM SYNTH.BG_ACCOUNT`.
- Sucesor: `BA4C0010` (BA) — Balance diario.
- Sucesor: `BG4C0050` (BG) — Materializar extractos.
- Sucesor: `BY4C0010` (BY) — Conciliación transferencias.
- Sucesor: `BK4C0010` (BK) — Conciliación caja-cuenta.

### BG4C0040 / BGJ0FU03 — Conciliación operativa-contable
Compara saldo de cierre con contrapartida DEPOSITS acumulada; diferencia = saldo + suma contable.
- Predecesores: ba_eod.
- SQL: `DELETE FROM SYNTH.BG_RECON WHERE RUN_DATE=CURRENT DATE`.
- SQL: `INSERT INTO SYNTH.BG_RECON SELECT CURRENT DATE,A.ACCOUNT_ID,A.BALANCE+COALESCE((SELECT SUM(B.AMOUNT) FROM SYNTH.BA_ENTRY B WHERE B.ACCOUNT_ID=A.ACCOUNT_ID AND B.CURRENCY=A.CURRENCY AND B.LEDGER='DEPOSITS'),0) FROM SYNTH.BG_ACCOUNT A`.
- SQL: `SELECT COUNT(*) INTO :WS-COUNT FROM SYNTH.BG_RECON WHERE RUN_DATE=CURRENT DATE AND DIFFERENCE<>0`.

### BG4C0050 / BGJ0FU04 — Materializar extractos
Genera detalle persistente de movimientos para solicitudes pendientes y las completa; período completo hasta ejecución, no envío externo.
- Predecesores: bg_eod.
- SQL: `INSERT INTO SYNTH.BG_STMT_LINE SELECT S.REF_ID,M.REF_ID,M.ACCOUNT_ID,M.KIND,M.AMOUNT,M.EVENT_DATE FROM SYNTH.BG_STATEMENT S JOIN SYNTH.BG_MOVEMENT M ON S.ACCOUNT_ID=M.ACCOUNT_ID WHERE S.STATE='P'`.
- SQL: `UPDATE SYNTH.BG_STATEMENT SET STATE='C' WHERE STATE='P'`.

### BG4C0060 / BGJ0FU05 — Conciliar retenciones
Reporta discrepancias entre HELD y suma de retenciones activas.
- Predecesores: bg_expire.
- SQL: `SELECT COUNT(*) INTO :WS-COUNT FROM SYNTH.BG_ACCOUNT A WHERE A.HELD<>COALESCE((SELECT SUM(H.AMOUNT) FROM SYNTH.BG_HOLD H WHERE H.ACCOUNT_ID=A.ACCOUNT_ID AND H.STATE='A'),0)`.

## 8. Matriz de los once aplicativos
| Aplicativo | Relación funcional con BG |
|---|---|
| AC | Facultades y auditoría en frontera |
| AI | Titular y KYC; FK cliente |
| AL | Restricción y umbral AML |
| AM | Tarjetas, compras, retención/captura/liberación; guard de cierre; sincronización batch |
| AP | Desembolso, pago de cuotas; guard cierre; FK cuenta |
| AS | Producto, moneda, comisiones, límites; FK y control batch |
| BA | Partida doble y conciliación batch |
| BA(1) / B1 | Consulta BG para solicitud de exportación; copia de BA (relación indirecta histórica) |
| BY | Transferencias, saldo y extracto; conciliación |
| BG | Reutilización entre servicios y tablas del dominio |
| BK | Depósitos, retiros y conciliación de comprobantes |

## 9. Escenarios de referencia para extracción
Ver `tests/test_semantics.py`, `docs/reference/model.json`, `docs/reference/cases.csv` y `docs/reference/dependencies.csv`. El modelo declara reglas e interacciones y se usa en la simulación portable; validar los hallazgos de extracción contra archivos COBOL/SQL para no confundir metadatos con resultados de un extractor.

## 10. Límites de fidelidad
Sin copybooks originales, programa compilado, layouts reales, RACF, CSD instalado, parámetros de cliente o volumetría de origen. No constituye un mainframe ejecutable por sí solo. No se ha probado concurrencia nativa DB2; locks y rollback se diseñan como patrón, no certificación.


## 11. Trazabilidad física adicional
`docs/reference/bg_rule_evidence.csv` contiene condiciones IF y bloques SQL BG con número de línea de los miembros originales de este repositorio. `dependencies.csv` añade COPY (incluido ACNC001), mapa BMS, transacción CICS, JCL RUN y enlace binder. El gateway de BG (`BG1C0000`) usa `BGM140`, despacha las transacciones y llama a AC auditoría al terminar escrituras con referencia. Todos los servicios usan el contrato ACNC001 y los resultados ACNC002; las dependencias de compilación no equivalen a llamadas de negocio.
