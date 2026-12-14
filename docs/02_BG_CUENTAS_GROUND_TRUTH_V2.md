# BG — cuentas y módulos (ground truth sintético V2)

## Alcance

El catálogo de la reunión muestra BG(1) como aplicación madre de BL, BO, BP, BQ, BX, PQ y YY. En el repositorio están en carpetas separadas. Se adopta como frontera de alta el punto en que la cuenta queda activa y lista para débitos/créditos; otras fronteras se diseñan en laboratorio y deberán validarse con negocio. Los casos aquí son la **verdad de referencia del corpus**, no reglas oficiales de Altamira.

- BG físico: 1.997.130 LOC COBOL. Familia: 3.500.410 LOC.
- Los 29 servicios originales de BG y sus seis batch conservan su semántica de regresión. Sus detalles, reglas exactas, entradas, salidas y errores están en `02_BG_CUENTAS_GROUND_TRUTH.md` y `reference/bg_rule_evidence.csv` (anexo V1 renumerado).
- Las matrices numeradas 2000+ y harness 8000+ son variantes de volumen. No se contabilizan como casos de uso independientes.

## Módulos confirmados

| Módulo | Función |
|---|---|
| BL | Sistema de código de operación |
| BO | Impactación de OPS |
| BP | Lanzamiento de OPS |
| BQ | Bloqueos - avisos (chequeras) |
| BX | Tratamiento de incidencias (partidas pendientes) |
| PQ | Paquetes de productos |
| YY | Lista de tareas |

## Casos originales — catálogo exhaustivo del núcleo V1

| Servicio | Nombre | Programa | Validador | Persistencia | Frontera |
|---|---|---|---|---|---|
| bg_open | Alta de cuenta | BG2C0010 | BG7C0010 | BG2C1010 | BG01 |
| bg_read | Consultar cuenta y saldos | BG2C0020 | BG7C0020 | BG2C1020 | BG02 |
| bg_active | Validar cuenta operativa | BG2C0030 | BG7C0030 | BG2C1030 | BG03 |
| bg_owner | Validar titularidad | BG2C0040 | BG7C0040 | BG2C1040 | BG04 |
| bg_change | Modificar datos de cuenta | BG2C0050 | BG7C0050 | BG2C1050 | BG05 |
| bg_block | Bloquear cuenta | BG2C0060 | BG7C0060 | BG2C1060 | BG06 |
| bg_unblock | Desbloquear cuenta | BG2C0070 | BG7C0070 | BG2C1070 | BG07 |
| bg_dormant | Marcar cuenta inactiva | BG2C0080 | BG7C0080 | BG2C1080 | BG08 |
| bg_reactivate | Reactivar cuenta inactiva | BG2C0090 | BG7C0090 | BG2C1090 | BG09 |
| bg_lock | Bloquear fila para mantenimiento | BG2C0100 | BG7C0100 | BG2C1100 | BG10 |
| bg_close | Baja lógica de cuenta | BG2C0110 | BG7C0110 | BG2C1110 | BG11 |
| bg_addowner | Alta de cotitular | BG2C0120 | BG7C0120 | BG2C1120 | BG12 |
| bg_removeowner | Baja de cotitular | BG2C0130 | BG7C0130 | BG2C1130 | BG13 |
| bg_restoreowner | Reactivar cotitular | BG2C0140 | BG7C0140 | BG2C1140 | BG14 |
| bg_debit | Débito en cuenta | BG2C0150 | BG7C0150 | BG2C1150 | BG15 |
| bg_credit | Crédito en cuenta | BG2C0160 | BG7C0160 | BG2C1160 | BG16 |
| bg_transfer | Transferencia entre cuentas | BG2C0170 | BG7C0170 | BG4D0170 | BG17 |
| bg_hold | Constituir retención | BG2C0180 | BG7C0180 | BG2C1180 | BG18 |
| bg_release | Liberar retención | BG2C0190 | BG7C0190 | BG2C1190 | BG19 |
| bg_capture | Consumir retención | BG2C0200 | BG7C0200 | BG2C1200 | BG20 |
| bg_reverse | Reversar débito | BG2C0210 | BG7C0210 | BG2C1210 | BG21 |
| bg_movement | Consultar movimiento | BG2C0220 | BG7C0220 | BG2C1220 | BG22 |
| bg_holdread | Consultar retención | BG2C0230 | BG7C0230 | BG2C1230 | BG23 |
| bg_limit | Modificar sobregiro contractual | BG2C0240 | BG7C0240 | BG2C1240 | BG24 |
| bg_fee | Cobrar comisión parametrizada | BG2C0250 | BG7C0250 | BG4D0250 | BG25 |
| bg_statement | Solicitar estado de cuenta | BG2C0260 | BG7C0260 | BG2C1260 | BG26 |
| bg_statementread | Consultar estado de solicitud | BG2C0270 | BG7C0270 | BG2C1270 | BG27 |
| bg_snapshot | Consultar saldo histórico | BG2C0280 | BG7C0280 | BG2C1280 | BG28 |
| bg_recon | Consultar diferencia de conciliación | BG2C0290 | BG7C0290 | BG2C1290 | BG29 |

> Para la descripción completa y reglas por punto, consultar anexo V1. No se ha eliminado ningún caso original.

## Nuevos casos V2 y trazabilidad

### BG-V2-01 — Alta ampliada hasta activa
- **Disparador / entrada:** BG1C0510.
- **Dependencias:** BG2C0510 → TC2C0010 (0563/0219) → QGDTCCT → BG2C0010 → BGDTGRC → PQ2C0010 opcional → YY2C0010 alta/cierre.
- **Comportamiento / salida esperada:** Cuenta A y datos auxiliares; tarea cerrada; paquete opcional. Falla: rollback y registro AR separado..

### BG-V2-02 — Conversión legacy
- **Disparador / entrada:** BG1C0430.
- **Dependencias:** CICS READ BGCVMAP (VSAM) → BG2C0430 opcional como consulta separada.
- **Comportamiento / salida esperada:** Sólo mapeos activos; not found/rechazo; no altera saldos..

### BG-V2-03 — Lanzamiento e impactación online
- **Disparador / entrada:** BP1C0010.
- **Dependencias:** BP2C0010 → BL2C0010 → BQ2C0010 → BO2C0010 (dinámico) → BG2C0150/0160/0170 → BA.
- **Comportamiento / salida esperada:** Referencia única, validación de código/importe, bloqueos; UOW única. Ante error rollback; BX incidencia aparte..

### BG-V2-04 — Programar/cancelar traspaso
- **Disparador / entrada:** BG2C0630.
- **Dependencias:** BGDTVTP → BGJE0020.
- **Comportamiento / salida esperada:** Alta pendiente P con origen/destino distintos e importe positivo; cancelación sólo P..

### BG-V2-05 — Cadena batch de traspasos
- **Disparador / entrada:** BGJE0020.
- **Dependencias:** BG4CTR10 cursor → DD S1DQRAP0 → BPJE0020/BP3C0010 → BP4C0010 → BOJE0020/BO4C0010 → BG615A3 → BSJE0010.
- **Comportamiento / salida esperada:** Genera OPS vencidas; valida FB128; carga P; impacta saldos, movimientos y 4 patas contables; C y commit. Si falla, rollback y RC12; pendiente conservado..

### BG-V2-06 — Bloqueos y chequeras
- **Disparador / entrada:** BQ2C0020/BQ2C0030.
- **Dependencias:** BQ_NOTICE / BQ_CHEQUE → BQ2C0010 → BP2C0010.
- **Comportamiento / salida esperada:** Alta/levantamiento, emisión/anulación; bloqueos activos no vencidos impiden lanzamiento..

### BG-V2-07 — Incidencias
- **Disparador / entrada:** BX2C0010.
- **Dependencias:** BP1C0010 → BX_INCIDENT.
- **Comportamiento / salida esperada:** Registro idempotente por referencia y cierre manual. No reintenta débito automáticamente..

### BG-V2-08 — Paquetes de productos
- **Disparador / entrada:** PQ2C0010.
- **Dependencias:** PQ_PACKAGE → PQ_MEMBER → BG2C0510.
- **Comportamiento / salida esperada:** Elegibilidad producto/paquete activo y alta/baja de membresía..

### BG-V2-09 — Lista de tareas
- **Disparador / entrada:** YY2C0010.
- **Dependencias:** BG2C0510 → YY_TASK.
- **Comportamiento / salida esperada:** Alta, reasignación, cierre por propietario; cierre automático de alta ampliada..

### BG-V2-10 — Títulos: liquidación
- **Disparador / entrada:** BE2C0010.
- **Dependencias:** BE_POSITION → BG2C0150 → BA.
- **Comportamiento / salida esperada:** Débito para liquidación sintética; consultar posición BE2C0020. Invocador es responsable UOW..

### BG-V2-11 — Banca telefónica
- **Disparador / entrada:** BT1C0010/BT1C0020.
- **Dependencias:** BG2C0020 / BP1C0010.
- **Comportamiento / salida esperada:** Consulta de disponible y lanzamiento de orden..

### BG-V2-12 — Basilea: exposición
- **Disparador / entrada:** BSJE0010.
- **Dependencias:** BS4C0010 → BG_ACCOUNT → BS_EXPOSURE.
- **Comportamiento / salida esperada:** Exposición simplificada sobre saldo negativo, ponderación ficticia; no cálculo regulatorio real..

### BG-V2-13 — Consultas especializadas
- **Disparador / entrada:** BG2C0430...0620.
- **Dependencias:** BG_ACCOUNT / BG_MOVEMENT / BG_OWNER / BGDTGRC / AS_PRODUCT / BQ_NOTICE / BX_INCIDENT / PQ_MEMBER / YY_TASK.
- **Comportamiento / salida esperada:** Consulta de saldo, estados, fecha, titular, actividad, comisiones y conteos sin modificar datos..

## Alta ampliada, paso a paso

1. La frontera `BG1C0510` recibe el contrato CX (`ACNC001`), llama a BG2C0510 y es propietaria de UOW.
2. `BG2C0510` transforma campos CX a OP (`ARNC0200`) para consultar TC: 0563/código transaccional y 0219/producto. Los códigos son observados; sus significados son inventados para el lab. Ausente, inactivo, vencido o valor distinto produce rechazo.
3. QGDTCCT aporta segmento activo. Luego BG2C0010 aplica las reglas existentes de facultad AC, identidad/KYC AI, AL y producto AS; persiste cuenta activa y titular. Datos auxiliares en BGDTGRC.
4. Si CX-KIND=P, PQ valida y registra membresía PK0001. YY crea tarea con la referencia y luego la cierra para el mismo propietario. El cliente queda con cuenta activa y registro auxiliar. No se presume emisión de tarjeta ni apertura en un sistema productivo externo.
5. Fallo en cualquier etapa: la frontera revierte la UOW. AR2C0999 registra referencia, programa y código en una UOW separada; si falla el log, se revierte también. No se almacena OTP ni datos reales.

## OPS online y batch

- Online: BP1C0010 controla UOW; BP2C0010 valida BL/BQ, inserta P, resuelve destino BO2C0010 mediante WS-PGM y marca C; BO mapea a contrato CX y delega D/C/T en BG, que contabiliza en BA. Ante error se conserva el motivo en BX después de rollback. No se reintenta automáticamente.
- Batch: BG2C0630 registra traspaso futuro P. BGJE0020 descarga snapshot de BGDTVTP y ejecuta BG4CTR10 con cursor; este cursor consulta DB2 directamente (no consume el unload). Fichero OPS FB128 por DD S1DQRAP0. BPJE0020 valida formato, emite errores y carga BP_OPERATION P. BOJE0020 ejecuta BO4C0010: reclama fila P→R, valida estados/moneda/disponible y bloqueo de origen, actualiza dos cuentas, inserta dos movimientos y cuatro patas BA, marca BP y BGDTVTP C y confirma. Una anomalía revierte todo ese traspaso y deja P. RC12 detiene cadena. No reproduce todas las validaciones online (p. ej. facultad/KYC en la ruta batch simplificada); es un escenario delimitado, no certificación de equivalencia de ambos caminos.
- BG615A3 materializa cierre/conciliación; BSJE0010 calcula exposición sintética. La cadena de scheduler y las dependencias de datos son fuentes distintas. V2 usa un fixture histórico intencionalmente obsoleto.

## Interacciones interaplicativas detectadas (núcleo, sin matrices)

Las relaciones siguientes se derivan de CALL, CICS LINK, destinos dinámicos literales y SQL a tablas externas. Para casos concretos, el CSV conserva ruta y número de línea. Los conteos son ocurrencias, no dependencias únicas.

| Origen | Destino | Tipo | Ocurrencias | Ejemplos |
|---|---|---|---:|---|
| AM | BG | CICS_LINK | 5 | AM2C0020 → BG2C0030, AM2C0020 → BG2C0040, AM2C0050 → BG2C0180 |
| AM | BG | DB2_TABLE | 1 | AM4C0010 → BG_HOLD |
| AP | BG | CICS_LINK | 4 | AP2C0020 → BG2C0030, AP2C0020 → BG2C0040, AP2C0020 → BG2C0160 |
| AS | BG | DB2_TABLE | 1 | AS4C0020 → BG_ACCOUNT |
| BA(1) | BG | CICS_LINK | 1 | B12C0020 → BG2C0020 |
| BE | BG | CICS_LINK | 1 | BE2C0010 → BG2C0150 |
| BG | AC | CICS_LINK | 30 | BG1C0000 → AC2C0040, BG2C0010 → AC2C0010, BG2C0020 → AC2C0010 |
| BG | AI | CICS_LINK | 10 | BG2C0010 → AI2C0010, BG2C0050 → AI2C0010, BG2C0070 → AI2C0010 |
| BG | AL | CICS_LINK | 9 | BG2C0010 → AL2C0010, BG2C0070 → AL2C0010, BG2C0090 → AL2C0010 |
| BG | AM | CICS_LINK | 1 | BG2C0110 → AM2C0010 |
| BG | AM | DB2_TABLE | 1 | BG2C1110 → AM_CARD |
| BG | AP | CICS_LINK | 1 | BG2C0110 → AP2C0010 |
| BG | AP | DB2_TABLE | 1 | BG2C1110 → AP_LOAN |
| BG | AR | CICS_LINK | 1 | BG1C0510 → AR2C0999 |
| BG | AS | CICS_LINK | 6 | BG2C0010 → AS2C0010, BG2C0150 → AS2C0010, BG2C0160 → AS2C0010 |
| BG | AS | DB2_TABLE | 2 | BG2C0560 → AS_PRODUCT, BG2C1240 → AS_PRODUCT |
| BG | BA | CICS_LINK | 4 | BG2C0150 → BA2C0010, BG2C0160 → BA2C0010, BG2C0200 → BA2C0010 |
| BG | BA | DB2_TABLE | 1 | BG4C0040 → BA_ENTRY |
| BG | BQ | DB2_TABLE | 1 | BG2C0570 → BQ_NOTICE |
| BG | BX | DB2_TABLE | 1 | BG2C0580 → BX_INCIDENT |
| BG | PQ | CICS_LINK | 1 | BG2C0510 → PQ2C0010 |
| BG | PQ | DB2_TABLE | 1 | BG2C0610 → PQ_MEMBER |
| BG | QG | DB2_TABLE | 1 | BG2C0510 → QGDTCCT |
| BG | TC | CICS_LINK | 2 | BG2C0510 → TC2C0010 |
| BG | YY | CICS_LINK | 2 | BG2C0510 → YY2C0010 |
| BG | YY | DB2_TABLE | 1 | BG2C0620 → YY_TASK |
| BK | BG | CICS_LINK | 2 | BK2C0020 → BG2C0160, BK2C0030 → BG2C0150 |
| BK | BG | DB2_TABLE | 1 | BK4C0010 → BG_MOVEMENT |
| BO | BA | DB2_TABLE | 1 | BO4C0010 → BA_ENTRY |
| BO | BG | CICS_LINK | 3 | BO2C0010 → BG2C0150, BO2C0010 → BG2C0160, BO2C0010 → BG2C0170 |
| BO | BG | DB2_TABLE | 4 | BO4C0010 → BGDTVTP, BO4C0010 → BG_ACCOUNT, BO4C0010 → BG_MOVEMENT |
| BO | BP | DB2_TABLE | 3 | BO4C0010 → BP_OPERATION |
| BO | BQ | DB2_TABLE | 1 | BO4C0010 → BQ_NOTICE |
| BP | BL | CICS_LINK | 1 | BP2C0010 → BL2C0010 |
| BP | BO | DYNAMIC_LITERAL | 1 | BP2C0010 → BO2C0010 |
| BP | BQ | CICS_LINK | 1 | BP2C0010 → BQ2C0010 |
| BP | BX | CICS_LINK | 1 | BP1C0010 → BX2C0010 |
| BS | BG | DB2_TABLE | 1 | BS4C0010 → BG_ACCOUNT |
| BT(1) | BG | CICS_LINK | 1 | BT1C0010 → BG2C0020 |
| BT(1) | BP | CICS_LINK | 1 | BT1C0020 → BP1C0010 |
| BY | BG | CICS_LINK | 3 | BY2C0010 → BG2C0170, BY2C0040 → BG2C0020, BY2C0050 → BG2C0260 |
| BY | BG | DB2_TABLE | 2 | BY4C0010 → BG_MOVEMENT |

## Niveles de dependencia para FIERN

- Transacción / programa: IDs EIBTRNID y dispatcher BMS del núcleo V1, entrada COMMAREA en nuevos ejemplos, CALL, LINK y resolución dinámica por MOVE a WS-PGM. No se asume que todos los destinos estén resueltos estáticamente en producción.
- Contrato: ACNC001 (CX), ARNC0200 (OP), ARNC0100 (VP, sólo carga), BGNCOP01 (fichero OPS FB128), BGNCCONV (VSAM 37). `COPY` y `INCLUDE` se resuelven por miembro; no por nombre de aplicación madre.
- SQL: GT/TC split (QGGTCCT/QGTCCCT y BGGTGRC/BGTCGRC) y DCL combinados del núcleo V1; tabla/columna, SQLCODE, SQLERRD, cursor, fecha, commit y rollback. La parametría externa de TC/AS/PQ se conoce sólo para las filas del fixture.
- JCL: PGM/RUN, DD, DSN, DISP, símbolos de fecha y orden, RC y condiciones. Los nombres observados se reproducen como variantes de laboratorio, no como contenido exacto. La relación temporal de cadena no se prueba únicamente con JCL.
- VSAM: mapeo legacy→Altamira, CICS FILE BGCVMAP; los archivos reales no se conocen.
- Directo y transitivo: `reference/v2_core_edges.csv`, `reference/bg_transitive_program_dependencies.csv`, `reference/bg_v2_rule_evidence.csv`, `reference/bg_v2_cases.csv`. La clausura se limita a llamadas del núcleo; las relaciones SQL/JCL/contratos se conservan como aristas separadas. Las matrices se documentan en el manifiesto de volumen; su clausura no sustituye la de negocio.

## Pruebas y limitaciones

43 regresiones del núcleo y 10 pruebas V2 seleccionadas de SQL SQLite (parametría, QG, PQ y batch con rollback). No se ejecutaron CICS, COBOL compilado, z/OS, Jobtrack ni Control-M. Las reglas extraídas de sentencias y las de orquestación necesitan validación nativa. La cobertura del corpus no representa todas las funcionalidades reales del banco; la transcripción no contiene ese inventario. Los ejemplos no deben instalarse como core bancario productivo.
