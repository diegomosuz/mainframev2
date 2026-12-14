> **Anexo de regresión V1 migrado a V2.** Los nombres técnicos fueron renumerados; las cifras y denominaciones históricas no representan el corpus V2. Ver los documentos V2 en la raíz de docs.

# Repositorio sintético Altamira — inventario y dominio

## 1. Alcance y procedencia
El documento de entrada consta de cuatro páginas con capturas de un árbol Git. Pág. 1: 00_catalog y AC, AI, AL, AM, AP, AS, BA(1), BA, BY, BG, BK. Págs. 2–4: AC/src/cics_artifacts/bms_mapsets, cobol_artifacts/{copybooks,programs}, db2_artifacts/dclgen_structures y jcl; nombres de ejemplo ACM140.bms, AC2C0010.cbl, ACNC001.cpy, ACNC002.cpy, ACNC0100.cpy, ACNC0110.cpy, ACNC0111.cpy, ACNC0112.cpy, ACNC011B.cpy, ACDTAPE.txt, ACGTAPE.txt, ACJ0FU00.jcl y ACJEFU99.jcl. Se conservan esos directorios y nombres. No se observan los contenidos ni inventario total. BG = Cuentas es la única equivalencia funcional confirmada por el solicitante. Las demás son decisiones de modelado, NO denominaciones oficiales verificadas de Altamira. BA(1) se conserva como carpeta diferenciada y B1 como prefijo de miembros para evitar colisiones.

El código es original, ficticio y orientado a análisis de reglas y dependencias; no reproduce activos propietarios ni datos reales. No hay compilación certificada Enterprise COBOL/CICS/DB2 ni equivalencia funcional con un banco específico. La volumetría es de laboratorio, no una estimación de un core productivo completo.

## 2. Inventario de aplicativos
| Carpeta | Significado sintético | Servicios | Batch | CBL | CPY | BMS | TXT | SQL | JCL | Total |
|---|---|---:|---:|---:|---:|---:|---:|---:|---:|---:|
| AC | Administración corporativa y control de acceso | 5 | 2 | 18 | 13 | 1 | 3 | 2 | 3 | 40 |
| AI | Administración de identidades y clientes | 6 | 2 | 21 | 7 | 1 | 2 | 1 | 3 | 35 |
| AL | Alertas, listas y prevención de ilícitos | 5 | 2 | 18 | 6 | 1 | 3 | 2 | 3 | 33 |
| AM | Administración de medios de pago | 7 | 2 | 24 | 8 | 1 | 3 | 2 | 3 | 41 |
| AP | Administración de préstamos | 5 | 2 | 18 | 6 | 1 | 3 | 2 | 3 | 33 |
| AS | Administración de servicios y productos | 5 | 2 | 18 | 6 | 1 | 2 | 1 | 3 | 31 |
| BA(1) | Archivo contable histórico (variante sintética) | 5 | 3 | 19 | 6 | 1 | 3 | 3 | 4 | 36 |
| BA | Contabilidad bancaria | 5 | 2 | 18 | 6 | 1 | 3 | 2 | 3 | 33 |
| BY | Business Transfers (servicios de transferencia y canal digital sintéticos) | 5 | 2 | 16 | 6 | 1 | 2 | 1 | 3 | 29 |
| BG | Cuentas | 29 | 6 | 92 | 30 | 1 | 10 | 9 | 7 | 149 |
| BK | Caja y tesorería | 6 | 2 | 21 | 7 | 1 | 3 | 2 | 3 | 37 |

## 3. Convenciones y límites
- `xx1C0000`: frontera CICS/3270 y UOW; `xx2Cnnnn`: servicio LINK; `xx3Rnnnn`: validación CALL; `xx4Dnnnn`: acceso Db2 CALL; `xx5Bnnnn`: batch Db2; `xxNCnnnn`: preformato con código de operación.
- COBOL formato fijo, columnas 7–72; COMMAREA V01 de 181 bytes con importes COMP-3. No se deben tratar los bytes como JSON en CICS.
- Todas las operaciones terminales verifican facultades; las llamadas internas propagan código de origen. Autenticación del usuario CICS mediante ASSIGN USERID en gateway; una interfaz directa debe confiar solo en llamadores autorizados. No se simula RACF real.
- CICS realiza syncpoint o rollback al final; CALL y LINK internos no hacen commit. El batch realiza SQL COMMIT/ROLLBACK y debe correr en ventana exclusiva cuando modifica datos de BG.
- Dinero DECIMAL(15,2); no hay conversión FX, interés devengado, nómina, garantías, SWIFT, compensación externa, impuestos, IBAN ni regulación específica. No se implementan canales reales, autorización de cliente final ni conectividad externa.
- DB2 SQL, JCL y BMS son fuentes para una región de laboratorio; parámetros de instalaciones, paquetes y build requieren adaptación. Los programas de consulta operan sobre un registro o agregados, no paginación.
- `00_catalog` contiene tres XLSX generados a partir de contratos. `deployment` contiene DDL/seed; `docs/reference` tiene grafo, inventario y modelo; `tests` incluye pruebas semánticas portables (no emulación de z/OS).

## 4. Funciones por aplicativo

### AC — Administración corporativa y control de acceso
- `AC2C0010` (interno): **Validar facultad** — Autoriza por usuario, operación y sucursal.
- `AC2C0020` (AC02): **Otorgar facultad** — Habilita facultad para usuario objetivo en RELATED (8 caracteres) y operación objetivo en PRODUCT (4 caracteres).
- `AC2C0030` (AC03): **Revocar facultad** — Inhabilita una facultad existente.
- `AC2C0040` (interno): **Registrar auditoría funcional** — Registra referencia, operación, usuario y cuenta dentro de la unidad de trabajo.
- `AC2C0050` (AC05): **Consultar auditoría** — Consulta cuenta y fecha para referencia y operación objetivo en PRODUCT.
- `ACJ0FU00` / `AC4C0010` (batch): **Control diario de auditoría** — Cuenta eventos auditados del día.
- `ACJ0FU01` / `AC4C0020` (batch): **Control de facultades** — Cuenta facultades activas.

### AI — Administración de identidades y clientes
- `AI2C0010` (interno): **Validar cliente/KYC** — Cliente activo y KYC vigente inclusive el día actual.
- `AI2C0020` (AI02): **Alta de cliente** — Crea identificador de cliente activo y vigencia KYC.
- `AI2C0030` (AI03): **Renovar KYC** — Actualiza fecha solo para cliente activo; no se admite vencimiento anterior a hoy.
- `AI2C0040` (AI04): **Suspender cliente** — Inhabilita el cliente y, por dependencia de BG, bloquea futuras operaciones de débito/apertura.
- `AI2C0050` (AI05): **Consultar cliente** — Recupera estado, KYC y sucursal.
- `AI2C0060` (AI06): **Reactivar cliente** — Rehabilita cliente suspendido con KYC vigente.
- `AIJ0FU00` / `AI4C0010` (batch): **Monitoreo KYC** — Reporta clientes activos cuyo KYC ha vencido.
- `AIJ0FU01` / `AI4C0020` (batch): **Censo de clientes** — Cuenta clientes activos.

### AL — Alertas, listas y prevención de ilícitos
- `AL2C0010` (interno): **Evaluar restricción** — Rechaza cliente restringido o importe superior a 1000000.00; umbral ficticio no regulatorio.
- `AL2C0020` (AL02): **Alta de restricción** — Registra una restricción inicial.
- `AL2C0030` (AL03): **Levantar restricción** — Desactiva una restricción activa.
- `AL2C0040` (AL04): **Reactivar restricción** — Reactiva una restricción desactivada.
- `AL2C0050` (AL05): **Registrar evento** — Persiste un evento de monitoreo con importe positivo.
- `ALJ0FU00` / `AL4C0010` (batch): **Monitoreo diario** — Cuenta eventos de monitoreo del día y totaliza importes.
- `ALJ0FU01` / `AL4C0020` (batch): **Control de listas** — Cuenta clientes restringidos.

### AM — Administración de medios de pago
- `AM2C0010` (interno): **Verificar tarjetas pendientes** — Impide cierre de cuenta si existe tarjeta activa o bloqueada.
- `AM2C0020` (AM02): **Emitir tarjeta** — Verifica cuenta activa y titular, crea tarjeta con límite.
- `AM2C0030` (AM03): **Bloquear tarjeta** — Cambia tarjeta activa a bloqueada.
- `AM2C0040` (AM04): **Cancelar tarjeta** — Cancela tarjeta activa o bloqueada si no tiene compras pendientes.
- `AM2C0050` (AM05): **Autorizar compra** — Verifica tarjeta, importe y cuenta; crea retención BG y compra pendiente.
- `AM2C0060` (AM06): **Capturar compra** — Consume retención y registra compra completada.
- `AM2C0070` (AM07): **Anular autorización** — Libera la retención y cancela la compra pendiente.
- `AMJ0FU00` / `AM4C0010` (batch): **Cancelar compras vencidas** — Sincroniza compras pendientes cuyo hold fue liberado por BG. No consume ni contabiliza.
- `AMJ0FU01` / `AM4C0020` (batch): **Control de autorizaciones pendientes** — Cuenta compras pendientes y exposición.

### AP — Administración de préstamos
- `AP2C0010` (interno): **Verificar préstamos vigentes** — Impide cierre de cuenta con crédito no cancelado.
- `AP2C0020` (AP02): **Desembolsar préstamo** — Crea préstamo y acredita cuenta; ambos en la misma unidad de trabajo.
- `AP2C0030` (AP03): **Pagar cuota** — Debita cuenta, disminuye capital y registra pago; no admite sobrepago.
- `AP2C0040` (AP04): **Consultar préstamo** — Recupera cuenta, moneda, capital pendiente y estado.
- `AP2C0050` (AP05): **Consultar pago** — Recupera préstamo, importe y fecha.
- `APJ0FU00` / `AP4C0010` (batch): **Cartera vigente** — Cuenta préstamos vigentes y suma capital pendiente.
- `APJ0FU01` / `AP4C0020` (batch): **Conciliar capital** — Reporta diferencias entre principal, pagos y saldo de préstamos.

### AS — Administración de servicios y productos
- `AS2C0010` (interno): **Validar producto** — Devuelve límite de sobregiro, máximo por operación y comisión (HELD).
- `AS2C0020` (AS02): **Alta producto** — Crea producto con máximo por operación, sobregiro y comisión.
- `AS2C0030` (AS03): **Modificar parámetros** — Actualiza máximo, sobregiro y comisión de producto activo; no modifica contratos existentes.
- `AS2C0040` (AS04): **Desactivar producto** — Impide nuevas operaciones dependientes de validación de producto.
- `AS2C0050` (AS05): **Reactivar producto** — Reactiva producto inactivo.
- `ASJ0FU00` / `AS4C0010` (batch): **Control de catálogo** — Cuenta productos activos.
- `ASJ0FU01` / `AS4C0020` (batch): **Exposición a sobregiro** — Totaliza sobregiro contractual de cuentas activas, no límite de catálogo.

### BA(1) — Archivo contable histórico (variante sintética)
- `B12C0010` (B101): **Consultar archivo contable** — Totaliza histórico por referencia y cuenta.
- `B12C0020` (B102): **Solicitar exportación** — Valida cuenta existente BG y crea solicitud de extracción histórica.
- `B12C0030` (B103): **Consultar exportación** — Devuelve estado y fecha de solicitud.
- `B12C0040` (B104): **Cancelar exportación** — Cancela solicitud pendiente.
- `B12C0050` (B105): **Contar partidas históricas** — Cuenta partidas históricas para cuenta y fecha.
- `B1J0FU00` / `B14C0010` (batch): **Copiar histórico contable** — Replica partidas con antigüedad superior a 90 días sin purgar BA; evita duplicados.
- `B1J0FU01` / `B14C0020` (batch): **Materializar exportación histórica** — Genera detalle persistente de partidas históricas para solicitudes pendientes y las completa; la entrega por canal externo queda fuera de alcance.
- `B1J0FU02` / `B14C0030` (batch): **Control de histórico** — Reporta número de partidas y neto histórico. La entrega por canal externo queda fuera de alcance.

### BA — Contabilidad bancaria
- `BA2C0010` (interno): **Contabilizar movimiento** — Genera dos partidas de signo opuesto por referencia, cuenta y naturaleza; no hace commit.
- `BA2C0020` (BA02): **Verificar asiento** — Verifica exactamente dos partidas y neto cero.
- `BA2C0030` (BA03): **Consultar saldo contable** — Totaliza partidas por cuenta y moneda.
- `BA2C0040` (BA04): **Consultar balance de comprobación** — Recupera descuadre de la fecha solicitada.
- `BA2C0050` (BA05): **Contar partidas** — Devuelve cantidad de líneas contables de una referencia en AVAILABLE.
- `BAJ0FU00` / `BA4C0010` (batch): **Balance diario** — Calcula neto diario por moneda, debe ser cero; conserva resultado para auditoría.
- `BAJ0FU01` / `BA4C0020` (batch): **Control de asientos** — Cuenta referencias con número de partidas incorrecto o neto distinto de cero.

### BY — Business Transfers (servicios de transferencia y canal digital sintéticos)
- `BY2C0010` (BY01): **Transferir por banca electrónica** — Registra transferencia, invoca BG para débito y crédito en misma UOW.
- `BY2C0020` (interno): **Confirmar transferencia** — Transición interna P a C después de BG.
- `BY2C0030` (BY03): **Consultar transferencia** — Recupera origen, destino, moneda, importe y estado.
- `BY2C0040` (BY04): **Consultar saldo digital** — Consulta saldo BG y devuelve disponible y estado.
- `BY2C0050` (BY05): **Solicitar estado de cuenta digital** — Delega registro de solicitud a BG.
- `BYJ0FU00` / `BY4C0010` (batch): **Conciliación transferencias** — Cuenta transferencias completadas sin sus dos movimientos BG correspondientes.
- `BYJ0FU01` / `BY4C0020` (batch): **Control de transferencias pendientes** — Cuenta transferencias en estado P; no reintenta débitos automáticamente.

### BG — Cuentas
- `BG2C0010` (BG01): **Alta de cuenta** — Crea cuenta activa con saldo y retenciones cero, límite de sobregiro del producto y titular principal.
- `BG2C0020` (BG02): **Consultar cuenta y saldos** — Devuelve titular, producto, moneda, estado, saldo contable, retenciones, sobregiro y disponible.
- `BG2C0030` (interno): **Validar cuenta operativa** — Exige estado A y moneda coincidente cuando viene informada.
- `BG2C0040` (interno): **Validar titularidad** — Comprueba titular principal o cotitular activo y cuenta no cancelada.
- `BG2C0050` (BG05): **Modificar datos de cuenta** — Modifica sucursal de cuenta activa; moneda, titular principal y producto no se modifican por este servicio.
- `BG2C0060` (BG06): **Bloquear cuenta** — Transición activa a bloqueada; preserva saldo y retenciones.
- `BG2C0070` (BG07): **Desbloquear cuenta** — Transición B a A tras validar cliente y listas; no levanta cierre ni inactividad.
- `BG2C0080` (BG08): **Marcar cuenta inactiva** — Transición A a D si no hubo actualización durante 365 días y no tiene retenciones.
- `BG2C0090` (BG09): **Reactivar cuenta inactiva** — Transición D a A previa validación KYC y AML.
- `BG2C0100` (interno): **Bloquear fila para mantenimiento** — Retiene lock de actualización de cuenta elegible hasta syncpoint.
- `BG2C0110` (BG11): **Baja lógica de cuenta** — Cancela cuenta A/B/D si saldo contable y retenciones son cero, no hay tarjetas ni préstamos vigentes. Conserva histórico.
- `BG2C0120` (BG12): **Alta de cotitular** — Vincula cliente activo a cuenta operativa.
- `BG2C0130` (BG13): **Baja de cotitular** — Inhabilita vínculo de cotitular; nunca elimina titular principal.
- `BG2C0140` (BG14): **Reactivar cotitular** — Reactiva un vínculo previamente inhabilitado previa validación de cliente.
- `BG2C0150` (BG15): **Débito en cuenta** — Debita importe positivo solo en cuenta activa y misma moneda, con fondos disponibles incluyendo sobregiro; registra movimiento y contabilidad.
- `BG2C0160` (BG16): **Crédito en cuenta** — Acredita importe positivo en cuenta activa y moneda coincidente; exige KYC y validación de producto y AML; genera partidas.
- `BG2C0170` (BG17): **Transferencia entre cuentas** — Debita origen y acredita destino, misma moneda y referencia. Un fallo revierte ambas piernas.
- `BG2C0180` (BG18): **Constituir retención** — Reserva fondos sin alterar saldo contable, con vencimiento no anterior a la fecha actual.
- `BG2C0190` (BG19): **Liberar retención** — Libera íntegramente retención activa, incluso cuenta bloqueada, sin asiento contable.
- `BG2C0200` (BG20): **Consumir retención** — Consume retención activa no vencida, reduce saldo y retenido en el mismo importe, contabiliza débito sin volver a exigir fondos libres.
- `BG2C0210` (BG21): **Reversar débito** — Reversa íntegramente débito original de cuenta; recupera importe original; prohíbe duplicidad de reverso. Crédito compensatorio, sin borrar movimiento.
- `BG2C0220` (BG22): **Consultar movimiento** — Recupera importe, moneda, fecha y referencia relacionada por cuenta/referencia/naturaleza.
- `BG2C0230` (BG23): **Consultar retención** — Devuelve importe, estado y vencimiento.
- `BG2C0240` (BG24): **Modificar sobregiro contractual** — Cambia límite sin romper disponibilidad actual y sin superar máximo de sobregiro del producto.
- `BG2C0250` (BG25): **Cobrar comisión parametrizada** — Obtiene comisión de producto y debita el valor recuperado; no admite comisión cero.
- `BG2C0260` (BG26): **Solicitar estado de cuenta** — Registra solicitud persistente de extracto para cuenta existente, inclusive cerrada.
- `BG2C0270` (BG27): **Consultar estado de solicitud** — Devuelve cuenta, fecha de solicitud y estado.
- `BG2C0280` (BG28): **Consultar saldo histórico** — Consulta saldo contable, retenido y estado al cierre de fecha.
- `BG2C0290` (BG29): **Consultar diferencia de conciliación** — Consulta diferencia entre saldo operativo y contabilidad para fecha.
- `BGJ0FU00` / `BG4C0010` (batch): **Vencimiento de retenciones** — Libera retenciones anteriores al día hábil actual; actualiza suma retenida y estado en una sola transacción. Ventana batch exclusiva.
- `BGJ0FU01` / `BG4C0020` (batch): **Inactivación masiva** — Inactiva cuentas sin actividad por 365 días y sin retenciones; mantiene fondos.
- `BGJ0FU02` / `BG4C0030` (batch): **Snapshot de cierre** — Reconstruye snapshot de fecha actual para todas las cuentas. Reejecución idempotente.
- `BGJ0FU03` / `BG4C0040` (batch): **Conciliación operativa-contable** — Compara saldo de cierre con contrapartida DEPOSITS acumulada; diferencia = saldo + suma contable.
- `BGJ0FU04` / `BG4C0050` (batch): **Materializar extractos** — Genera detalle persistente de movimientos para solicitudes pendientes y las completa; período completo hasta ejecución, no envío externo.
- `BGJ0FU05` / `BG4C0060` (batch): **Conciliar retenciones** — Reporta discrepancias entre HELD y suma de retenciones activas.

### BK — Caja y tesorería
- `BK2C0010` (BK01): **Abrir caja** — Crea caja por sucursal y moneda con efectivo inicial.
- `BK2C0020` (BK02): **Depósito en efectivo** — Aumenta efectivo de caja, acredita cuenta y registra comprobante.
- `BK2C0030` (BK03): **Retiro en efectivo** — Reduce caja si hay efectivo y debita cuenta; todo o nada.
- `BK2C0040` (BK04): **Consultar caja** — Devuelve efectivo y estado de caja.
- `BK2C0050` (BK05): **Cerrar caja** — Cierra caja si importe de arqueo coincide con saldo registrado.
- `BK2C0060` (BK06): **Reabrir caja** — Reabre caja cerrada tras verificar arqueo.
- `BKJ0FU00` / `BK4C0010` (batch): **Conciliación caja-cuenta** — Cuenta comprobantes de caja sin movimiento correlacionado BG.
- `BKJ0FU01` / `BK4C0020` (batch): **Control de cajas abiertas** — Cuenta cajas abiertas para control al fin de día.

## 5. Dependencias entre aplicativos
Consultar `docs/reference/dependencies.csv` para aristas de CALL, LINK, SQL, FK y batch. No confundir arista estructural con ejecución de todas las rutas en cada transacción. Las operaciones de dinero son atómicas en el diseño; los códigos de rechazo se propagan al propietario de la UOW.

Referencias técnicas IBM para CICS UOW y COMMAREA: https://www.ibm.com/docs/en/cics-ts/6.x?topic=applications-commit-processing ; https://www.ibm.com/docs/es/cics-ts/5.5.0?topic=programs-commarea . No se utilizaron fuentes de código Altamira externas.
