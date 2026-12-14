# Altamira sintético V2 — inventario y arquitectura

**Snapshot de laboratorio: 2026-12-14.** Corpus para extracción estática, descubrimiento de funcionalidades, BRD y benchmarks de indexación. No es el producto Altamira ni un clon del banco. La volumetría física se materializa dentro del ZIP, no mediante archivos vacíos ni instrucciones para crearla luego.

## Dos capas del corpus

1. Núcleo funcional: 83 servicios heredados, 27 batch de regresión y ampliaciones V2 (módulos de BG, TC, AR, QG, títulos, riesgo, teléfono). Los IDs V1 no estándar se migraron. Las pruebas SQLite no ejecutan COBOL nativo.
2. Carga: matrices de reglas parametrizadas ejecutables, generadas en familias de seis clases COBOL. Comparten patrones, umbrales y contratos, pero cambian constantes, destinos y segmentos. Incluyen llamadas dinámicas, COPY local y compartido, SQL y dependencias cruzadas. Las matrices no representan decenas de miles de funcionalidades bancarias independientes. Los harnesses batch y sus JCL son parte de la carga, no del ground truth funcional. Valores paramétricos sólo sembrados para algunos ejemplos; ausencia de parametría es deliberada.

### Volumetría (líneas físicas `.cbl`, incluye comentarios y tarjetas; no cuenta docs ni `.cpy`)

- Total: **60.024.210** líneas; **40.756** programas.
- Carpeta física BG: **1.997.130** líneas, **1.458** programas.
- Familia BG + siete módulos: **3.500.410** líneas.
- Núcleo semántico y helpers de política: 17.906 líneas; la gran mayoría del corpus es generado por plantillas. No usar el número de archivos como medida de cobertura de negocio.

| Carpeta | Descripción | Proveniencia | Programas | LOC COBOL |
|---|---|---|---:|---:|
| BG | Cuentas | OBSERVADO | 1.458 | 1.997.130 |
| BL | Sistema de código de operación | OBSERVADO | 162 | 220.542 |
| BO | Impactación de OPS | OBSERVADO | 193 | 280.368 |
| BP | Lanzamiento de OPS | OBSERVADO | 177 | 240.726 |
| BQ | Bloqueos - avisos (chequeras) | OBSERVADO | 170 | 230.630 |
| BX | Tratamiento de incidencias (partidas pendientes) | OBSERVADO | 168 | 230.551 |
| PQ | Paquetes de productos | OBSERVADO | 125 | 180.219 |
| YY | Lista de tareas | OBSERVADO | 89 | 120.244 |
| AC | Administración corporativa y facultades | SINTETICO / NO CONFIRMADO | 2.703 | 4.002.192 |
| AI | Identidades y clientes | SINTETICO / NO CONFIRMADO | 2.846 | 4.202.728 |
| AL | Alertas y listas | SINTETICO / NO CONFIRMADO | 2.040 | 3.002.266 |
| AM | Medios de pago | SINTETICO / NO CONFIRMADO | 3.585 | 5.303.374 |
| AP | Préstamos | SINTETICO / NO CONFIRMADO | 6.451 | 9.594.510 |
| AS | Productos y servicios | SINTETICO / NO CONFIRMADO | 2.709 | 4.002.589 |
| BA(1) | Archivo contable histórico | SINTETICO / NO CONFIRMADO | 2.041 | 3.002.292 |
| BA | Contabilidad | SINTETICO / NO CONFIRMADO | 3.646 | 5.403.043 |
| BE | Títulos | OBSERVADO | 2.693 | 4.001.816 |
| BK | Caja y tesorería | SINTETICO / NO CONFIRMADO | 2.043 | 3.002.464 |
| BS | Basilea Service System | OBSERVADO | 1.622 | 2.401.241 |
| BT(1) | Banca telefónica | OBSERVADO | 1.221 | 1.801.082 |
| BY | Business Transfers | OBSERVADO | 2.707 | 4.002.550 |
| TC | Tablas corporativas | OBSERVADO | 946 | 1.400.592 |
| AR | Arquitectura técnica (alias elegido) | SINTETICO / NO CONFIRMADO | 545 | 800.416 |
| QG | Auxiliar (nombre funcional desconocido) | SINTETICO / NO CONFIRMADO | 416 | 600.645 |

## Nomenclatura de miembros

| Tipo | Interpretación | Ejemplo |
|---|---|---|
| 1C | Online sin acceso directo DB2 | BG1C0510 |
| 2C | Online con DB2 directo o mediante módulo de persistencia | BG2C0510 |
| 3C | Batch sin DB2 directo | BP3C0010 |
| 4C | Batch DB2 | BG4CTR10 |
| 7C | Rutina online | BG7C0010 |
| 9C | Rutina batch | BG9C2000 |

Los miembros de 2C que sólo orquestan invocan persistencia DB2 indirectamente; esta es una decisión de modelado de V2, no garantía de clasificación real. DCLGEN GT/TC separados y algunos combinados; copybooks NC, BMS, JCL y CSD. Formato fijo de 72 columnas de código, tarjetas opcionales 73–80. UTF-8/LF. En el banco la codificación exacta sigue pendiente.

## Organización

Cada aplicativo conserva `src/cics_artifacts/bms_mapsets`, `src/cobol_artifacts/{copybooks,programs}`, `src/db2_artifacts/dclgen_structures`, `src/jcl`; se agregan DDL, CSD y artefactos de soporte según aplique. El ZIP no materializa directorios vacíos. BA(1) usa prefijo B1 por convención de laboratorio; BG(1) es madre en catálogo, BG es carpeta física. BE se corrige a títulos y las transferencias de V1 se reubican en BY. Otros nombres no confirmados son hipótesis, no glosario oficial.

## Referencias y validación

- `00_catalog/applications.csv`, `corporate_tables.csv`, `v2_error_codes.csv`: catálogos parciales y sintéticos; XLSX V1 conservados/migrados para regresión.
- `docs/02_BG_CUENTAS_GROUND_TRUTH_V2.md`: referencia funcional; anexos V1 conservan los 29 servicios BG, reglas y batch, con IDs actualizados.
- `docs/reference/v2_core_edges.csv`: relaciones detectadas en código y JCL no matricial, con archivo y línea. `bg_transitive_program_dependencies.csv`: clausura de llamadas directas/inversas del núcleo BG.
- `docs/reference/scale_inventory.csv` + `scale_extra_inventory.csv`: inventario SHA-256, líneas y relaciones directas de cada variante y harness. COPY local `XXNCnnnn`, compartido ARNC0100, DCL `XXGTPOL/XXTCPOL`, tabla `XX_POLICY` son deterministas.
- `scheduler_fixture/`: cadena vigente simulada y Jobtrack histórico simulado; no son exportaciones del banco. `deployment/schema.sql` + `schema_v2.sql` y seeds son DDL/fixtures, no datos de producción.

**Uso recomendado:** indexar todo `*/src/` para stress test; para precisión/recall usar núcleo funcional y excluir variantes según manifiestos. Nunca indexar `docs/reference/` o `tests/` como evidencia de código. Mantener el scheduler y catálogo como fuentes auxiliares con procedencia explícita. Congelar el snapshot y registrar el hash del ZIP o un commit Git local. No se ha ejecutado una compilación, bind o despliegue z/OS. La topología, distribución de LOC y los límites de negocio no son mediciones del repositorio original.
