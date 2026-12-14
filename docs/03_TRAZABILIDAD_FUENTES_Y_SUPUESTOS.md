# Evidencia y decisiones de diseño

La fuente es la transcripción del 14/12/2026 y las cinco capturas suministradas; no se accedió a intranet ni repositorio real.

| Evidencia | Hallazgo | Aplicación en V2 |
|---|---|---|
| 01:34–02:48 | BG = cuentas; tipos 1C/2C online, 3C/4C batch; 7C/9C rutinas | Corregida nomenclatura de todos los programas; 2C/4C acceso directo o a través de DAO; 1C/3C no SQL directo. |
| 03:26–04:35 | Tarjetas de modificaciones, DCLGEN dividido o conjunto, COMMAREA | Fuentes numeradas en columnas 73–80 y fuentes sin numerar; nuevos DCL GT/TC y contratos comunes; comentarios históricos. |
| 04:35–07:33 | TC tablas corporativas; IDs 563 y 219; semántica de parámetros puede no estar disponible | TC_CORP y TC2C0010, catálogo parcial con significado simulado; valores desconocidos deben quedar pendientes. |
| 07:45–08:21 + captura catálogo | BG(1) madre, BL/BO/BP/BQ/BX/PQ/YY separados en carpetas | Módulos de primer nivel y sus interacciones, nomenclatura BL prioriza captura sobre transcripción CL. |
| 09:03–12:19 | Migración Jobtrack a Control-M, sin descarga de dependencias actual; históricos quizá disponibles | Fixtures normalizados separados y divergentes; no presentarlos como export real. |
| 13:00–15:40 | Freeze por fecha/commit, descubrimiento de funcionalidades y alta hasta cuenta activa | Snapshot 2026-12-14, inventarios/hash; BRD por funcionalidad, ruta de alta ampliada. |
| 16:22–17:49 | Mayoría COBOL 4.2, algunos 6; BG estructurado, otros legacy con GO TO | Perfiles objetivo en matrices (6.x aprox 1/7), saltos en algunas variantes no-BG; no compilados. |
| 18:17–20:04 | Predominio DB2 y conversión cuenta legacy↔Altamira mediante VSAM probable; codificación sin confirmar | CICS READ BGCVMAP y fixture FB37, UTF-8 sintético; interpretación VSAM marcada. |
| 22:33–25:30 | Cursores, reglas de producto, cancelación controlada y rollback, arquitectura de errores | BG4CTR10, SQLCODE, AR2C0999 y fronteiras UOW; no semántica real de parámetros. |
| Capturas BG2C0510 y BGJE0020 | DCL QGGTCCT/QGTCCCT, BGGTGRC/BGTCGRC; unload BGDTVTP, BG4CTR10; DD y variables | Se reproducen identificadores visibles con SQL y layouts sintéticos; LRECL de fichero OPS del lab es 128, no 2240 productivo. |

## Incertidumbres
- El identificador del sistema legacy transcrito como «Coliving» no está verificado. No se usa como sigla oficial.
- La transcripción contiene VG/DBG/CL; se privilegian los nombres BG y BL visibles. VSAM es una interpretación de BSAM en la transcripción.
- QG y AR son asignaciones sintéticas, no denominaciones verificadas; no se presupone el nombre real de la arquitectura.
- No se conoce el catálogo completo, cantidad real por tipo, LOC por módulo ni contenido de tablas o copybooks.
- No se reproduce la ruta privada, nombres de datasets o credenciales.
- El número de programa BG2C0510 y los nombres de JCL observados no revelan por sí solos la función exacta. En V2 su contenido es un ejemplo diseñado; no se afirma equivalencia funcional con la fuente real.
- Los 60M y 2M son los objetivos indicados, no una medición directa del banco. Se interpreta BG = carpeta física BG; sus módulos se contabilizan adicionalmente.
