# Instalación nativa (guía, no ejecución certificada)

Objetivo: IBM Enterprise COBOL, CICS TS y Db2 z/OS. No se incluye IBM runtime, licencias ni subsistema.

1. Asignar PDS/PDSE SOURCE, COPY, OBJ, LOAD, DBRM y BMS; cargar fuentes en EBCDIC (transferencia texto, recfm FB LRECL 80; preservar columnas). DCLGEN `.txt` se carga como miembro de copylib cuando se requiera; el código usa hosts de ACNC001, no necesita DCLGEN para compilar.
2. Crear schema SYNTH, ajustar database/tablespaces/storage a instalación, ejecutar deployment/schema.sql y seed.sql en orden. No usar una región bancaria real.
3. Implementar procs SYNCOB y SYNBIND: compilador IGYCRCTL con RENT, opción CICS para gateways/servicios y SQL coprocessor para DAOs/batch, concatenación COPY global AC y local; producir objeto y DBRM. Ensamblar BMS con TYPE=MAP y TYPE=DSECT, verificar layout generado vs copybook NM140. Enlazar CICS con stub de instalación y estáticos CALL del manifiesto; enlazar batch con interfaz Db2. Las plantillas JCL `xxJEFU99` dependen de esos procs y DD de sitio; no están autocontenidas.
4. BIND PACKAGE/PLAN por unidad SQL según política de instalación; configurar DB2CONN/DB2ENTRY y package list del plan de CICS, autorizar acceso a tablas. Batch utiliza DSN RUN con plan del programa (ajustable).
5. Instalar definiciones CSD de cada aplicación vía DFHCSDUP y habilitar transacciones. Aplicar seguridad RACF, permisos de LINK y ejecución; no permitir invocar servicios internos desde canales no confiables. El gateway usa ASSIGN USERID; las facultades de prueba corresponden a usuarios sintéticos que deben existir en región.
6. Programar jobs con `docs/reference/batch_schedule.csv`; ejecutar en ventana exclusiva y supervisar RC/SYSOUT. B1 no purga BA; materializa exportaciones en tabla; la entrega externa está fuera de alcance. Los jobs de reportes imprimen totales, no generan archivos de intercambio.
7. Ejecutar pruebas de compilación, bind, BMS, CICS, concurrencia y recuperación en mainframe antes de calificarlo como ejecutable nativo. El simulador local valida semántica SQL y reglas modeladas, no traduce/ejecuta COBOL ni emula CICS.
