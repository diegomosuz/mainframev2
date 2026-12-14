# Altamira sintético V2 — snapshot de laboratorio

**60.024.210 líneas COBOL materializadas**, 40.756 programas, 24 carpetas de aplicaciones/módulos/infraestructura; BG físico 1.997.130, familia BG 3.500.410. Código original sintético; no contiene fuentes privadas del banco. La mayor parte de LOC son variantes parametrizadas de carga, no funcionalidades independientes.

## Documentación

- [Repositorio y aplicativos V2](docs/01_REPOSITORIO_Y_APLICATIVOS_V2.md)
- [BG, módulos, casos, reglas y dependencias V2](docs/02_BG_CUENTAS_GROUND_TRUTH_V2.md)
- [Trazabilidad de reunión y pantallas / supuestos](docs/03_TRAZABILIDAD_FUENTES_Y_SUPUESTOS.md)
- Anexos V1 renumerados: `docs/01_REPOSITORIO_Y_APLICATIVOS.md` y `docs/02_BG_CUENTAS_GROUND_TRUTH.md`. No usar sus cifras como volumetría V2.
- `docs/reference/`: inventarios, grafo, evidencias y casos. `scheduler_fixture/`: cadena normalizada ficticia actual/histórica.

## Uso FIERN

Descomprimir en SSD con espacio suficiente (ver tamaño sin comprimir del ZIP). Indexar `*/src/` y, si corresponde, catálogo/scheduler como fuente auxiliar; excluir docs, tests y herramientas. Para evaluar precisión funcional excluir archivos `scale_inventory.csv` y `scale_extra_inventory.csv` de la muestra funcional (los CSV enumeran rutas; no excluir directorios enteros). Para volumen indexar todas las fuentes. No incorporar respuestas esperadas al contexto del extractor. Congelar este snapshot mediante Git local si hace falta.

## Validación local

`python tools/validate_repository.py` (regresión estática V1 migrada; no analiza la carga completa).

`python -m unittest discover -s tests -v` (53 pruebas SQL/modelo portables; Python estándar).

`python tools/validate_full_zip.py /ruta/altamira_core_bancario_v2.zip` (comprobación de integridad del ZIP, conteos/hashes y destinos de manifiesto).

No se ha compilado ni ejecutado COBOL/CICS/DB2 z/OS. `deployment/` contiene esquemas de laboratorio y fixtures. `docs/MAINFRAME.md` es guía V1, requiere adaptación. No usar en producción. Todos los nombres funcionales no confirmados, parámetros, distribuciones, relaciones y reglas son hipótesis de laboratorio.
