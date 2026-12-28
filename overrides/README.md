# Capa de parches manuales (`overrides/`)

Esta carpeta almacena correcciones declarativas versionadas en `git` que se aplican siempre **por encima** de los datos crudos de FFM en `data/zfudbalmk.sqlite`, de modo que ningún scrape futuro pueda sobrescribir una corrección manual.

## Estructura

- `matches/<id_partido>.json`: parches selectivos sobre un acta existente en SQLite.
- `manual_matches/<id_partido>.json`: altas de partidos creados a mano (ID sintético `>= 900000000`).
- `schemas/`: JSON Schemas generados automáticamente desde los modelos Pydantic (`match_override.schema.json` y `manual_match.schema.json`). No editar a mano; regenerar con `python -m zfudbalmk validate --export-schemas`.

Los ficheros manuales históricos (`official_results.txt`, `penalty_results.txt`, `referee_notes.txt`, `cancelled_matches.txt`, `cancelled_competitions.txt` y `sanctions.txt`) permanecen en la raíz del repositorio con su formato original.

## Precedencia

1. Datos crudos de FFM (`data/zfudbalmk.sqlite`).
2. Normalización con diccionarios (`conversions.txt`, `club_continuity.txt`, etc.).
3. Parches de acta (`overrides/matches/*.json`) — los nombres van ya en cirílico canónico y orden «Nombre Apellido»; los minutos en texto (`"90+2"`).
4. Partidos manuales (`overrides/manual_matches/*.json`).
5. Resultados oficiales (`official_results.txt`) — sobrescribe goles, marca `es_resultado_oficial = true` y excluye estadísticas individuales del partido.
6. Tandas de penaltis (`penalty_results.txt`) — sobrescribe penaltis (y opcionalmente goles) sin marcar resultado oficial ni excluir estadísticas individuales.
7. Cancelaciones y retiradas (`cancelled_matches.txt`).
8. Presentación (`referee_notes.txt`, `classification_styles.txt`).
9. Agregación (`sanctions.txt`, `cancelled_competitions.txt`).

## Validación

```bash
python -m zfudbalmk validate --db data/zfudbalmk.sqlite
```
