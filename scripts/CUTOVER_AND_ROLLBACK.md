# Plan de simulacro en sombra, corte a producción y rollback (Fase 5)

Este documento describe el procedimiento operativo paso a paso para validar la rama `refactor/python-sqlite` en sombra, ejecutar el corte seguro hacia `main` y revertir en minutos si surgiera cualquier incidencia.

---

## 1. Requisitos previos en Firebase y GitHub (antes del corte)

1. **Retención de versiones en Firebase Hosting (Spark, 10 GB):**
   - En Firebase Console → **Hosting → zfudbalmk → Configuración de versiones**, limitar el almacenamiento a **10 versiones recientes** (en fin de semana con despliegues cada 10 minutos, el límite por defecto acumularía decenas de versiones).
2. **Comprobar secretos del repositorio:**
   - `FIREBASE_SERVICE_ACCOUNT` (ya configurado en `MarcosMarinM/zfudbalmk`).
   - `GITHUB_TOKEN` (automático en GitHub Actions, con `permissions: { contents: write }`).
3. **Keepalive de workflows programados (regla de 60 días de GitHub):**
   - En repositorios públicos, GitHub desactiva los `schedule` si no hay commits en `main` durante 60 días (riesgo en verano).
   - Mitigación: durante junio–julio, pulsar «Enable workflow» en GitHub Actions o realizar un commit de mantenimiento mensual.

---

## 2. Período de sombra en `refactor/python-sqlite` (sin tocar `main`)

El workflow [shadow_preview.yml](file:///.github/workflows/shadow_preview.yml) está completamente aislado de producción:

- Lee `rds-cache.tar.gz` y `docs-cache.tar.gz` de `actas-cache` **en modo solo lectura** (cero doble scraping contra FFM).
- Convierte las `.rds` a SQLite en Python puro (`zfudbalmk migrate --from-rds-py`) sin instalar R.
- Nunca escribe en `actas-cache`, nunca toca la rama `data-cdn` y prohíbe desplegar en `live`.
- Sube el informe `reports/parity.html` como artefacto de Actions y despliega en el canal preview `python-preview` (`expires: 7d`, con búsqueda relativa `assets/search_data.json`).
- Guarda su instantánea SQLite únicamente en la Release separada `db-cache-shadow`.

### Cómo activar el simulacro en rama

```bash
git push -u origin refactor/python-sqlite
```

Esto disparará automáticamente `shadow_preview.yml`. También se puede lanzar a demanda:

```bash
gh workflow run shadow_preview.yml --ref refactor/python-sqlite \
  -f deploy_preview=true -f compare_with_r=true -f channel_id=python-preview
```

### Opción D6: cron real de sombra en `main` (solo si el propietario lo aprueba)

GitHub Actions solo ejecuta triggers `schedule` definidos en la rama por defecto (`main`). Durante las Fases 0–5 `main` permanece intacta. Si se desea probar el cron real durante 2 fines de semana antes del corte, se puede añadir un único archivo mínimo `.github/workflows/shadow_cron.yml` en `main` que haga checkout de `refactor/python-sqlite` y ejecute `shadow_preview.yml` (o despache `gh workflow run shadow_preview.yml --ref refactor/python-sqlite`), y eliminarlo en el corte.

### Criterio de aprobación del período de sombra

- Al menos **2 fines de semana con jornada real** en movimiento.
- `reports/parity.html` sin diferencias inesperadas en ninguna jornada.
- Canal preview `https://zfudbalmk--python-preview-*.web.app` revisado visualmente en escritorio/móvil, claro/oscuro, 4 idiomas y búsqueda.
- Tiempo total del job (p95) ≤ 3 minutos (rebuild completo ≤ 45 s).

---

## 3. Procedimiento de corte a `main` (entre semana, sin partidos)

Ejecutar preferiblemente un martes o miércoles por la mañana (fuera de ventana de partidos):

### Paso 1. Congelar los workflows R (sin borrarlos)
En `main`, deshabilitar temporalmente los crons de:
- `.github/workflows/update_and_deploy.yml`
- `.github/workflows/incremental_build_and_deploy.yml`

(O deshabilitarlos desde la UI de GitHub Actions → **Disable workflow**, dejándolos disponibles como respaldo manual durante 4 semanas.)

Verificar que no haya ningún job activo en el grupo `zfudbalmk-build-and-deploy`:

```bash
gh run list --limit 5
```

### Paso 2. Migración final RDS → SQLite y respaldo congelado
Descargar la última caché de R desde `actas-cache`, congelarla como `rds-cache.final.tar.gz` y generar la base SQLite inicial verificada:

```bash
mkdir -p /tmp/cutover && cd /tmp/cutover
gh release download actas-cache -p "rds-cache.tar.gz" --clobber
cp rds-cache.tar.gz rds-cache.final.tar.gz
tar xzf rds-cache.tar.gz

# Migrar a SQLite y verificar integridad
/ruta/al/repo/.venv/bin/zfudbalmk migrate \
  --from-rds-py /tmp/cutover/actas_cache.rds /tmp/cutover/tracking.rds \
  --out /tmp/cutover/zfudbalmk.sqlite

/ruta/al/repo/.venv/bin/zfudbalmk db-stats --db /tmp/cutover/zfudbalmk.sqlite

# Crear snapshot comprimido y metadatos
/ruta/al/repo/.venv/bin/zfudbalmk db-snapshot \
  --db /tmp/cutover/zfudbalmk.sqlite \
  --out /tmp/cutover/db-cache.tar.gz \
  --meta /tmp/cutover/db-cache.meta.json \
  --run-id cutover-initial

# Subir a la Release actas-cache junto con la copia congelada de R
gh release upload actas-cache \
  /tmp/cutover/rds-cache.final.tar.gz \
  /tmp/cutover/db-cache.tar.gz \
  /tmp/cutover/db-cache.meta.json \
  --clobber
```

### Paso 3. Merge fast-forward de `refactor/python-sqlite` en `main`

```bash
git checkout main
git pull --ff-only origin main
git merge --ff-only refactor/python-sqlite
git push origin main
```

### Paso 4. Primera ejecución controlada en `main`
1. Lanzar primero una prueba en canal preview:
   ```bash
   gh workflow run scrape_and_deploy.yml --ref main \
     -f scrape_minutes=2 -f force_deploy=true -f skip_scrape=false -f channel_id=python-preview
   ```
2. Verificar logs, tiempos, enlace preview y subida de `db-cache.tar.gz` + `db-cache.meta.json`.
3. Lanzar el despliegue a producción (`live`):
   ```bash
   gh workflow run scrape_and_deploy.yml --ref main \
     -f scrape_minutes=2 -f force_deploy=true -f skip_scrape=false -f channel_id=live
   ```
4. Verificar `https://zfudbalmk.web.app` (portada, búsqueda CDN, `assets/build-meta.js`, partidos, récords y redirecciones 301).

---

## 4. Procedimiento de rollback (recuperación en < 3 minutos)

### Opción A: Rollback inmediato del sitio público (segundos)
1. En **Firebase Console → Hosting → zfudbalmk → Historial de versiones**, pulsar **Revertir (Rollback)** sobre la última versión buena de R.
2. O desde CLI:
   ```bash
   firebase hosting:clone zfudbalmk-mmm:<canal-anterior> zfudbalmk-mmm:live
   ```

### Opción B: Rollback de la base SQLite a la generación anterior (< 30 s)
Cada publicación en `actas-cache` conserva automáticamente `db-cache.prev.tar.gz`:

```bash
mkdir -p /tmp/rollback
gh release download actas-cache -p "db-cache.prev.tar.gz" --dir /tmp/rollback --clobber
.venv/bin/zfudbalmk db-restore --archive /tmp/rollback/db-cache.prev.tar.gz --out data/zfudbalmk.sqlite
.venv/bin/zfudbalmk db-snapshot \
  --db data/zfudbalmk.sqlite \
  --out /tmp/rollback/db-cache.tar.gz \
  --meta /tmp/rollback/db-cache.meta.json \
  --run-id rollback-manual
gh release upload actas-cache /tmp/rollback/db-cache.tar.gz /tmp/rollback/db-cache.meta.json --clobber
```

### Opción C: Rollback completo al pipeline R (< 3 min)
1. Deshabilitar `.github/workflows/scrape_and_deploy.yml` en GitHub Actions.
2. Restaurar `rds-cache.tar.gz` desde la copia congelada si fuera necesario:
   ```bash
   gh release download actas-cache -p "rds-cache.final.tar.gz" --clobber
   cp rds-cache.final.tar.gz rds-cache.tar.gz
   gh release upload actas-cache rds-cache.tar.gz --clobber
   ```
3. Reactivar `update_and_deploy.yml` e `incremental_build_and_deploy.yml` y disparar `update_and_deploy.yml` vía `workflow_dispatch`. Gracias a los estados de `tracking.rds`, R solo volverá a consultar los pocos partidos nuevos posteriores al corte.

---

## 5. Ventana de limpieza (4 semanas tras el corte)

Tras 4 semanas estables en producción con el pipeline Python + SQLite:
- Retirar `scrape.R`, `buildhtml.R`, `R/`, `update_and_deploy.yml`, `incremental_build_and_deploy.yml` y `shadow_preview.yml`.
- Eliminar los assets obsoletos `rds-cache.tar.gz`, `rds-cache.final.tar.gz`, `docs-cache.tar.gz` y la Release `db-cache-shadow`.
