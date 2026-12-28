# Panel de administración `/admin/` (coste 0 €)

Panel estático Vanilla JS (sin dependencias externas ni backend de pago) para gestionar:
- Resultados oficiales (`official_results.txt`) y notas arbitrales (`referee_notes.txt`), incluso en partidos sin `izvestaj`.
- Tandas de penaltis (`penalty_results.txt`).
- Parches declarativos de actas (`overrides/matches/<id>.json`).
- Altas de partidos manuales (`overrides/manual_matches/<id>.json`, ID ≥ 900000000).
- Sanciones de puntos (`sanctions.txt`).
- Retiradas y cancelaciones (`cancelled_matches.txt`), con previsualización de placeholders de 2.ª vuelta en modo local.
- Competiciones canceladas (`cancelled_competitions.txt`).

---

## Modo local (recomendado para previsualizar antes de publicar)

```bash
.venv/bin/zfudbalmk admin --port 8765
```

- Escucha exclusivamente en `127.0.0.1`.
- Imprime una URL con token aleatorio de sesión (`?token=...`) y valida estrictamente las cabeceras `Host` y `Origin`.
- Aplica lista blanca de rutas (`overrides/matches/*.json`, `overrides/manual_matches/*.json` y los 6 `.txt`) y valida cada guardado con `zfudbalmk validate` (revirtiendo automáticamente si hay error).
- Permite pulsar **Build y previsualizar** para regenerar `docs/` contra la SQLite local y abrir `/preview/index.html`.

---

## Modo publicado (GitHub Git Data API a coste 0 €)

1. Crea un **GitHub Fine-Grained Personal Access Token** limitado únicamente a `MarcosMarinM/zfudbalmk` (caducidad recomendada: 90 días):
   - **Contents:** Read and write
   - **Metadata:** Read-only
   - **Actions:** Read-only (opcional, para monitorizar el build tras el commit)
2. Por defecto, el token vive solo en `sessionStorage` (se borra al cerrar la pestaña). Si marcas «Recordar en este dispositivo», se cifra en `localStorage` con **AES-256-GCM** y clave derivada por **PBKDF2-SHA256 (600 000 iteraciones)** a partir de tu frase de paso.
3. Cada operación genera un **único commit atómico** (`force: false`) aplicando la intención sobre `HEAD` y reintentando automáticamente hasta 3 veces ante conflictos HTTP 422.
4. El push dispara el workflow de GitHub Actions, donde `zfudbalmk validate` (Pydantic) actúa como puerta autoritativa antes del build y despliegue.

---

## Aislamiento de origen en Firebase Spark (Decisión D5)

El panel ya funciona en `/admin/` con `Content-Security-Policy` estricta, `X-Robots-Tag: noindex, nofollow`, `Cache-Control: no-store` y `Referrer-Policy: no-referrer`.

Para aislar el origen respecto al sitio público en un segundo site gratuito de Firebase Spark (`zfudbalmk-admin.web.app`):

```bash
# 1. Crear el segundo site gratuito una sola vez en el proyecto zfudbalmk-mmm
firebase hosting:sites:create zfudbalmk-admin --project zfudbalmk-mmm

# 2. Generar el bundle aislado y desplegarlo con firebase.admin.json
.venv/bin/zfudbalmk build-admin --db data/zfudbalmk.sqlite --out docs_admin
firebase deploy --config firebase.admin.json --only hosting --project zfudbalmk-mmm
```

Una vez creado `zfudbalmk-admin.web.app`, añade esta redirección en `firebase.json`:

```json
{ "source": "/admin{,/**}", "destination": "https://zfudbalmk-admin.web.app/", "type": 302 }
```
