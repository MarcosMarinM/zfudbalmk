/* Persistence adapters for zfudbalmk /admin/:
 * 1. GitHubAdapter: atomic Git Data API commits with optimistic SHA concurrency
 *    and automatic 422 non-fast-forward intent replay (up to 3 retries), plus
 *    optional GitHub Actions build monitor.
 * 2. LocalAdapter: authenticated local server (`python -m zfudbalmk admin`).
 *
 * Works cleanly in both browser and Node.js e2e tests.
 */

(function (root, factory) {
  const serializers =
    typeof module === "object" && module.exports
      ? require("./serializers.js")
      : root.ZfAdminSerializers;
  const api = factory(serializers);
  if (typeof module === "object" && module.exports) {
    module.exports = api;
  } else {
    root.ZfAdminAdapters = api;
  }
})(typeof globalThis !== "undefined" ? globalThis : this, function (S) {
  "use strict";

  function decodeBase64Utf8(b64) {
    const clean = String(b64 || "").replace(/\s+/g, "");
    if (typeof Buffer !== "undefined") {
      return Buffer.from(clean, "base64").toString("utf8");
    }
    const bin = atob(clean);
    const bytes = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i += 1) {
      bytes[i] = bin.charCodeAt(i);
    }
    return new TextDecoder("utf-8").decode(bytes);
  }

  class ConflictError extends Error {
    constructor(message) {
      super(message);
      this.name = "ConflictError";
    }
  }

  class GitHubAdapter {
    constructor({ owner, repo, branch, token, fetchImpl, apiBase }) {
      this.owner = owner;
      this.repo = repo;
      this.branch = branch || "main";
      this.token = token;
      this.fetch = fetchImpl || globalThis.fetch.bind(globalThis);
      this.apiBase = (apiBase || "https://api.github.com").replace(/\/$/, "");
    }

    async _req(method, path, body, { allow404 = false } = {}) {
      const url = `${this.apiBase}${path}`;
      const headers = {
        Accept: "application/vnd.github+json",
        Authorization: `Bearer ${this.token}`,
        "X-GitHub-Api-Version": "2022-11-28",
      };
      if (body !== undefined) {
        headers["Content-Type"] = "application/json";
      }
      const res = await this.fetch(url, {
        method,
        headers,
        body: body !== undefined ? JSON.stringify(body) : undefined,
      });
      if (allow404 && res.status === 404) {
        return { status: 404, data: null };
      }
      let data = null;
      const text = await res.text();
      if (text) {
        try {
          data = JSON.parse(text);
        } catch (_err) {
          data = { message: text };
        }
      }
      return { status: res.status, data };
    }

    async verifyAuth() {
      const r = await this._req("GET", `/repos/${this.owner}/${this.repo}`);
      if (r.status !== 200) {
        throw new Error(
          `Error de autenticación GitHub (${r.status}): ${(r.data && r.data.message) || "Token o repositorio no válido."}`
        );
      }
      return {
        full_name: r.data.full_name,
        default_branch: r.data.default_branch,
        push_permission: Boolean(r.data.permissions && r.data.permissions.push),
      };
    }

    async readFileAtRef(path, ref) {
      const encoded = path
        .split("/")
        .map((seg) => encodeURIComponent(seg))
        .join("/");
      const r = await this._req(
        "GET",
        `/repos/${this.owner}/${this.repo}/contents/${encoded}?ref=${encodeURIComponent(ref)}`,
        undefined,
        { allow404: true }
      );
      if (r.status === 404) return null;
      if (r.status !== 200) {
        throw new Error(`Error leyendo ${path} (${r.status}): ${(r.data && r.data.message) || ""}`);
      }
      return decodeBase64Utf8(r.data.content);
    }

    /**
     * Atomically apply an array of `{ path, intent }` operations in one Git commit
     * via the Git Data API, re-reading C0 and re-applying intents on HTTP 422 conflicts.
     */
    async commitIntents(operations, commitMessage, { maxRetries = 3 } = {}) {
      if (!operations || !operations.length) {
        throw new Error("No hay operaciones pendientes para confirmar.");
      }

      const base = `/repos/${this.owner}/${this.repo}`;
      let attempts = 0;

      while (attempts < maxRetries) {
        attempts += 1;

        // 1. Read branch HEAD ref -> C0
        const refRes = await this._req("GET", `${base}/git/ref/heads/${encodeURIComponent(this.branch)}`);
        if (refRes.status !== 200) {
          throw new Error(
            `No se pudo leer la rama ${this.branch} (${refRes.status}): ${(refRes.data && refRes.data.message) || ""}`
          );
        }
        const c0 = refRes.data.object.sha;

        // 2. Read commit C0 -> base tree T0
        const commitRes = await this._req("GET", `${base}/git/commits/${c0}`);
        if (commitRes.status !== 200) {
          throw new Error(`No se pudo leer el commit ${c0} (${commitRes.status}).`);
        }
        const t0 = commitRes.data.tree.sha;

        // 3. Group operations by path, fetch current content at C0, apply intents sequentially
        const byPath = new Map();
        for (const op of operations) {
          if (!byPath.has(op.path)) byPath.set(op.path, []);
          byPath.get(op.path).push(op.intent);
        }

        const treeEntries = [];
        const changedPaths = [];
        for (const [path, intents] of byPath.entries()) {
          let curText = await this.readFileAtRef(path, c0);
          const originalText = curText;
          for (const intent of intents) {
            try {
              curText = S.applyIntentToText(path, curText, intent);
            } catch (err) {
              throw new ConflictError(err.message);
            }
          }
          if (curText === originalText) {
            continue;
          }
          changedPaths.push(path);
          if (curText === null) {
            // File deletion in Git Trees API: sha: null
            treeEntries.push({ path, mode: "100644", type: "blob", sha: null });
          } else {
            const blobRes = await this._req("POST", `${base}/git/blobs`, {
              content: curText,
              encoding: "utf-8",
            });
            if (blobRes.status !== 201) {
              throw new Error(`Error creando blob para ${path} (${blobRes.status}).`);
            }
            treeEntries.push({ path, mode: "100644", type: "blob", sha: blobRes.data.sha });
          }
        }

        if (!treeEntries.length) {
          return {
            commitSha: c0,
            attempts,
            changedPaths: [],
            noop: true,
          };
        }

        // 4. Create new tree on top of T0
        const treeRes = await this._req("POST", `${base}/git/trees`, {
          base_tree: t0,
          tree: treeEntries,
        });
        if (treeRes.status !== 201) {
          throw new Error(`Error creando árbol Git (${treeRes.status}).`);
        }

        // 5. Create commit pointing to [C0]
        const newCommitRes = await this._req("POST", `${base}/git/commits`, {
          message: commitMessage,
          tree: treeRes.data.sha,
          parents: [c0],
        });
        if (newCommitRes.status !== 201) {
          throw new Error(`Error creando commit (${newCommitRes.status}).`);
        }
        const newSha = newCommitRes.data.sha;

        // 6. Fast-forward update ref (force: false)
        const patchRes = await this._req(
          "PATCH",
          `${base}/git/refs/heads/${encodeURIComponent(this.branch)}`,
          { sha: newSha, force: false }
        );
        if (patchRes.status === 200) {
          return {
            commitSha: newSha,
            parentSha: c0,
            attempts,
            changedPaths,
            noop: false,
            commitUrl: `https://github.com/${this.owner}/${this.repo}/commit/${newSha}`,
          };
        }
        if (patchRes.status === 422 && attempts < maxRetries) {
          // Concurrent non-fast-forward update: loop, re-read HEAD, replay intent!
          continue;
        }
        if (patchRes.status === 422) {
          throw new ConflictError(
            `Conflicto concurrente tras ${maxRetries} intentos (HTTP 422). Recarga y vuelve a intentarlo.`
          );
        }
        throw new Error(
          `Error actualizando rama ${this.branch} (${patchRes.status}): ${(patchRes.data && patchRes.data.message) || ""}`
        );
      }

      throw new ConflictError("No se pudo confirmar el cambio tras varios reintentos.");
    }

    async fetchWorkflowRuns(headSha) {
      const r = await this._req(
        "GET",
        `/repos/${this.owner}/${this.repo}/actions/runs?head_sha=${encodeURIComponent(headSha)}&per_page=5`
      );
      if (r.status === 403 || r.status === 404) {
        return { available: false, runs: [] };
      }
      if (r.status !== 200) {
        return { available: false, runs: [] };
      }
      const runs = (r.data.workflow_runs || []).map((run) => ({
        id: run.id,
        name: run.name,
        status: run.status,
        conclusion: run.conclusion,
        html_url: run.html_url,
      }));
      return { available: true, runs };
    }
  }

  class LocalAdapter {
    constructor({ token, baseUrl, fetchImpl }) {
      this.token = token;
      this.baseUrl = (baseUrl || "").replace(/\/$/, "");
      this.fetch = fetchImpl || globalThis.fetch.bind(globalThis);
    }

    async _req(method, path, body) {
      const headers = { "X-Admin-Token": this.token };
      if (body !== undefined) headers["Content-Type"] = "application/json";
      const res = await this.fetch(`${this.baseUrl}${path}`, {
        method,
        headers,
        body: body !== undefined ? JSON.stringify(body) : undefined,
      });
      const data = await res.json().catch(() => ({}));
      return { status: res.status, data };
    }

    async readFile(path) {
      const r = await this._req("GET", `/api/files/${encodeURIComponent(path)}`);
      if (r.status === 404) return null;
      if (r.status !== 200) throw new Error(r.data.error || `Error leyendo ${path}`);
      return r.data.content;
    }

    async commitIntents(operations, _commitMessage) {
      const byPath = new Map();
      for (const op of operations) {
        if (!byPath.has(op.path)) byPath.set(op.path, []);
        byPath.get(op.path).push(op.intent);
      }
      const changedPaths = [];
      let lastValidation = null;
      for (const [path, intents] of byPath.entries()) {
        let cur = await this.readFile(path);
        const orig = cur;
        for (const intent of intents) {
          cur = S.applyIntentToText(path, cur, intent);
        }
        if (cur === orig) continue;
        let res;
        if (cur === null) {
          res = await this._req("DELETE", `/api/files/${encodeURIComponent(path)}`);
        } else {
          res = await this._req("PUT", `/api/files/${encodeURIComponent(path)}`, { content: cur });
        }
        if (res.status !== 200) {
          const errs =
            res.data && res.data.validation && res.data.validation.errors
              ? res.data.validation.errors.map((e) => e.message).join(" | ")
              : res.data.error || `HTTP ${res.status}`;
          throw new Error(errs);
        }
        lastValidation = res.data.validation || null;
        changedPaths.push(path);
      }
      return { local: true, changedPaths, validation: lastValidation };
    }

    async validate() {
      const r = await this._req("POST", "/api/validate");
      return r.data;
    }

    async previewWithdrawal({ club, competicion, jornada_inicio }) {
      const r = await this._req("POST", "/api/preview-withdrawal", {
        club,
        competicion,
        jornada_inicio,
      });
      if (r.status !== 200) throw new Error(r.data.error || "Error previsualizando retirada.");
      return r.data;
    }

    async triggerLocalBuild() {
      const r = await this._req("POST", "/api/build");
      if (r.status !== 200) throw new Error(r.data.error || "Error en el build local.");
      return r.data;
    }
  }

  return {
    ConflictError,
    GitHubAdapter,
    LocalAdapter,
    decodeBase64Utf8,
  };
});
