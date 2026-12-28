/* Web Crypto PAT storage for zfudbalmk /admin/ (zero third-party dependencies).
 * Default: sessionStorage (tab-scoped, wiped on tab close).
 * Optional "Remember on this device": AES-256-GCM encrypted in localStorage using
 * PBKDF2-SHA256 (600,000 iterations) from a user passphrase.
 */

(function (root, factory) {
  const api = factory();
  if (typeof module === "object" && module.exports) {
    module.exports = api;
  } else {
    root.ZfAdminCrypto = api;
  }
})(typeof globalThis !== "undefined" ? globalThis : this, function () {
  "use strict";

  const SESSION_KEY = "zf_admin_pat_session_v1";
  const ENCRYPTED_KEY = "zf_admin_pat_enc_v1";
  const PBKDF2_ITERATIONS = 600000;

  function toBase64(bytes) {
    let bin = "";
    for (let i = 0; i < bytes.length; i += 1) {
      bin += String.fromCharCode(bytes[i]);
    }
    return btoa(bin);
  }

  function fromBase64(b64) {
    const bin = atob(b64);
    const out = new Uint8Array(bin.length);
    for (let i = 0; i < bin.length; i += 1) {
      out[i] = bin.charCodeAt(i);
    }
    return out;
  }

  async function deriveAesKey(passphrase, saltBytes) {
    const enc = new TextEncoder();
    const keyMaterial = await crypto.subtle.importKey(
      "raw",
      enc.encode(passphrase),
      "PBKDF2",
      false,
      ["deriveKey"]
    );
    return crypto.subtle.deriveKey(
      {
        name: "PBKDF2",
        salt: saltBytes,
        iterations: PBKDF2_ITERATIONS,
        hash: "SHA-256",
      },
      keyMaterial,
      { name: "AES-GCM", length: 256 },
      false,
      ["encrypt", "decrypt"]
    );
  }

  async function encryptToken(token, passphrase) {
    if (!passphrase || passphrase.length < 8) {
      throw new Error("La frase de paso debe tener al menos 8 caracteres.");
    }
    const salt = crypto.getRandomValues(new Uint8Array(16));
    const iv = crypto.getRandomValues(new Uint8Array(12));
    const key = await deriveAesKey(passphrase, salt);
    const pt = new TextEncoder().encode(token);
    const ct = new Uint8Array(await crypto.subtle.encrypt({ name: "AES-GCM", iv }, key, pt));
    return {
      v: 1,
      alg: "AES-GCM",
      kdf: "PBKDF2-SHA256",
      iterations: PBKDF2_ITERATIONS,
      salt: toBase64(salt),
      iv: toBase64(iv),
      ct: toBase64(ct),
    };
  }

  async function decryptToken(payload, passphrase) {
    if (!payload || payload.v !== 1 || !payload.salt || !payload.iv || !payload.ct) {
      throw new Error("Formato de token cifrado no válido.");
    }
    const salt = fromBase64(payload.salt);
    const iv = fromBase64(payload.iv);
    const ct = fromBase64(payload.ct);
    const key = await deriveAesKey(passphrase, salt);
    try {
      const pt = await crypto.subtle.decrypt({ name: "AES-GCM", iv }, key, ct);
      return new TextDecoder().decode(pt);
    } catch (_err) {
      throw new Error("Frase de paso incorrecta o datos corruptos.");
    }
  }

  function getSessionToken() {
    try {
      return sessionStorage.getItem(SESSION_KEY) || "";
    } catch (_err) {
      return "";
    }
  }

  function setSessionToken(token) {
    if (!token) {
      sessionStorage.removeItem(SESSION_KEY);
    } else {
      sessionStorage.setItem(SESSION_KEY, token);
    }
  }

  function hasRememberedToken() {
    try {
      return Boolean(localStorage.getItem(ENCRYPTED_KEY));
    } catch (_err) {
      return false;
    }
  }

  async function saveRememberedToken(token, passphrase) {
    const enc = await encryptToken(token, passphrase);
    localStorage.setItem(ENCRYPTED_KEY, JSON.stringify(enc));
    setSessionToken(token);
  }

  async function unlockRememberedToken(passphrase) {
    const raw = localStorage.getItem(ENCRYPTED_KEY);
    if (!raw) {
      throw new Error("No hay ningún token cifrado guardado en este dispositivo.");
    }
    const payload = JSON.parse(raw);
    const tok = await decryptToken(payload, passphrase);
    setSessionToken(tok);
    return tok;
  }

  function clearAllTokens() {
    try {
      sessionStorage.removeItem(SESSION_KEY);
    } catch (_err) {
      // ignore
    }
    try {
      localStorage.removeItem(ENCRYPTED_KEY);
    } catch (_err) {
      // ignore
    }
  }

  return {
    PBKDF2_ITERATIONS,
    encryptToken,
    decryptToken,
    getSessionToken,
    setSessionToken,
    hasRememberedToken,
    saveRememberedToken,
    unlockRememberedToken,
    clearAllTokens,
  };
});
