// Mode 3: Client-Cached Encrypted Search Index (zero query leakage on legacy SQL databases).
//
// Keeps the existing relational database untouched (with clear clinical columns for SQL
// statistics and physical DELETE for GDPR Art. 17). Sensitive identifiers are stored fully
// randomized (prefLen = 0) with recordId AAD binding. The browser incrementally fetches
// (record_id, enc_fields, updated_at), decrypts locally, searches 100% client-side with
// zero query leakage, and optionally persists the encrypted cache blob in IndexedDB under
// HKDF-derived subkey K_index.

export class LocalEncryptedIndex {
  /**
   * @param {object} cryptoApi - Object exposing { decryptText, normalizeSearch, encryptIndexBlob, decryptIndexBlob }
   * @param {string} indexName - Domain-separation name for authenticated cache blobs (e.g. "patients_v3")
   */
  constructor(cryptoApi, indexName = "patients_v3") {
    this.api = cryptoApi;
    this.indexName = indexName;
    /** @type {Map<string, { id: string, raw: Record<string, string>, norm: Record<string, string>, updatedAt: number }>} */
    this.entries = new Map();
    this.lastSync = 0;
  }

  /**
   * Ingests a batch of encrypted rows returned by the server sync endpoint:
   * [{ id, updatedAt, deleted?, fields: { firstname: "v3..", surname: "v3.." } }]
   */
  ingestEncryptedRows(dek, rows) {
    for (const row of rows) {
      if (row.updatedAt && row.updatedAt > this.lastSync) {
        this.lastSync = row.updatedAt;
      }
      if (row.deleted) {
        this.entries.delete(row.id);
        continue;
      }
      const raw = {};
      const norm = {};
      for (const [field, ct] of Object.entries(row.fields)) {
        const plain = this.api.decryptText(dek, ct, field, row.id);
        raw[field] = plain;
        norm[field] = this.api.normalizeSearch(plain);
      }
      this.entries.set(row.id, { id: row.id, raw, norm, updatedAt: row.updatedAt ?? 0 });
    }
  }

  /**
   * Executes a 100% client-side search (prefix or substring) across one or more fields.
   * Sends ZERO queries to the server.
   * @param {Record<string, string>} fieldQueries - e.g. { firstname: "Mar", surname: "Ros" }
   * @param {{ mode?: "prefix" | "substring", limit?: number }} [opts]
   */
  search(fieldQueries, opts = {}) {
    const mode = opts.mode ?? "prefix";
    const limit = opts.limit ?? 100;
    const normalizedQueries = Object.entries(fieldQueries)
      .map(([field, q]) => [field, this.api.normalizeSearch(q)])
      .filter(([, nq]) => nq.length > 0);

    const matches = [];
    for (const entry of this.entries.values()) {
      let ok = true;
      for (const [field, nq] of normalizedQueries) {
        const val = entry.norm[field] ?? "";
        if (mode === "prefix" ? !val.startsWith(nq) : !val.includes(nq)) {
          ok = false;
          break;
        }
      }
      if (ok) {
        matches.push({ id: entry.id, ...entry.raw });
        if (matches.length >= limit) break;
      }
    }
    return matches;
  }

  /** Serializes and encrypts the entire local index under K_index for IndexedDB storage. */
  exportEncryptedBlob(dek) {
    const payload = JSON.stringify({
      lastSync: this.lastSync,
      entries: Array.from(this.entries.values()),
    });
    return this.api.encryptIndexBlob(dek, payload, this.indexName);
  }

  /** Restores the local index from an authenticated encrypted blob previously saved in IndexedDB. */
  importEncryptedBlob(dek, blob) {
    const json = this.api.decryptIndexBlob(dek, blob, this.indexName);
    const parsed = JSON.parse(json);
    this.lastSync = parsed.lastSync ?? 0;
    this.entries.clear();
    for (const e of parsed.entries) {
      this.entries.set(e.id, e);
    }
  }
}

/** Thin IndexedDB persistence helper for browser deployments. */
export async function saveIndexToIndexedDB(dbName, key, encryptedBlob) {
  const db = await openIdb(dbName);
  return new Promise((resolve, reject) => {
    const tx = db.transaction("blobs", "readwrite");
    tx.objectStore("blobs").put(encryptedBlob, key);
    tx.oncomplete = () => resolve();
    tx.onerror = () => reject(tx.error);
  });
}

export async function loadIndexFromIndexedDB(dbName, key) {
  const db = await openIdb(dbName);
  return new Promise((resolve, reject) => {
    const tx = db.transaction("blobs", "readonly");
    const req = tx.objectStore("blobs").get(key);
    req.onsuccess = () => resolve(req.result ?? null);
    req.onerror = () => reject(req.error);
  });
}

function openIdb(dbName) {
  return new Promise((resolve, reject) => {
    const req = indexedDB.open(dbName, 1);
    req.onupgradeneeded = () => {
      if (!req.result.objectStoreNames.contains("blobs")) {
        req.result.createObjectStore("blobs");
      }
    };
    req.onsuccess = () => resolve(req.result);
    req.onerror = () => reject(req.error);
  });
}
