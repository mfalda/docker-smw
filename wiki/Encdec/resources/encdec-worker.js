// Copy of js/encdec-worker.js for the MediaWiki extension: the only change is the import path
// (./pkg/ next to this file instead of ../pkg/). Copy pkg/ here after building it.
// Dedicated Web Worker for client-encdec v3:
// 1. Keeps the unlocked DEK strictly inside Worker closure memory (never in sessionStorage).
// 2. Runs Argon2id (64 MiB, 10 iters, 4 lanes) and batch decryption off the browser main thread,
//    preventing UI freezes on clinical workstations and tablets.
// 3. Holds the Mode 3 local index (js/local-index.js): rows are decrypted and searched here, so
//    the page only receives search results, never the DEK. Locking drops the index from memory.

import init, {
  openUserSlot,
  openSlot,
  encryptText,
  decryptText,
  searchTag,
  searchToken,
  normalizeSearch,
  encryptIndexBlob,
  decryptIndexBlob,
} from "./pkg/client_encdec.js";
import { LocalEncryptedIndex, saveIndexToIndexedDB, loadIndexFromIndexedDB } from "./local-index.js";

let initialized = false;
let sessionDek = null; // Held only in Worker heap memory; cleared on lock() or worker termination.
const indexes = new Map(); // Mode 3 indexes by name; plaintext entries, so cleared with the DEK.
const indexCrypto = { decryptText, normalizeSearch, encryptIndexBlob, decryptIndexBlob };

function getIndex(indexName = "patients_v3") {
  if (!indexes.has(indexName)) indexes.set(indexName, new LocalEncryptedIndex(indexCrypto, indexName));
  return indexes.get(indexName);
}

const indexInfo = (index) => ({ indexName: index.indexName, count: index.entries.size, lastSync: index.lastSync });

async function ensureInit() {
  if (!initialized) {
    await init();
    initialized = true;
  }
}

function requireDek() {
  if (!sessionDek) throw new Error("Session locked: call unlockUserSlot first");
  return sessionDek;
}

self.onmessage = async (event) => {
  const { id, op, payload } = event.data;
  try {
    await ensureInit();
    let result;
    switch (op) {
      case "unlockUserSlot": {
        const { password, userPepper, userId, privateSlot, wrappedDek } = payload;
        sessionDek = openUserSlot(password, userPepper, userId, privateSlot, wrappedDek);
        indexes.clear(); // an index built under another key must not survive
        result = { unlocked: true };
        break;
      }
      case "unlockLegacySlot": {
        const { password, secret, userId, slot } = payload;
        sessionDek = openSlot(password, secret, userId, slot);
        indexes.clear();
        result = { unlocked: true };
        break;
      }
      case "lock": {
        sessionDek = null;
        indexes.clear();
        result = { unlocked: false };
        break;
      }
      case "encryptField": {
        const { text, prefLen = 0, field, recordId, padBlock } = payload;
        result = encryptText(requireDek(), text, prefLen, field, recordId, padBlock);
        break;
      }
      case "decryptField": {
        const { ct, field, recordId } = payload;
        result = decryptText(requireDek(), ct, field, recordId);
        break;
      }
      case "decryptBatch": {
        // Decrypts an array of { ct, field, recordId } off the main thread (e.g. bucket results)
        const dek = requireDek();
        result = payload.items.map(({ ct, field, recordId }) =>
          decryptText(dek, ct, field, recordId)
        );
        break;
      }
      case "searchTag": {
        const { term, prefLen = 3, field, bits = 6 } = payload;
        result = searchTag(requireDek(), term, prefLen, field, bits);
        break;
      }
      case "searchToken": {
        const { prefix, prefLen = 3, field, maxChars = 0 } = payload;
        result = searchToken(requireDek(), prefix, prefLen, field, maxChars);
        break;
      }
      case "normalizeSearch": {
        result = normalizeSearch(payload.text);
        break;
      }
      case "encryptIndexBlob": {
        result = encryptIndexBlob(requireDek(), payload.plaintext, payload.indexName);
        break;
      }
      case "decryptIndexBlob": {
        result = decryptIndexBlob(requireDek(), payload.blob, payload.indexName);
        break;
      }
      // ---- Mode 3: local encrypted index, kept in this worker ----
      case "indexIngest": {
        // rows: [{ id, updatedAt, deleted?, fields: { field: "v3.." } }] from the sync endpoint
        const index = getIndex(payload.indexName);
        index.ingestEncryptedRows(requireDek(), payload.rows);
        result = indexInfo(index);
        break;
      }
      case "indexSearch": {
        // queries: { field: "text" }; mode: "prefix" | "substring"; returns [{ id, ...fields }]
        requireDek();
        const { indexName, queries, mode, limit } = payload;
        result = getIndex(indexName).search(queries, { mode, limit });
        break;
      }
      case "indexInfo": {
        result = indexInfo(getIndex(payload?.indexName));
        break;
      }
      case "indexExport": {
        // Encrypted blob (K_index): safe to hand to the page or to store anywhere.
        result = getIndex(payload?.indexName).exportEncryptedBlob(requireDek());
        break;
      }
      case "indexImport": {
        const index = getIndex(payload.indexName);
        index.importEncryptedBlob(requireDek(), payload.blob);
        result = indexInfo(index);
        break;
      }
      case "indexSave": {
        // IndexedDB is available in workers: the blob does not need to pass through the page.
        const { indexName, dbName = "client-encdec", key = indexName ?? "patients_v3" } = payload ?? {};
        const index = getIndex(indexName);
        await saveIndexToIndexedDB(dbName, key, index.exportEncryptedBlob(requireDek()));
        result = indexInfo(index);
        break;
      }
      case "indexLoad": {
        const { indexName, dbName = "client-encdec", key = indexName ?? "patients_v3" } = payload ?? {};
        const dek = requireDek();
        const blob = await loadIndexFromIndexedDB(dbName, key);
        const index = getIndex(indexName);
        if (blob) index.importEncryptedBlob(dek, blob);
        result = { loaded: Boolean(blob), ...indexInfo(index) };
        break;
      }
      case "indexDrop": {
        if (payload?.indexName) indexes.delete(payload.indexName);
        else indexes.clear();
        result = { dropped: true };
        break;
      }
      default:
        throw new Error(`Unsupported worker op: ${op}`);
    }
    self.postMessage({ id, ok: true, result });
  } catch (err) {
    self.postMessage({ id, ok: false, error: err?.message ?? String(err) });
  }
};
