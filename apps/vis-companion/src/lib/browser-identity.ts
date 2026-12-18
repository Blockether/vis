// Local client only. Same-origin scripts can use the wrapping key; this is not
// XSS protection. Clearing site data removes both keys. There is no recovery
// kit here: explicitly enroll a new client and revoke the old one at the gateway.
const database = 'vis-browser-identity';
const table = 'clients';
const slot = 'local';

// A trusted synchronous backend creates public enrollment evidence or checks
// that the stored seeds still match it. Neither call may retain the seed buffer.
export interface ClientBackend {
  create(seeds: Uint8Array): Uint8Array<ArrayBuffer>;
  verify(seeds: Uint8Array, evidence: Uint8Array): boolean;
}

interface Wrapped {
  key: CryptoKey;
  iv: Uint8Array<ArrayBuffer>;
  ciphertext: ArrayBuffer;
  evidence: Uint8Array<ArrayBuffer>;
}

function access(record?: Wrapped): Promise<unknown> {
  return new Promise((resolve, reject) => {
    const request = indexedDB.open(database, 1);
    request.onupgradeneeded = () => request.result.createObjectStore(table);
    request.onerror = () => reject(new Error('Client storage unavailable'));
    request.onsuccess = () => {
      const db = request.result;
      try {
        const tx = db.transaction(table, record ? 'readwrite' : 'readonly');
        const store = tx.objectStore(table);
        const op = record ? store.add(record, slot) : store.get(slot);
        tx.oncomplete = () => resolve(op.result);
        tx.onabort = () => reject(new Error('Client storage transaction failed'));
      } catch (error) {
        reject(error);
      } finally {
        db.close();
      }
    };
  });
}

function parameters(iv: Wrapped['iv']) {
  if (!globalThis.isSecureContext || location.origin === 'null') throw new Error('Secure origin required');
  const additionalData = new TextEncoder().encode(`vis:client:${location.origin}`);
  return { name: 'AES-GCM', iv, additionalData };
}

function validEvidence(value: unknown): value is Wrapped['evidence'] {
  return value instanceof Uint8Array && value.length > 0 && value.length <= 65536;
}

export async function enrollClient(backend: ClientBackend): Promise<Uint8Array> {
  const iv = crypto.getRandomValues(new Uint8Array(12));
  const params = parameters(iv);
  const key = await crypto.subtle.generateKey({ name: 'AES-GCM', length: 256 }, false, ['encrypt', 'decrypt']);
  const seeds = crypto.getRandomValues(new Uint8Array(64));
  try {
    const evidence = backend.create(seeds);
    if (!validEvidence(evidence) || !backend.verify(seeds, evidence)) throw new Error('Invalid client');
    const ciphertext = await crypto.subtle.encrypt(params, key, seeds);
    await access({ key, iv, ciphertext, evidence });
    return evidence;
  } finally {
    seeds.fill(0);
  }
}

export async function loadClient(backend: ClientBackend): Promise<Uint8Array | null> {
  const row = await access();
  if (row === undefined) return null;
  const { key, iv, ciphertext, evidence } = row as Partial<Wrapped>;
  if (!(key instanceof CryptoKey) || key.extractable || key.type !== 'secret' ||
      key.algorithm.name !== 'AES-GCM' || (key.algorithm as AesKeyAlgorithm).length !== 256 ||
      !(iv instanceof Uint8Array) || iv.length !== 12 || !validEvidence(evidence) ||
      !(ciphertext instanceof ArrayBuffer) || ciphertext.byteLength !== 80) throw new Error('Invalid stored client');
  const seeds = new Uint8Array(await crypto.subtle.decrypt(parameters(iv), key, ciphertext));
  try {
    if (!backend.verify(seeds, evidence)) throw new Error('Client proof mismatch');
    return evidence;
  } finally {
    seeds.fill(0);
  }
}
