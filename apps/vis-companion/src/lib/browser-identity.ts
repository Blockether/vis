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

function access(record?: Wrapped & { human?: Wrapped }): Promise<unknown> {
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

function parameters(iv: Wrapped['iv'], role: 'client' | 'human') {
  if (!globalThis.isSecureContext || location.origin === 'null') throw new Error('Secure origin required');
  const additionalData = new TextEncoder().encode(`vis:${role}:${location.origin}`);
  return { name: 'AES-GCM', iv, additionalData };
}

function validEvidence(value: unknown): value is Wrapped['evidence'] {
  return value instanceof Uint8Array && value.length > 0 && value.length <= 65536;
}

type Role = 'client' | 'human';

async function wrap(backend: ClientBackend, role: Role): Promise<Wrapped> {
  const iv = crypto.getRandomValues(new Uint8Array(12));
  const params = parameters(iv, role);
  const key = await crypto.subtle.generateKey({ name: 'AES-GCM', length: 256 }, false, ['encrypt', 'decrypt']);
  const seeds = crypto.getRandomValues(new Uint8Array(64));
  try {
    const evidence = backend.create(seeds);
    if (!validEvidence(evidence) || !backend.verify(seeds, evidence)) throw new Error('Invalid identity');
    const ciphertext = await crypto.subtle.encrypt(params, key, seeds);
    return { key, iv, ciphertext, evidence };
  } finally {
    seeds.fill(0);
  }
}

async function useKey<T>(row: unknown, role: Role, backend: ClientBackend,
  use: (seeds: Uint8Array, evidence: Wrapped['evidence']) => T): Promise<T> {
  const { key, iv, ciphertext, evidence } = row as Partial<Wrapped>;
  if (!(key instanceof CryptoKey) || key.extractable || key.type !== 'secret' ||
      key.algorithm.name !== 'AES-GCM' || (key.algorithm as AesKeyAlgorithm).length !== 256 ||
      !(iv instanceof Uint8Array) || iv.length !== 12 || !validEvidence(evidence) ||
      !(ciphertext instanceof ArrayBuffer) || ciphertext.byteLength !== 80) throw new Error('Invalid stored client');
  const seeds = new Uint8Array(await crypto.subtle.decrypt(parameters(iv, role), key, ciphertext));
  try {
    if (!backend.verify(seeds, evidence)) throw new Error('Client proof mismatch');
    return use(seeds, evidence);
  } finally {
    seeds.fill(0);
  }
}

export async function enrollClient(backend: ClientBackend): Promise<Uint8Array> {
  const client = await wrap(backend, 'client');
  await access(client);
  return client.evidence;
}

export async function loadClient(backend: ClientBackend): Promise<Uint8Array | null> {
  const row = await access();
  return row === undefined ? null : useKey(row, 'client', backend, (_, evidence) => evidence);
}

/** The key of a device that belongs to a person elsewhere. Never touch a local person. */
export async function deviceClient(backend: ClientBackend): Promise<void> {
  const row = await access();
  if ((row as { human?: Wrapped } | undefined)?.human) throw new Error('This browser already belongs to a person');
  if (row === undefined) await enrollClient(backend);
}

/** Drop the key of a device that nobody approved. A row with a person always stays. */
export function forgetDevice(): Promise<void> {
  return new Promise((resolve, reject) => {
    const request = indexedDB.open(database, 1);
    request.onupgradeneeded = () => request.result.createObjectStore(table);
    request.onerror = () => reject(new Error('Client storage unavailable'));
    request.onsuccess = () => {
      const db = request.result;
      const tx = db.transaction(table, 'readwrite');
      const store = tx.objectStore(table);
      const found = store.get(slot);
      found.onsuccess = () => {
        const row = found.result as { human?: Wrapped } | undefined;
        if (row && !row.human) store.delete(slot);
      };
      tx.oncomplete = () => resolve();
      tx.onabort = () => reject(new Error('Client storage transaction failed'));
      db.close();
    };
  });
}

/** The public evidence of the local person, or null without one. */
export async function loadPerson(backend: ClientBackend): Promise<Uint8Array | null> {
  const person = (await access() as { human?: Wrapped } | undefined)?.human;
  return person ? useKey(person, 'human', backend, (_, evidence) => evidence.slice()) : null;
}

export interface LocalSigner extends ClientBackend {
  sign(seeds: Uint8Array, evidence: Uint8Array, document: Uint8Array): Uint8Array;
}

// Reopen only the person that signed the application. Never create a key here.
export async function signLocalView(backend: LocalSigner, expected: Uint8Array, view: Uint8Array) {
  const row = await access();
  const owner = (row as { human?: Wrapped } | undefined)?.human;
  if (!owner) throw new Error('Missing local person');
  return useKey(owner, 'human', backend, (seeds, evidence) => {
    if (expected.length !== evidence.length || expected.some((x, i) => evidence[i] !== x)) throw new Error('Identity changed');
    return backend.sign(seeds, evidence, view);
  });
}

// Authentication never creates or repairs a pair, and never signs with the human key.
// The challenge gets null for the person when this device has only its own key.
export async function storedClientProof(client: LocalSigner, human: LocalSigner,
  challenge: (client: Uint8Array, human: Uint8Array | null) => Promise<Uint8Array>) {
  const row = await access();
  if (row === undefined) throw new Error('Missing local client');
  const owner = (row as { human?: Wrapped }).human;
  const humanEvidence = owner ? await useKey(owner, 'human', human, (_, evidence) => evidence.slice()) : null;
  const clientEvidence = await useKey(row, 'client', client, (_, evidence) => evidence.slice());
  // Reopen only after checking the challenge, in case another tab cleared the pair.
  const { document, current } = await challenge(clientEvidence, humanEvidence)
    .then(async document => ({ document, current: await access() }));
  const person = (current as { human?: Wrapped } | undefined)?.human;
  const isSame = humanEvidence && person
    ? person.evidence instanceof Uint8Array && humanEvidence.length === person.evidence.length &&
      humanEvidence.every((x, i) => person.evidence[i] === x)
    : !humanEvidence && !person;
  if (current === undefined || !isSame) throw new Error('Local person changed');
  return useKey(current, 'client', client, (seeds, evidence) => {
    if (clientEvidence.length !== evidence.length || clientEvidence.some((x, i) => evidence[i] !== x)) throw new Error('Device changed');
    return client.sign(seeds, evidence, document);
  });
}

// Fresh person only. Never upgrade a client-only row or replace a missing half.
// A retry reopens the same two identities. No secrets live across a peer call.
export async function localPair(client: LocalSigner, human: LocalSigner, expected?: Uint8Array | null) {
  let row = await access();
  if (expected !== undefined && Boolean(expected) !== (row !== undefined)) throw new Error('Identity changed');
  if (row === undefined) {
    await access({ ...await wrap(client, 'client'), human: await wrap(human, 'human') });
    row = await access();
  }
  const person = (row as { human?: Wrapped }).human;
  if (!person) throw new Error('Missing local person');
  // Decrypt one identity at a time; wipe its seeds before opening the other.
  const { clientEvidence, humanEvidence } = await useKey(row, 'client', client, (_, bytes) => bytes)
    .then(clientEvidence => useKey(person, 'human', human, (_, humanEvidence) => ({ clientEvidence, humanEvidence })));
  if (expected && (expected.length !== humanEvidence.length || expected.some((x, i) => humanEvidence[i] !== x))) {
    throw new Error('Identity changed');
  }
  return {
    clientEvidence: clientEvidence.slice(), humanEvidence: humanEvidence.slice(),
    async sign(document: Uint8Array) {
      const current = await access();
      const owner = (current as { human?: Wrapped }).human;
      if (!owner) throw new Error('Missing local person');
      const sign = (backend: LocalSigner, expected: Uint8Array) => (seeds: Uint8Array, evidence: Uint8Array) => {
        if (expected.length !== evidence.length || expected.some((x, i) => evidence[i] !== x)) throw new Error('Identity changed');
        return backend.sign(seeds, evidence, document);
      };
      return useKey(owner, 'human', human, sign(human, humanEvidence)).then(async humanProof => {
        const clientProof = await useKey(current, 'client', client, sign(client, clientEvidence));
        return { humanProof, clientProof };
      });
    },
  };
}
