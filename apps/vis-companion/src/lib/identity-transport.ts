// Signs the requests of the ordinary client to the gateway that serves this page.
/** Names the gateway that this browser joined. */
export const PIN = 'vis.identity.gateway';
/** How long a refused login stands. The owner can approve this browser at any time. */
const REFUSED_MS = 5_000;
/** A signer that does not arrive must not hold every request. */
const SIGNER_MS = 20_000;

let refusedAt = -Infinity;
let signer: Promise<WebAssembly.Module> | null = null;

/** The person that joined in this browser. Each join makes a new one. */
export const READER = 'vis.identity.reader';

/**
 * Who signs in at `base`, or null when this browser does not. The login never goes to
 * another address. Saved copies carry this name, so no person sees those of another.
 */
export function readerAt(base: string): string | null {
  if (typeof location === 'undefined' || typeof localStorage === 'undefined' || base !== location.origin) return null;
  const pin = localStorage.getItem(PIN);
  return pin && `${pin}.${localStorage.getItem(READER) ?? ''}`;
}

/** How this browser joined: as the `owner` or as a `member`. */
export const ROLE = 'vis.identity.role';

/** Whether the person who signs in at `base` is a guest there. The gateway decides about the rights. */
export function isMemberAt(base: string): boolean {
  return readerAt(base) !== null && localStorage.getItem(ROLE) === 'member';
}

/** Names the saved copies of the person that signs in at `base`. */
export function scopeAt(base: string): string {
  const reader = readerAt(base);
  return reader === null ? base : `${base}#${reader}`;
}

/** The result of `work`, or the reason of `signal` when that comes first. */
export function within<T>(work: Promise<T>, signal?: AbortSignal | null): Promise<T> {
  if (!signal) return work;
  return new Promise((resolve, reject) => {
    const stop = () => reject(signal.reason);
    if (signal.aborted) stop();
    signal.addEventListener('abort', stop, { once: true });
    work.then(resolve, reject).finally(() => signal.removeEventListener('abort', stop));
  });
}

export class LoginUnavailable extends Error {}

/** The credential of this browser, or null when the gateway does not accept it. */
export async function identityLogin(refused: string | null = null, confirmedEnded = false): Promise<string | null> {
  if (performance.now() - refusedAt < REFUSED_MS) return null;
  // The signer loads only in a browser that joined a gateway.
  const [{ sharedLogin }, { loadSigner }] = await Promise.all([import('./identity-client'), import('./identity-attach')]);
  try {
    // Only a failed load invalidates the module. Renewal uses the same signer.
    signer ??= within(loadSigner(), AbortSignal.timeout(SIGNER_MS)).catch((error: unknown) => {
      signer = null;
      throw error;
    });
    return await sharedLogin(await signer, refused, confirmedEnded);
  } catch (error) {
    // A lost connection says nothing about the login.
    if (error instanceof TypeError || error instanceof DOMException || error instanceof LoginUnavailable) throw error;
    refusedAt = performance.now();
    return null;
  }
}

/** `fetch` with the login. Private routes need a probe to distinguish an ended login from a denial. */
export async function signedFetch(
  url: string, init: RequestInit, access: 'ordinary' | 'private' = 'ordinary', onRefusal?: () => void,
  replayRead = /^(GET|HEAD)$/i.test(init.method ?? 'GET'),
): Promise<Response> {
  const send = (login: string) => {
    init.signal?.throwIfAborted();
    const headers = new Headers(init.headers);
    headers.set('Authorization', login);
    // The cache of the browser does not know who asks.
    return fetch(url, { ...init, headers, cache: 'no-store', redirect: 'error' });
  };
  const login = await within(identityLogin(), init.signal);
  if (!login?.startsWith('Vis-Identity ')) {
    onRefusal?.();
    return new Response(null, { status: 401 });
  }
  const response = await send(login);
  // A later probe or renewal may fail offline. Do not lose the original refusal.
  if (response.status === 401 || response.status === 403) onRefusal?.();
  const privateRefusal = access === 'private' && response.status === 403;
  if (response.status !== 401 && !privateRefusal) return response;
  async function recover(bearer: string) {
    if (privateRefusal) {
      const { isIdentityLoginLive } = await import('./identity-client');
      if (await isIdentityLoginLive(bearer, init.signal ?? undefined)) return bearer;
    }
    return within(identityLogin(bearer, privateRefusal), init.signal);
  }
  if (!replayRead) {
    // Repair the login for the next operation, never resend this write.
    await recover(login).catch(() => {});
    return response;
  }
  const next = await recover(login);
  if (next === login || (!next && !privateRefusal)) return response;
  response.body?.cancel().catch(() => {});
  return next ? send(next) : new Response(null, { status: 401 });
}
