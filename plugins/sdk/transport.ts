import { GATEWAY_PROTOCOL, MIN_GATEWAY_PROTOCOL } from '../../apps/vis-companion/src/lib/gateway-vocabulary.generated.ts';
import { gatewayRoutes } from '../../apps/vis-companion/src/lib/vis-sdk.ts';

import type { ErrorResponse } from '../../apps/vis-companion/src/lib/wire.generated.ts';
import type { ClientOptions } from './client.generated.ts';

export class VisError extends Error {
  readonly status: number;

  readonly code: string;

  constructor(status: number, code = 'http_error', message?: string) {
    super(message || 'Vis gateway returned HTTP ' + status);
    this.code = code;
    this.status = status;
  }
}

async function failure(response: Response, token?: string) {
  const { status } = response;
  const safe = (value: unknown): value is string =>
    typeof value === 'string' && !/[\p{C}\p{Zl}\p{Zp}]/u.test(value) && !(token && value.includes(token));
  try {
    const { error }: ErrorResponse = await response.json();
    if (safe(error.type)) {
      return new VisError(status, error.type,
        error.is_public === true && safe(error.message) ? error.message : undefined);
    }
  } catch {
    // A proxy can return an HTML error page.
  }
  return new VisError(status);
}

/** For trusted gateway clients. A plugin view receives state and dispatch from its host. */
export function connect({ url, token, session, fetch: transmit = globalThis.fetch }: ClientOptions) {
  const base = new URL(url);
  if (!['http:', 'https:'].includes(base.protocol) || base.username || base.password || base.search || base.hash) {
    throw new TypeError('Expected an HTTP(S) gateway URL.');
  }
  const prefix = base.href.replace(/\/+$/, '');
  async function send<T>(method: string, path: string, body?: unknown, signal?: AbortSignal): Promise<T> {
    const headers = new Headers({
      Accept: 'application/json',
      'X-Vis-Protocol': String(GATEWAY_PROTOCOL),
      'X-Vis-Min-Gateway-Protocol': String(MIN_GATEWAY_PROTOCOL),
      'X-Vis-Client': 'vis-sdk-ts',
    });
    if (token) headers.set('Authorization', 'Bearer ' + token);
    if (body !== undefined) headers.set('Content-Type', 'application/json');
    const response = await transmit(prefix + path, {
      method, headers, signal, redirect: 'error', credentials: 'omit',
      body: body === undefined ? undefined : JSON.stringify(body),
    });
    if (!response.ok) throw await failure(response, token);
    return response.json();
  }
  return gatewayRoutes(send, { session });
}
