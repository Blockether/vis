import { GATEWAY_PROTOCOL, MIN_GATEWAY_PROTOCOL } from '../../apps/vis-companion/src/lib/gateway-vocabulary.generated.ts';
import { gatewayRoutes } from '../../apps/vis-companion/src/lib/vis-sdk.ts';

export { gatewayRoutes, type GatewayTransport } from '../../apps/vis-companion/src/lib/vis-sdk.ts';
export type * from 'vis-sdk-ts/contract';

export class VisError extends Error {
  readonly status: number;

  constructor(status: number) {
    super('Vis gateway returned HTTP ' + status);
    this.status = status;
  }
}

/** For trusted gateway clients. A plugin view receives state and dispatch from its host. */
export function createVisClient({ url, token, fetch: transmit = globalThis.fetch }: {
  url: string;
  token?: string;
  fetch?: typeof globalThis.fetch;
}) {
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
    if (!response.ok) throw new VisError(response.status);
    return response.json();
  }
  return gatewayRoutes(send);
}
