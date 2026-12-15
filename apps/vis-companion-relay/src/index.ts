/** Request-scoped Worker I/O. Rust owns routing, grants, quotas and delivery. */
import { initSync, Worker } from '../wasm/vis_relay_worker.js';
import module from '../wasm/vis_relay_worker_bg.wasm';
import type { Deps, Env } from './types';

initSync({ module });
const worker = new Worker();
const defaults: Deps = { now: Date.now, fetch: (...args) => fetch(...args) };

// Cancel at the first excess chunk. Never buffer a full unauthenticated upload.
async function read(request: Request, limit: number) {
  const reader = request.body?.getReader();
  if (!reader) return new Uint8Array();
  const bytes = new Uint8Array(limit);
  let offset = 0;
  for (;;) {
    const { done, value } = await reader.read();
    if (done) return bytes.subarray(0, offset);
    if (value.byteLength > limit - offset) {
      await reader.cancel();
      return null;
    }
    bytes.set(value, offset);
    offset += value.byteLength;
  }
}

export async function handle(
  request: Request,
  env: Env,
  deps = defaults,
  instance = worker,
): Promise<Response> {
  const {
    MINT_LIMIT: Mint,
    PUSH_ADDRESS_LIMIT: Address,
    PUSH_DEVICE_LIMIT: Device,
    ...config
  } = env;
  const limits = { Mint, Address, Device };
  const url = new URL(request.url);
  const headers = request.headers;
  const input = {
    method: request.method,
    path: url.pathname,
    origin: url.origin,
    now: deps.now(),
    address: headers.get('cf-connecting-ip') ?? headers.get('x-forwarded-for') ?? 'anon',
    authorization: headers.get('authorization') ?? '',
    length: Number(headers.get('content-length')) || null,
  };
  const allow = async (input: string) => {
    const [name, key]: [keyof typeof limits, string] = JSON.parse(input);
    return (await limits[name].limit({ key })).success;
  };
  const post = async (input: string) => {
    const { url, headers, body } = JSON.parse(input);
    const response = await deps.fetch(url, {
      method: 'POST',
      headers,
      body,
      redirect: 'manual',
      signal: AbortSignal.timeout(10_000),
    });
    return JSON.stringify([response.status, await response.text()]);
  };
  const delay = (ms: number) => new Promise<void>((resolve) => setTimeout(resolve, ms));
  const raw = await instance.handle(
    JSON.stringify([input, config]),
    (limit: number) => read(request, limit),
    allow,
    post,
    delay,
  );
  const reply = JSON.parse(raw);
  return new Response(reply.status === 204 ? null : JSON.stringify(reply.body), {
    status: reply.status,
    headers: reply.headers,
  });
}

export default { fetch: (request: Request, env: Env) => handle(request, env) };
