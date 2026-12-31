import { vi } from 'vitest';

export const credential = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;

export function signedTab() {
  // Another tab supplies a current login. Exercise the real transport without enrollment keys.
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer: credential, since: Date.now(), generation: 0 } }));
    }
  });
  return { identitySigner: () => new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])) };
}
