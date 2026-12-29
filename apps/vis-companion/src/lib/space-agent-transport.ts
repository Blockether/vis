// Disconnected: the host supplies one pinned exchange, never a URL from a frame.
import { boundFrame, spaceAgentWire, type AuthenticatedSpaceAgentChannel, type SpaceAgentSnapshot } from './space-agent';

type Channel = AuthenticatedSpaceAgentChannel;
type Action = 'ask' | 'read';
type Host = Pick<Channel, 'current' | 'subscribe'> & {
  login(): string | null;
  exchange(action: Action, request: RequestInit): Promise<Response>;
};

function refuse(): never { throw new Error('Unconfirmed Space operation.'); }

export async function bounded(response: Response, limit: number) {
  const reader = response.body?.getReader();
  const bytes = new Uint8Array(limit);
  let used = 0;
  if (reader) {
    try {
      for (;;) {
        const { done, value } = await reader.read();
        if (done) break;
        if (value.byteLength > limit - used) {
          await reader.cancel();
          return refuse();
        }
        bytes.set(value, used);
        used += value.byteLength;
      }
    } finally { reader.releaseLock(); }
  }
  return bytes.subarray(0, used);
}

// A refreshed login requires a new channel. Never use a retrying fetch here.
export function spaceAgentTransport(host: Host): Channel {
  const login = host.login() ?? refuse();
  if (!login || !/^Vis-Identity [0-9a-f]{64}\.[0-9a-f]{128}$/.test(login)) return refuse();
  const current = () => host.login() === login ? host.current() : null;
  const claimed = new Set<string>();
  async function post(action: Action, pin: SpaceAgentSnapshot, body: object, signal?: AbortSignal) {
    signal?.throwIfAborted();
    if (current() !== pin) return refuse();
    const response = await host.exchange(action, {
      method: 'POST', mode: 'same-origin', credentials: 'omit', redirect: 'error', cache: 'no-store',
      headers: { Authorization: login, 'Content-Type': 'application/json' }, body: JSON.stringify(body), signal,
    });
    if (response.status !== 200 || response.redirected || current() !== pin || signal?.aborted) {
      await response.body?.cancel();
      return refuse();
    }
    return response;
  }
  return {
    current, subscribe: listener => host.subscribe(listener),
    async ask(request, pin) {
      const { frame } = pin;
      if (boundFrame(pin)?.role !== 'member' || !spaceAgentWire.offer(frame) || !spaceAgentWire.ask(request) ||
          frame.scope !== request.scope || frame.space !== request.space || frame.agent !== request.agent ||
          frame.message !== request.message || claimed.has(request.scope) || current() !== pin) return refuse();
      claimed.add(request.scope);
      const response = await post('ask', pin, request);
      const data = await bounded(response, 1024);
      const reply: unknown = JSON.parse(new TextDecoder('utf-8', { fatal: true }).decode(data));
      if (current() !== pin || !spaceAgentWire.accepted(reply) || reply.scope !== request.scope ||
          reply.space !== request.space) return refuse();
      return reply;
    },
    async read(message, index, pin, signal) {
      if (!boundFrame(pin)) return refuse();
      const rows = pin.entries?.filter(row => spaceAgentWire.entry(row) && row.id === message && row.agent === pin.binding.agent);
      const file = rows?.length === 1 && spaceAgentWire.entry(rows[0]) ? rows[0].files?.[index] : undefined;
      if (!file || !Number.isSafeInteger(index)) return refuse();
      const response = await post('read', pin, { message, index }, signal);
      const bytes = await bounded(response, file.size);
      signal.throwIfAborted();
      if (current() !== pin || bytes.byteLength !== file.size || response.headers.get('Content-Type') !== file.media_type) return refuse();
      return new Blob([bytes], { type: file.media_type });
    },
  };
}
