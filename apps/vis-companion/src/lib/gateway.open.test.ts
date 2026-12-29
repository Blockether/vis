// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { skipWaits } from '../test-clock';
import { gatewayCall, mockGateway, reply } from '../test-gateway';

import { GatewayClient } from './gateway';
import { formatCost, turnUsage } from './usage';
import type { SseEvent } from './types';
import { sseEvent } from '../test-events';

const session = { id: 'opened', status: 'idle' };
const floor = { epoch: 'open-epoch', cursor: 15 };
const event: SseEvent = sseEvent('session.attached', { reset: true, epoch: floor.epoch, seq: 14 });
const url = 'http://open-test.example';
const json = (body: unknown) => new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } });

afterEach(() => vi.unstubAllGlobals());

it('reads session and global composer controls with one request', async () => {
  const toggle = { id: 'reasoning_level', type: 'choice', value: 'high' };
  const global = { id: 'simplified_thinking_modes', type: 'boolean', enabled: false };
  const gateway = mockGateway({ settings: { items: {
    reasoning_level: { setting: toggle },
    codex_fast_mode: { status: 404, error: { type: 'not-found' } },
    simplified_thinking_modes: { setting: global },
  } } });
  const client = new GatewayClient({ url });
  const target = { scope: 'session', target_id: session.id } as const;
  expect(await client.settingsItems(['reasoning_level', 'codex_fast_mode'], ['simplified_thinking_modes'], target))
    .toEqual({ reasoning_level: toggle, simplified_thinking_modes: global });
  expect(gateway.calls.map(({ route, query }) => ({ route, query }))).toEqual([{ route: 'settings', query: {
    ids: 'reasoning_level,codex_fast_mode', global_ids: 'simplified_thinking_modes', scope: 'session', target_id: session.id,
  } }]);
  expect(client.cachedSetting(global.id)).toEqual(global);
  expect(client.cachedSetting(toggle.id, target)).toEqual(toggle);
});

it('shares one cold response between the screen and both view consumers', async () => {
  const gateway = mockGateway({ session: { ...session, attach: floor, queued_turns: [],
    transcript: { turns: [], offset: 0, total: 0 }, live_views: { views: [] }, input_views: { requests: [] },
    model_settings: { model: null, default: { model: 'default' } },
  } });
  const client = new GatewayClient({ url });
  const signal = new AbortController().signal;
  const [opened, live, input] = await Promise.all([
    client.sessionOpen(session.id, event, signal),
    client.sessionOpen(session.id, event, signal).then((row) => row.liveViews),
    client.sessionOpen(session.id, event, signal).then((row) => row.inputViews),
  ]);
  expect(opened.attach).toEqual(floor);
  expect(opened.session.id).toBe(session.id);
  expect(live).toEqual([]);
  expect(input).toEqual([]);
  expect(gateway.calls).toMatchObject([{ route: 'session', params: { sid: 'opened' }, query: {
    limit: '2', attachments: 'descriptors', include: 'queued,transcript,live_views,input_views,model',
  } }]);
});

const snapshot = { ...session, attach: floor, queued_turns: [], transcript: { turns: [], offset: 0, total: 0 },
  live_views: { views: [] }, input_views: { requests: [] }, model_settings: { model: null, default: null } };

// Regression, user report (paraphrased: a clicked session sometimes does not load): the only
// read of a session waited for the attach, which waited for the live stream.
describe('the read of a session that its reader opens', () => {
  it('starts at once and is the answer of the attach too', async () => {
    const gateway = mockGateway({ session: snapshot });
    const client = new GatewayClient({ url });
    const { signal } = new AbortController();
    const opened = await client.openSession(session.id, signal);
    const consumers = [1, 2, 3].map(() => client.sessionOpen(session.id, event, signal));
    expect((await Promise.all(consumers)).every((answer) => answer === opened)).toBe(true);
    expect(gateway.calls).toHaveLength(1);
    // Attach ids start again on a new stream, so an equal event later asks for the state of its own time.
    await client.sessionOpen(session.id, event, signal);
    await client.sessionOpen(session.id, event, signal);
    expect(gateway.calls).toHaveLength(3);
  });

  // A press comes about 0.1 s before its click. The gateway answers in that time.
  it('starts with the press on its row, and the click takes the answer', async () => {
    const gateway = mockGateway({ session: snapshot });
    const client = new GatewayClient({ url });
    const { signal } = new AbortController();
    client.pressSession(session.id);
    await vi.waitFor(() => expect(client.holdsTranscript(session.id)).toBe(true));
    const opened = await client.openSession(session.id, signal);
    expect(await client.sessionOpen(session.id, event, signal)).toBe(opened);
    expect(gateway.calls).toHaveLength(1);
  });

  it('tells the screen about failures of a read that the press started', async () => {
    skipWaits();
    let failures = 3;
    mockGateway({ session: () => failures-- > 0 ? reply(503) : snapshot });
    const client = new GatewayClient({ url });
    client.pressSession(session.id);
    const onFailure = vi.fn();
    await client.openSession(session.id, new AbortController().signal, onFailure);
    expect(onFailure).toHaveBeenCalledTimes(3);
  });

  it('ends when the press becomes a scroll', async () => {
    const signals: AbortSignal[] = [];
    vi.stubGlobal('fetch', vi.fn((_url: string, init: RequestInit) => {
      signals.push(init.signal!);
      return new Promise<Response>(() => {});
    }));
    const client = new GatewayClient({ url });
    const end = client.pressSession(session.id);
    await vi.waitFor(() => expect(signals).toHaveLength(1));
    end();
    expect(signals[0]!.aborted).toBe(true);
  });

  it('does not keep the answer of a press that opened nothing', async () => {
    vi.useFakeTimers();
    try {
      const gateway = mockGateway({ session: snapshot });
      const client = new GatewayClient({ url });
      client.pressSession(session.id);
      await vi.advanceTimersByTimeAsync(10_001);
      await client.openSession(session.id, new AbortController().signal);
      expect(gateway.calls).toHaveLength(2);
    } finally {
      vi.useRealTimers();
    }
  });

  it('tries again at once when the attach comes between two tries', async () => {
    vi.useFakeTimers();
    try {
      let isDown = true;
      mockGateway({ session: () => isDown ? reply(503) : snapshot });
      const client = new GatewayClient({ url });
      const { signal } = new AbortController();
      const click = client.openSession(session.id, signal);
      await vi.advanceTimersByTimeAsync(3_000);
      isDown = false;
      const attach = client.sessionOpen(session.id, event, signal);
      await vi.advanceTimersByTimeAsync(0);
      expect(await attach).toBe(await click);
    } finally {
      vi.useRealTimers();
    }
  });

  // After a change of network the headers can be in while the rest never comes.
  it('reads again when the answer stops in the middle', async () => {
    vi.useFakeTimers();
    try {
      let calls = 0;
      vi.stubGlobal('fetch', vi.fn(async () => {
        calls += 1;
        return calls > 1 ? json(snapshot) : new Response(new ReadableStream<Uint8Array>({
          start: (part) => part.enqueue(new TextEncoder().encode('{"id":')),
        }) as BodyInit);
      }));
      const opened = new GatewayClient({ url }).openSession(session.id, new AbortController().signal);
      await vi.advanceTimersByTimeAsync(4_900);
      expect(calls).toBe(1);
      await vi.advanceTimersByTimeAsync(600);
      expect((await opened).session.id).toBe(session.id);
      expect(calls).toBe(2);
    } finally {
      vi.useRealTimers();
    }
  });

  it.each([
    ['an event came in between', floor.epoch, floor.cursor + 1],
    ['the gateway started again', 'next-epoch', floor.cursor],
  ])('reads again when %s', async (_name, nextEpoch, seq) => {
    let epoch = floor.epoch;
    const gateway = mockGateway({ session: () => ({ ...snapshot, attach: { ...floor, epoch } }) });
    const client = new GatewayClient({ url });
    const { signal } = new AbortController();
    const opened = await client.openSession(session.id, signal);
    epoch = nextEpoch;
    expect(await client.sessionOpen(session.id, { ...event, epoch, seq }, signal)).not.toBe(opened);
    expect(gateway.calls).toHaveLength(2);
  });

  it('goes on until the gateway answers', async () => {
    skipWaits();
    let failures = 8;
    mockGateway({ session: () => failures-- > 0 ? reply(503) : snapshot });
    const onFailure = vi.fn();
    const opened = await new GatewayClient({ url }).openSession(session.id, new AbortController().signal, onFailure);
    expect(opened.session.id).toBe(session.id);
    expect(onFailure).toHaveBeenCalledTimes(8);
  });

  // Another read has no second try of its own, so it keeps the limit of the whole request.
  it('waits longer in the middle of any other answer', async () => {
    vi.useFakeTimers();
    try {
      let end!: () => void;
      vi.stubGlobal('fetch', vi.fn(async () => new Response(new ReadableStream<Uint8Array>({
        start: (part) => {
          part.enqueue(new TextEncoder().encode('{"revisions":[],'));
          end = () => { part.enqueue(new TextEncoder().encode('"steps":[]}')); part.close(); };
        },
      }) as BodyInit)));
      const steps = new GatewayClient({ url }).turnSteps(session.id, 't1', undefined, true);
      await vi.advanceTimersByTimeAsync(7_000);
      end();
      await vi.advanceTimersByTimeAsync(0);
      expect(await steps).toEqual([]);
      expect(fetch).toHaveBeenCalledTimes(1);
    } finally {
      vi.useRealTimers();
    }
  });

  // The attach works, so a proxy or an update refused its read. Nothing else asks again.
  it('reads an attach again after one refusal', async () => {
    skipWaits();
    let isRefused = true;
    const gateway = mockGateway({ session: () => {
      if (!isRefused) return snapshot;
      isRefused = false;
      return reply(403);
    } });
    const opened = await new GatewayClient({ url }).sessionOpen(session.id, event, new AbortController().signal);
    expect(opened.session.id).toBe(session.id);
    expect(gateway.calls).toHaveLength(2);
  });

  it('does not take an empty list from the time before the first turn for the turns', async () => {
    let turnCount = 0;
    mockGateway({ session: () => ({ ...snapshot, turn_count: turnCount }) });
    const client = new GatewayClient({ url: 'http://empty-list.example' });
    expect(client.holdsTranscript(session.id)).toBe(false);
    await client.openSession(session.id, new AbortController().signal);
    expect(client.holdsTranscript(session.id)).toBe(true);
    turnCount = 2;
    await client.session(session.id);
    expect(client.holdsTranscript(session.id)).toBe(false);
  });

  it('stops at a refusal', async () => {
    const gateway = mockGateway({ session: reply(404) });
    await expect(new GatewayClient({ url }).openSession(session.id, new AbortController().signal))
      .rejects.toMatchObject({ status: 404 });
    expect(gateway.calls).toHaveLength(1);
  });

  // The reads of sessions that the reader left held all request slots for 30 s.
  it('ends when its last reader leaves', async () => {
    const signals: AbortSignal[] = [];
    vi.stubGlobal('fetch', vi.fn((_input: string, init: RequestInit) => {
      signals.push(init.signal!);
      return new Promise<Response>(() => {});
    }));
    const client = new GatewayClient({ url });
    const [first, second] = [new AbortController(), new AbortController()];
    const reads = [
      client.sessionOpen(session.id, event, first.signal), client.sessionOpen(session.id, event, second.signal),
    ].map((read) => read.catch(() => 'left'));
    first.abort();
    expect(await reads[0]).toBe('left');
    expect(signals.map(({ aborted }) => aborted)).toEqual([false]);
    second.abort();
    expect(await reads[1]).toBe('left');
    expect(signals.map(({ aborted }) => aborted)).toEqual([true]);
  });
});

it('does not restore an archive flag from a cold read that crossed an unarchive', async () => {
  const sid = 'archive-race';
  const archived = { ...session, id: sid, archived_at: 20 };
  let finish!: (response: Response) => void;
  const pending = new Promise<Response>((resolve) => { finish = resolve; });
  const fetcher = vi.fn(async (_input: string, init?: RequestInit) => {
    if (init?.method !== 'PATCH') return pending;
    return json({ ...archived, archived_at: JSON.parse(String(init.body)).archived ? 20 : null });
  });
  vi.stubGlobal('fetch', fetcher);
  const client = new GatewayClient({ url });
  await client.setSessionArchived(sid, true);
  const opened = client.sessionOpen(sid, event, new AbortController().signal);
  await client.setSessionArchived(sid, false);
  finish(json({ ...archived, attach: floor, queued_turns: [], transcript: { turns: [], offset: 0, total: 0 },
    live_views: { views: [] }, input_views: { requests: [] }, model_settings: { model: null, default: null } }));
  expect((await opened).session.archived_at).toBeNull();
  expect(client.cachedSession(sid)?.archived_at).toBeNull();
});

it.each([0, 0.01])('replaces a running transcript cost of %s with the finished turn cost', async (total_cost) => {
  const sid = `settle-cost-${total_cost}`;
  const turn = { turn_id: 'fifth', position: 5 };
  vi.stubGlobal('fetch', vi.fn(async () =>
    json({ turns: [{ ...turn, status: 'running', total_cost, steps: [], revisions: [] }], offset: 4, total: 5 })));
  const client = new GatewayClient({ url });
  await client.transcript(sid);
  const settled = client.settleTurn(sid, {
    ...turn, status: 'completed', total_cost: 0.0367, steps: [], revisions: [], provisional: true,
  });
  expect(formatCost(turnUsage(settled![0]!).cost)).toBe('~$0.0367');
});

it('settles an adjoining turn without re-reading history', async () => {
  const sid = 'settle';
  const first = { turn_id: 'first', position: 1, status: 'done' as const, steps: [], revisions: [] };
  const row = { turn_id: 'second', position: 2, status: 'done' as const, request: 'Next', steps: [], revisions: [] };
  const fetcher = vi.fn(async () => json({ turns: [first], offset: 0, total: 1 }));
  vi.stubGlobal('fetch', fetcher);
  const client = new GatewayClient({ url });
  await client.transcript(sid);
  expect(client.settleTurn(sid, row)).toEqual([first, row]);
  expect(client.transcriptWindow(sid)).toEqual({ offset: 0, total: 2 });
  expect(client.settleTurn(sid, { ...row, turn_id: 'fourth', position: 4 })).toBeNull();
  expect(fetcher).toHaveBeenCalledTimes(1);
});

it('keeps file bytes out of both the latest and earlier transcript pages', async () => {
  const attachment = { id: 'a1', filename: 'archive.gz', media_type: 'application/gzip', size: 196608 };
  const fetcher = vi.fn(async (input: string) => {
    const { query } = gatewayCall(input);
    const offset = Number(query.offset ?? 1);
    const file = query.attachments === 'descriptors' ? attachment : { ...attachment, base64: 'AAAA' };
    return json({ total: 2, offset, turns: [{ turn_id: 't' + offset, attachments: [file] }] });
  });
  vi.stubGlobal('fetch', fetcher);
  const client = new GatewayClient({ url });
  await client.transcript('files');
  const pages = await client.transcriptEarlier('files');
  expect(pages?.map(row => row.attachments)).toEqual([[attachment], [attachment]]);
  expect(fetcher).toHaveBeenCalledTimes(2);
});
