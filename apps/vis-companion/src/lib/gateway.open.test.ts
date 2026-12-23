// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';

import { GatewayClient } from './gateway';
import { formatCost, turnUsage } from './usage';
import type { SseEvent } from './types';

const session = { id: 'opened', status: 'idle' };
const floor = { epoch: 'open-epoch', cursor: 15 };
const event: SseEvent = { type: 'session.attached', reset: true, epoch: floor.epoch, seq: 14 };
const url = 'http://open-test.example';
const json = (body: unknown) => new Response(JSON.stringify(body), { headers: { 'Content-Type': 'application/json' } });

afterEach(() => vi.unstubAllGlobals());

it('reads session and global composer controls with one request', async () => {
  const toggle = { id: 'reasoning_level', type: 'choice', value: 'high' };
  const global = { id: 'simplified_thinking_modes', type: 'boolean', enabled: false };
  const fetcher = vi.fn(async (_input: string) => json({ items: {
    reasoning_level: { setting: toggle },
    verbosity: { status: 404, error: { type: 'not-found' } },
    simplified_thinking_modes: { setting: global },
  } }));
  vi.stubGlobal('fetch', fetcher);
  const client = new GatewayClient({ url });
  const target = { scope: 'session', target_id: session.id } as const;
  expect(await client.settingsItems(['reasoning_level', 'verbosity'], ['simplified_thinking_modes'], target))
    .toEqual({ reasoning_level: toggle, simplified_thinking_modes: global });
  expect(fetcher).toHaveBeenCalledTimes(1);
  const request = new URL(fetcher.mock.calls[0]![0]);
  expect(request.pathname).toBe('/v1/settings');
  expect(Object.fromEntries(request.searchParams)).toEqual({
    ids: 'reasoning_level,verbosity', global_ids: 'simplified_thinking_modes', scope: 'session', target_id: session.id,
  });
  expect(client.cachedSetting(global.id)).toEqual(global);
  expect(client.cachedSetting(toggle.id, target)).toEqual(toggle);
});

it('shares one cold response between the screen and both view consumers', async () => {
  const fetcher = vi.fn(async (_input: string) => json({ ...session, attach: floor, queued_turns: [],
    transcript: { turns: [], offset: 0, total: 0 }, live_views: { views: [] }, input_views: { requests: [] },
    model_settings: { model: null, default: { model: 'default' } },
  }));
  vi.stubGlobal('fetch', fetcher);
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
  expect(fetcher).toHaveBeenCalledTimes(1);
  const request = new URL(fetcher.mock.calls[0]![0]);
  expect(request.pathname).toBe('/v1/sessions/opened');
  expect(request.searchParams.get('limit')).toBe('2');
  expect(request.searchParams.get('attachments')).toBe('descriptors');
  expect(request.searchParams.get('include')).toBe('queued,transcript,live_views,input_views,model');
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
    ...turn, status: 'completed', cost: { total_cost: 0.0367 }, steps: [], revisions: [], provisional: true,
  });
  expect(formatCost(turnUsage(settled![0]!).cost)).toBe('~$0.0367');
});

it('settles an adjoining turn without re-reading history', async () => {
  const sid = 'settle';
  const first = { turn_id: 'first', position: 1, status: 'completed', steps: [], revisions: [] };
  const row = { turn_id: 'second', position: 2, status: 'completed', request: 'Next', steps: [], revisions: [] };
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
    const query = new URL(input).searchParams;
    const offset = Number(query.get('offset') ?? 1);
    const file = query.get('attachments') === 'descriptors' ? attachment : { ...attachment, base64: 'AAAA' };
    return json({ total: 2, offset, turns: [{ turn_id: 't' + offset, attachments: [file] }] });
  });
  vi.stubGlobal('fetch', fetcher);
  const client = new GatewayClient({ url });
  await client.transcript('files');
  const pages = await client.transcriptEarlier('files');
  expect(pages?.map(row => row.attachments)).toEqual([[attachment], [attachment]]);
  expect(fetcher).toHaveBeenCalledTimes(2);
});
