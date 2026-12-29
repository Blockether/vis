// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { gatewayCall, mockGateway } from '../test-gateway';
import type { Session } from './wire.generated';
import './gateway';
import { sessionRow } from '../test-wire';

const row = sessionRow({
  id: 'news-session',
  title: 'Ready answer',
  live: false,
  status: 'idle',
  turn_count: 1,
  answer_count: 1,
  is_unread: true,
  unread_answers: 1,
  modified_at: Date.parse('2026-08-15T12:00:00Z'),
}) as Session;
const turns = [{
  turn_id: 'turn-1',
  request: 'A new question',
  content: [{ id: 'answer-1', type: 'prose', markdown: 'A ready answer' }],
  status: 'completed',
  revisions: [],
  steps: [],
}];
const page = () => new Response(JSON.stringify({ turns, total: 1, offset: 0, has_more: false }));

// Each test talks to its own machine: the same base would hand this test a previous
// test's transcripts.
let conn = { url: 'http://gateway.example.com' };
let machines = 0;

beforeEach(() => {
  localStorage.clear();
  vi.resetModules();
  machines += 1;
  conn = { url: `http://gateway.example.com:${7000 + machines}` };
});

// A previous test's module still flushes its snapshots on a timer. That write replaces
// the whole stored blob, so a slow import in the next test could hydrate another test's
// rows. Flush now: this also clears the timer before the next test starts.
afterEach(async () => {
  (await import('./gateway')).persistGatewayCaches();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

// Regression: first-seen unread rows and project pages bypassed transcript warming.
// Waiting for those reads then held every list back, so project bands painted two or
// three rows on app open and filled seconds later. The warm now runs behind the list.
describe('preparing NEW sessions before opening', () => {
  it.each(['fleet', 'project', 'space'] as const)(
    'publishes a first-seen %s row at once and warms its answer behind it',
    async (surface) => {
      let release!: (response: Response) => void;
      const body = new Promise<Response>((resolve) => { release = resolve; });
      const gateway = mockGateway({
        transcript: () => body,
        listSessions: {
          sessions: surface === 'space' ? [] : [row],
          space_sessions: surface === 'space' ? [row] : [],
          total: 1,
        },
      });
      const { GatewayClient } = await import('./gateway');
      const client = new GatewayClient(conn);
      let published = false;
      const read = () => surface === 'fleet'
        ? client.listSessions()
        : client.listProjectPage(
            '/project', 15, '', new Map(), undefined, true, 'exclude', undefined, true,
          );
      const list = read().then((result) => {
        published = true;
        return result;
      });

      await vi.waitFor(() => expect(gateway.to('transcript')[0]?.params).toEqual({ sid: row.id }));
      await vi.waitFor(() => expect(published).toBe(true));
      expect(client.cachedTranscript(row.id)).toBeNull();
      release(page());
      await list;
      await vi.waitFor(() => expect(client.cachedTranscript(row.id)).toEqual(turns));
      await expect(client.transcriptIfMoved(row.id, row)).resolves.toBeNull();
      await read();
      expect(gateway.to('transcript')).toHaveLength(1);
    },
  );

  // A saved list only paints the cold start. A row that finished while the app was
  // closed is not a change this run saw, so it must not hold the first answer back.
  it.each(['fleet', 'project'] as const)(
    'publishes a %s row that finished while the app was closed before its answer arrives',
    async (surface) => {
      const before = { ...row, is_unread: false, unread_answers: 0, turn_count: 0 } as Session;
      let current = before;
      let release!: (response: Response) => void;
      const body = new Promise<Response>((resolve) => { release = resolve; });
      vi.stubGlobal('fetch', vi.fn(async (input: string) => {
        if (gatewayCall(input).route === 'transcript') return body;
        return new Response(JSON.stringify({ sessions: [current], total: 1 }), {
          headers: { ETag: current === before ? 'closed' : 'reopened' },
        });
      }));
      const read = (client: import('./gateway').GatewayClient) => surface === 'fleet'
        ? client.listSessions()
        : client.listProjectPage(
            '/project', 15, '', new Map(), undefined, true, 'exclude', undefined, true,
          );
      const first = await import('./gateway');
      await read(new first.GatewayClient(conn));
      first.persistGatewayCaches();

      vi.resetModules();
      current = row;
      const { GatewayClient } = await import('./gateway');
      const client = new GatewayClient(conn);
      const saved = surface === 'fleet'
        ? client.cachedSessions()
        : client.heldProjectPage('/project', 15, '', new Map())?.rows;
      expect(saved?.[0]?.turn_count).toBe(0);
      let published = false;
      void read(client).then(() => { published = true; });

      await vi.waitFor(() => expect(published).toBe(true));
      expect(client.cachedTranscript(row.id)).toBeNull();
      release(page());
      await vi.waitFor(() => expect(client.cachedTranscript(row.id)).toEqual(turns));
    },
  );

  it('does not warm unread bodies for pages fetched ahead of the visible page', async () => {
    const fetched = vi.fn(async () => new Response(JSON.stringify({ sessions: [row], total: 1 })));
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    await client.listProjectPage('/project', 15, 'next-page', new Map());
    expect(client.cachedTranscript(row.id)).toBeNull();
    expect(fetched).toHaveBeenCalledOnce();
  });

  it('warms a page first fetched as metadata when a 304 confirms it on screen', async () => {
    let listed = false;
    const fetched = vi.fn(async (input: string) => {
      if (gatewayCall(input).route === 'transcript') return page();
      if (listed) return new Response(null, { status: 304 });
      listed = true;
      return new Response(JSON.stringify({ sessions: [row], total: 1 }), {
        headers: { ETag: 'page' },
      });
    });
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const pins = new Map();
    const held = await client.listProjectPage('/project', 15, '', pins);
    expect(client.cachedTranscript(row.id)).toBeNull();
    const ready = await client.listProjectPage(
      '/project', 15, '', pins, undefined, true, 'exclude', undefined, true,
    );
    expect(ready).toBe(held);
    await vi.waitFor(() => expect(client.cachedTranscript(row.id)).toEqual(turns));
    expect(fetched).toHaveBeenCalledTimes(3);
  });

  it('keeps a project page unchanged after a failed warm and retries before publishing NEW', async () => {
    let changed = false;
    let fail = true;
    const previous = { ...row, is_unread: false, unread_answers: 0, turn_count: 0 };
    vi.stubGlobal('fetch', vi.fn(async (input: string) => {
      if (gatewayCall(input).route === 'transcript')
        return fail ? new Response('Unavailable', { status: 503 }) : page();
      return new Response(JSON.stringify({ sessions: [changed ? row : previous], total: 1 }), {
        headers: { ETag: changed ? 'new-page' : 'old-page' },
      });
    }));
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const pins = new Map();
    const read = () => client.listProjectPage(
      '/project', 15, '', pins, undefined, true, 'exclude', undefined, true,
    );
    const held = await read();
    changed = true;
    expect(await read()).toBe(held);
    expect(client.cachedTranscript(row.id)).toBeNull();
    fail = false;
    expect((await read()).rows[0]?.is_unread).toBe(true);
    expect(client.cachedTranscript(row.id)).toEqual(turns);
  });

  it('bounds warming to ten unique sessions, including rows in a Space', async () => {
    const rows = Array.from({ length: 12 }, (_, index) => ({ ...row, id: `session-${index}` }));
    const bodies: string[] = [];
    vi.stubGlobal('fetch', vi.fn(async (input: string) => {
      const { route, params } = gatewayCall(input);
      if (route === 'transcript') {
        bodies.push(params.sid!);
        return page();
      }
      return new Response(JSON.stringify({ sessions: rows.slice(0, 2), space_sessions: rows, total: 2 }));
    }));
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    await client.listProjectPage(
      '/project', 15, '', new Map(), undefined, true, 'exclude', undefined, true,
    );
    const warmed = () => rows.slice(0, 10).filter((session) => client.cachedTranscript(session.id));
    await vi.waitFor(() => expect(warmed()).toHaveLength(10));
    expect(bodies).toHaveLength(10);
    expect(new Set(bodies).size).toBe(10);
    expect(client.cachedTranscript('session-11')).toBeNull();
  });

  it('retains a larger viewport only while its rows remain visible', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => page()));
    const { GatewayClient, SESSION_CACHE_LIMIT } = await import('./gateway');
    const client = new GatewayClient(conn);
    const rows = Array.from({ length: 12 }, (_, index) => ({ ...row, id: `visible-${index}` }));
    const release = rows.map((row) => client.retainTranscript(row));
    const otherView = client.retainTranscript(rows[0]);
    try {
      await vi.waitFor(() => expect(rows.filter((row) => client.cachedTranscript(row.id))).toHaveLength(12));
      client.retainTranscript({ ...row, id: 'outside-viewport' })();
      await vi.waitFor(() => expect(fetch).toHaveBeenCalledTimes(13));
      expect(rows.every((row) => client.cachedTranscript(row.id) !== null)).toBe(true);
      release[0]();
      release[0]();
      expect(client.cachedTranscript(rows[0].id)).toEqual(turns);
      otherView();
      expect(rows.filter((row) => client.cachedTranscript(row.id))).toHaveLength(11);
      release[1]();
      expect(rows.filter((row) => client.cachedTranscript(row.id))).toHaveLength(SESSION_CACHE_LIMIT);
    } finally {
      otherView();
      release.forEach((stop) => stop());
    }
  });

  // The new session looked like one with turns that load, because its row was the one to go.
  it('keeps the row of a new session beside a full viewport', async () => {
    const receipt = { ...row, id: 'made', root: '/p', turn_count: 0, model_settings: { model: null, default: null } };
    vi.stubGlobal('fetch', vi.fn(async (input: string, init?: RequestInit) =>
      gatewayCall(input, init).route === 'createSession' ? Response.json(receipt) : page()));
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const rows = Array.from({ length: 12 }, (_, index) => ({ ...row, id: `unread-${index}` }));
    const release = rows.map((row) => client.retainTranscript(row));
    try {
      await vi.waitFor(() => expect(rows.filter((row) => client.cachedTranscript(row.id))).toHaveLength(12));
      for (const { id } of rows) await client.session(id).catch(() => {});
      await client.createSession({});
      expect(client.cachedSession('made')?.turn_count).toBe(0);
    } finally {
      release.forEach((stop) => stop());
    }
  });

  it('retries a failed visible answer on the next project poll beyond the first ten rows', async () => {
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const rows = Array.from({ length: 12 }, (_, index) => ({ ...row, id: `retry-${index}` }));
    const visible = rows[11];
    let failed = false;
    let attempts = 0;
    vi.stubGlobal('fetch', vi.fn(async (input: string) => {
      const { route, params } = gatewayCall(input);
      if (route === 'transcript') {
        if (params.sid === visible.id) {
          attempts += 1;
          if (!failed) { failed = true; return new Response('', { status: 403 }); }
        }
        return page();
      }
      return new Response(JSON.stringify({ sessions: rows.slice(0, 10), space_sessions: rows.slice(10), total: 10 }));
    }));
    const stop = client.retainTranscript(visible);
    try {
      await vi.waitFor(() => expect(failed).toBe(true));
      await client.listProjectPage('/project', 10, '', new Map(), undefined, true, 'exclude', undefined, true);
      await vi.waitFor(() => expect(client.cachedTranscript(visible.id)).toEqual(turns));
      expect(attempts).toBe(2);
    } finally {
      stop();
    }
  });
});
