import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
// Warm transforms outside timed cases; beforeEach still resets module state.
import { mergeQueueBacklog } from './gateway';
import { STORY_GOAL } from '../dev/story-data';
import gatewaySchema from '../../../../contract/schema/gateway.json';
import councilWake from '../../../../contract/fixtures/council-wake.json';
import viewCases from '../../../../contract/fixtures/view.json';
import type { Session } from './wire.generated';
import { sessionRow } from '../test-wire';

class MemoryStorage implements Storage {
  private readonly rows = new Map<string, string>();

  get length(): number {
    return this.rows.size;
  }

  clear(): void {
    this.rows.clear();
  }

  getItem(key: string): string | null {
    return this.rows.get(key) ?? null;
  }

  key(index: number): string | null {
    return Array.from(this.rows.keys())[index] ?? null;
  }

  removeItem(key: string): void {
    this.rows.delete(key);
  }

  setItem(key: string, value: string): void {
    this.rows.set(key, value);
  }
}

const storage = new MemoryStorage();
const conn = { url: 'http://gateway.example.com:7890' };
const sessions = [{ id: 'session-1', title: 'Cached session' }];

beforeEach(() => {
  storage.clear();
  vi.resetModules();
  vi.stubGlobal('localStorage', storage);
  vi.stubGlobal('window', globalThis);
});

afterEach(() => {
  vi.useRealTimers();
  vi.unstubAllGlobals();
  vi.restoreAllMocks();
});

it('passes an installed runtime ID and leaves it out when the gateway should select it', async () => {
  const runtimeId = 'local-runtime';
  const fetchMock = vi.fn(async () => new Response(JSON.stringify({ id: 's1', runtime_id: runtimeId, model_settings: { model: null, default: null } })));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);

  expect((await client.createSession({ runtimeId })).runtime_id).toBe(runtimeId);
  expect((await client.createSession({})).runtime_id).toBe(runtimeId);
  const requests = fetchMock.mock.calls as unknown as [string, RequestInit][];
  expect(JSON.parse(String(requests[0][1].body))).toEqual({ channel: 'web', runtime_id: runtimeId });
  expect(JSON.parse(String(requests[1][1].body))).toEqual({ channel: 'web' });
});

// User report: a new session showed "What's next?" first and named its project only
// after a second read, though the creation receipt already carried the root.
it('keeps the full row the creation receipt carries', async () => {
  vi.stubGlobal('fetch', vi.fn().mockResolvedValue(Response.json({
    id: 's1', root: '/Users/ana/vis', title: null, model_settings: { model: null, default: null },
  })));
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  await client.createSession({ root: '/Users/ana/vis' });
  expect(client.cachedSession('s1')?.root).toBe('/Users/ana/vis');
  expect(client.cachedSession('s1')).not.toHaveProperty('model_settings');
});

it('sends the group and launch options from the session create contract', async () => {
  const fields = gatewaySchema.$defs.session_create_request.properties;
  const fetchMock = vi.fn().mockResolvedValue(Response.json({ id: 's1', model_settings: { model: null, default: null } }));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const spaceId = 'c602dd17-dc05-4d40-bd4c-9e333338b683';
  const sources = [...fields.sources.items.enum];
  await new GatewayClient(conn).createSession({
    spaceId,
    sources,
    extensions: [],
  });
  const [[url, request]] = fetchMock.mock.calls;
  expect(url).toBe(`${conn.url}/v1/sessions?include=model`);
  expect(request.method).toBe('POST');
  const sent = JSON.parse(String(request.body));
  expect(Object.keys(sent).every((key) => Object.hasOwn(fields, key))).toBe(true);
  expect(sent).toEqual({
    channel: 'web', space_ids: [spaceId], sources, extensions: [],
  });
});

describe('GatewayClient queue order', () => {
  it('holds, edits and releases the same row, uploading bytes before the save', async () => {
    const row = { turn_id: 'tid', status: 'queued', request: 'current' };
    const fetchMock = vi.fn().mockImplementation(async (url: string) => new Response(JSON.stringify(
      url.includes('/attachments?') ? { upload_id: 'image', size: 3 } : row,
    )));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const token = '718fa661-3998-47e8-90fc-963af70b470b';
    const held = await client.editQueuedTurn('sid', 'tid', token, 'hold');
    expect(held).toMatchObject({ turnId: 'tid', request: 'current' });
    const image = { filename: 'edit.png', media_type: 'image/png', base64: 'data:image/png;base64,YWJj', reference: '[IMAGE #1]' };
    await client.editQueuedTurn('sid', 'tid', token, 'save', {
      request: 'new', displayRequest: 'display', attachments: [image],
    });
    expect(client.cachedSentAttachments('sid', 'tid')).toEqual([image]);
    await client.editQueuedTurn('sid', 'tid', token, 'hold');
    await client.editQueuedTurn('sid', 'tid', token, 'cancel');
    const patches = fetchMock.mock.calls.filter(([, init]) => init.method === 'PATCH');
    expect(patches.every(([url]) => url === `${conn.url}/v1/sessions/sid/turns/tid`)).toBe(true);
    expect(patches.map(([, init]) => JSON.parse(init.body))).toEqual([
      { edit_action: 'hold', edit_token: token },
      { edit_action: 'save', edit_token: token, request: 'new', display_request: 'display',
        attachments: [{ filename: 'edit.png', media_type: 'image/png', size: 3, upload_id: 'image', reference: '[IMAGE #1]' }] },
      { edit_action: 'hold', edit_token: token },
      { edit_action: 'cancel', edit_token: token },
    ]);
  });

  it('sends the one-based queue position in a PATCH', async () => {
    const fetchMock = vi.fn().mockResolvedValue(new Response(JSON.stringify({ turn_id: 'turn-2' })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const firstPlace = gatewaySchema.$defs.turn_queue_edit.properties.queue_position.minimum;
    await new GatewayClient(conn).moveQueuedTurn('session/1', 'turn/2', firstPlace);
    expect(fetchMock).toHaveBeenCalledWith(
      `${conn.url}/v1/sessions/session%2F1/turns/turn%2F2`,
      expect.objectContaining({ method: 'PATCH' }),
    );
    expect(JSON.parse(String(fetchMock.mock.calls[0][1].body))).toEqual({ queue_position: 1 });
  });

  it('keeps gateway order in both queue snapshot routes', async () => {
    const rows = [{ turn_id: 'turn-2', queued_at: 20 }, { turn_id: 'turn-1', queued_at: 10 }];
    vi.stubGlobal('fetch', vi.fn()
      .mockResolvedValueOnce(new Response(JSON.stringify({ turns: rows })))
      .mockResolvedValueOnce(new Response(JSON.stringify({ id: 's1', queued_turns: rows }))));
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    expect((await client.queuedTurns('s1')).turns.map((row) => row.turnId)).toEqual(['turn-2', 'turn-1']);
    await client.session('s1', undefined, true);
    expect(client.cachedQueuedTurns('s1')?.map((row) => row.turnId)).toEqual(['turn-2', 'turn-1']);
  });
});

describe('GatewayClient turn submission', () => {
  // The list behind an open session reads its new order when a message is accepted.
  it('tells every listener about each accepted message, from any client', async () => {
    const accepted = () =>
      new Response(JSON.stringify({ turn_id: 'turn-1', status: 'queued', queued_at: 1 }));
    const fetchMock = vi.fn()
      .mockResolvedValueOnce(accepted())
      .mockResolvedValueOnce(new Response(JSON.stringify({ error: 'refused' }), { status: 409 }))
      .mockResolvedValueOnce(accepted());
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient, onTurnSubmitted } = await import('./gateway');
    const heard: string[] = [];
    const stop = onTurnSubmitted((sid) => heard.push(sid));
    // The composer and the list each hold their own client.
    await new GatewayClient(conn).submitTurn('session-1', 'First message');
    expect(heard).toEqual(['session-1']);
    // A refused message moves nothing.
    await expect(new GatewayClient(conn).submitTurn('session-1', 'Refused')).rejects.toThrow();
    expect(heard).toEqual(['session-1']);
    stop();
    await new GatewayClient(conn).submitTurn('session-1', 'Not heard');
    expect(heard).toEqual(['session-1']);
    expect(fetchMock).toHaveBeenCalledTimes(3);
  });
});

// Regression, issue vis_session_id#3d6dc388-a21c-4005-b498-87c02668cb34: after an
// iPhone changed networks, WebKit ignored AbortSignal and one pending SSE fetch kept the
// open session on "Reconnecting" until the whole app was killed.
describe('GatewayClient event-stream hard deadline', () => {
  it('starts a fresh attempt when a suspended fetch ignores abort', async () => {
    vi.useFakeTimers();
    const fetches = vi.fn(() => new Promise<Response>(() => {}));
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const stop = client.streamAttach(() => {});
    expect(fetches).toHaveBeenCalledTimes(1);

    // Four silent tries, one beside the other, then the fresh attempt.
    await vi.advanceTimersByTimeAsync(9_999);
    expect(fetches).toHaveBeenCalledTimes(4);
    await vi.advanceTimersByTimeAsync(401);
    expect(fetches).toHaveBeenCalledTimes(5);

    stop();
  });

  it('retires a suspended body reader that ignores abort', async () => {
    vi.useFakeTimers();
    let isReady = false;
    const parkedBody = {
      getReader: () => ({
        read: () => {
          if (isReady) return new Promise<ReadableStreamReadResult<Uint8Array>>(() => {});
          isReady = true;
          return Promise.resolve({ done: false, value: new TextEncoder().encode(
            'data: {"type":"stream.ready","stream_id":"stream","epoch":"e","max_sessions":32}\n\n') });
        },
      }),
    } as unknown as ReadableStream<Uint8Array>;
    const fetches = vi
      .fn<() => Promise<Response>>()
      .mockResolvedValueOnce({ ok: true, body: parkedBody } as Response)
      .mockImplementation(() => new Promise<Response>(() => {}));
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const stop = client.streamAttach(() => {});
    await Promise.resolve();
    expect(fetches).toHaveBeenCalledTimes(1);

    await vi.advanceTimersByTimeAsync(20_400);
    expect(fetches).toHaveBeenCalledTimes(2);

    stop();
  });

  it('delivers live frames without a second HTTP read or a reconnect', async () => {
    const ready = { type: 'stream.ready', stream_id: 'stream', epoch: 'epoch', max_sessions: 32 };
    const elided = { type: 'event.elided', session_id: 's1', seq: 2, reason: 'frame_size' };
    const next = { type: 'turn.started', session_id: 's2', seq: 4 };
    const wire = [ready, elided, next].map((frame) => `data: ${JSON.stringify(frame)}\n\n`).join('');
    const fetches = vi.fn(async () => new Response(new ReadableStream<Uint8Array>({
      start(controller) { controller.enqueue(new TextEncoder().encode(wire)); },
    })));
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const onEvent = vi.fn();
    const stop = new GatewayClient(conn).streamAttach(onEvent);
    try {
      await vi.waitFor(() => expect(onEvent.mock.calls).toEqual([[elided], [next]]));
      expect(fetches).toHaveBeenCalledOnce();
      expect(fetches).toHaveBeenCalledWith(
        `${conn.url}/v1/attach?fleet=true&app_patches=elided&app_opens=summary`, expect.anything());
    } finally { stop(); }
  });

});

// Regression: a cold-start client used to re-download the complete session list.
describe('GatewayClient session-list validators', () => {
  it('revalidates a persisted session snapshot with its head ETag after a cold start', async () => {
    const firstFetch = vi.fn().mockResolvedValue(
      new Response(JSON.stringify({ sessions, total: 1, has_more: false }), {
        headers: { ETag: '"sessions-v1"' },
      }),
    );
    vi.stubGlobal('fetch', firstFetch);
    const first = await import('./gateway');

    await new first.GatewayClient(conn).listSessions();
    first.persistGatewayCaches();

    vi.resetModules();
    const secondFetch = vi.fn().mockImplementation((_url: string, init: RequestInit) => {
      expect(new Headers(init.headers).get('If-None-Match')).toBe('"sessions-v1"');
      return Promise.resolve(new Response(null, { status: 304 }));
    });
    vi.stubGlobal('fetch', secondFetch);
    const second = await import('./gateway');
    const client = new second.GatewayClient(conn);
    const cached = client.cachedSessions();

    await expect(client.listSessions()).resolves.toBe(cached);
    expect(secondFetch).toHaveBeenCalledOnce();
  });

  // Found in an audit of the cache change: two tabs share one storage. One tab could save
  // the rows and the other tab the ETag, and a cold start kept the wrong rows after a 304.
  it('uses a saved list ETag only for the rows that it was issued for', async () => {
    const answer = (title: string, etag: string) => () =>
      Promise.resolve(
        new Response(JSON.stringify({ sessions: [{ ...sessions[0], title }], total: 1 }), {
          headers: { ETag: etag },
        }),
      );
    vi.stubGlobal('fetch', vi.fn().mockImplementation(answer('First', '"v1"')));
    const first = await import('./gateway');
    const tab = new first.GatewayClient(conn);
    await tab.listSessions();
    first.persistGatewayCaches();

    // Another tab saves other rows and their ETag.
    vi.resetModules();
    vi.stubGlobal('fetch', vi.fn().mockImplementation(answer('Second', '"v2"')));
    const second = await import('./gateway');
    await new second.GatewayClient(conn).listSessions();
    second.persistGatewayCaches();

    // The first tab gets its own rows with a new ETag. Only the ETag changed for it.
    vi.stubGlobal('fetch', vi.fn().mockImplementation(answer('First', '"v3"')));
    await tab.listSessions();
    first.persistGatewayCaches();

    vi.resetModules();
    vi.stubGlobal(
      'fetch',
      vi.fn().mockImplementation((_url: string, init: RequestInit) =>
        new Headers(init.headers).get('If-None-Match') === '"v3"'
          ? Promise.resolve(new Response(null, { status: 304 }))
          : answer('First', '"v3"')(),
      ),
    );
    const cold = await import('./gateway');
    const rows = await new cold.GatewayClient(conn).listSessions();
    expect(rows.map((row) => row.title)).toEqual(['First']);
  });

  it('keeps a confirmed project delete out of a late list reply and the saved overview', async () => {
    const { GatewayClient } = await import('./gateway');
    const api = new GatewayClient(conn);
    const head = () => Response.json({
      sessions: [],
      overview: {
        projects: [{ project_id: 'p-old', root: '/work', session_count: 1 }],
        project_count: 1, session_count: 1, live_count: 0, awaiting_count: 0,
      },
    });
    let finish!: (value: Response) => void;
    const pending = new Promise<Response>((resolve) => { finish = resolve; });
    vi.stubGlobal('fetch', vi.fn()
      .mockResolvedValueOnce(head())
      .mockReturnValueOnce(pending)
      .mockResolvedValueOnce(Response.json({ deleted_session_ids: [] })));
    await api.listSessions();
    const late = api.listSessions();
    await vi.waitFor(() => expect(fetch).toHaveBeenCalledTimes(2));
    await api.deleteProject('p-old');
    expect(api.cachedProjectsOverview()?.projects).toEqual([]);
    finish(head());
    await late;
    expect(api.projectsOverview()?.projects).toEqual([]);
    expect(new GatewayClient(conn).cachedProjectsOverview()?.project_count).toBe(0);
  });

  // A busy project's rows can fill the head window. The other project headers
  // must survive a restart even when revalidation returns no response body.
  it('restores every project and its totals before a cold-start 304', async () => {
    const rows = Array.from({ length: 20 }, (_, index) => ({
      id: `alpha-${index}`,
      title: `Alpha ${index}`,
      root: '/Users/dev/alpha',
    }));
    const overview = {
      projects: [
        { root: '/Users/dev/alpha', name: 'alpha', session_count: 1200 },
        { root: '/Users/dev/beta', name: 'beta', session_count: 35 },
      ],
      project_count: 2,
      session_count: 1235,
      live_count: 0,
      awaiting_count: 0,
    };
    vi.stubGlobal(
      'fetch',
      vi.fn().mockResolvedValue(
        new Response(JSON.stringify({ sessions: rows, total: 1235, overview }), {
          headers: { ETag: '"projects-v1"' },
        }),
      ),
    );
    const first = await import('./gateway');
    const warm = new first.GatewayClient(conn);
    await warm.listSessions();
    expect(warm.cachedProjectsOverview()).toEqual(overview);
    first.persistGatewayCaches();

    vi.resetModules();
    const fetches = vi.fn().mockImplementation((_url: string, init: RequestInit) => {
      expect(new Headers(init.headers).get('If-None-Match')).toBe('"projects-v1"');
      return Promise.resolve(new Response(null, { status: 304 }));
    });
    vi.stubGlobal('fetch', fetches);
    const second = await import('./gateway');
    const cold = new second.GatewayClient(conn);
    expect(cold.cachedProjectsOverview()).toEqual(overview);
    const cached = cold.cachedSessions();
    await expect(cold.listSessions()).resolves.toBe(cached);
    expect(cold.projectsOverview()).toEqual(overview);
    expect(fetches).toHaveBeenCalledOnce();
  });

  // Regression, user report in this Vis session: each fleet read was followed by one
  // `/v1/spaces` read for every project on the screen. The head carries the walls.
  it('answers the live Spaces from the head of the list, also after a 304', async () => {
    const group = (id: string, session_count: number) => ({
      id, owner_id: 'local', name: id, color: 'blue', session_count, archived_at: null,
    });
    const overview = {
      projects: [
        { root: '/Users/dev/alpha', project_id: 'p-alpha', name: 'alpha', session_count: 9 },
        { root: '/Users/dev/beta', project_id: 'p-beta', name: 'beta', session_count: 2 },
        { root: '/Users/dev/loose', name: '', session_count: 1 },
      ],
      project_count: 3,
      session_count: 12,
      live_count: 0,
      awaiting_count: 0,
    };
    const spaces = [group('a1', 3), group('b1', 1), group('a2', 2)];
    const fetches = vi
      .fn()
      .mockResolvedValueOnce(
        new Response(
          JSON.stringify({
            sessions: [{ id: 'a', title: 'A', root: '/Users/dev/alpha' }],
            total: 1,
            overview,
            spaces,
          }),
          {
            headers: { ETag: '"head-v1"' },
          },
        ),
      )
      .mockResolvedValue(new Response(null, { status: 304 }));
    vi.stubGlobal('fetch', fetches);
    const client = new (await import('./gateway')).GatewayClient(conn);
    expect(client.headSpaces()).toBeNull();

    await client.listSessions();
    await client.listSessions();
    expect(fetches).toHaveBeenCalledTimes(2);
    const page = client.headSpaces();
    expect(page).toEqual({
      spaces,
      total: 3,
      session_total: 6,
      limit: null,
      offset: 0,
      has_more: false,
    });
    // The next cold start names the bands before any read comes back.
    expect(client.heldSpaces()).toEqual(page);

    // A cold start revalidated with a 304 still answers the walls from its saved head.
    (await import('./gateway')).persistGatewayCaches();
    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    await cold.listSessions();
    expect(fetches).toHaveBeenCalledTimes(3);
    expect(cold.headSpaces()).toEqual(page);
  });
});

describe('GatewayClient project-page snapshots', () => {
  it('restores independent project heads and validators across a cold start', async () => {
    const cases = [
      { conn, root: '/Users/dev/alpha', id: 'alpha' },
      { conn, root: '/Users/dev/beta', id: 'beta' },
      { conn: { url: 'http://second.example.com' }, root: '/Users/dev/alpha', id: 'other' },
    ];
    const first = await import('./gateway');
    const pages = [];
    for (const entry of cases) {
      vi.stubGlobal(
        'fetch',
        vi.fn().mockResolvedValue(
          new Response(
            JSON.stringify({
              sessions: [{ id: entry.id, title: entry.id }],
              total: 1,
              awaiting: [],
            }),
            { headers: { ETag: `"${entry.id}"` } },
          ),
        ),
      );
      pages.push(
        await new first.GatewayClient(entry.conn).listProjectPage(
          entry.root,
          15,
          '',
          new Map(),
          undefined,
          true,
        ),
      );
    }
    first.persistGatewayCaches();

    vi.resetModules();
    const second = await import('./gateway');
    for (const [index, entry] of cases.entries()) {
      const fetches = vi.fn().mockImplementation((_url: string, init: RequestInit) => {
        expect(new Headers(init.headers).get('If-None-Match')).toBe(`"${entry.id}"`);
        return Promise.resolve(new Response(null, { status: 304 }));
      });
      vi.stubGlobal('fetch', fetches);
      const cold = new second.GatewayClient(entry.conn);
      const pins = new Map();
      const page = cold.heldProjectPage(entry.root, 15, '', pins);
      expect(page).toEqual(pages[index]);
      expect(cold.heldProjectPage(entry.root, 20, '', pins)).toBeNull();
      expect(cold.heldProjectPage(entry.root, 15, 'another-page', pins)).toBeNull();
      await expect(
        cold.listProjectPage(entry.root, 15, '', pins, undefined, true),
      ).resolves.toBe(page);
      expect(pins.size).toBe(1);
      expect(fetches).toHaveBeenCalledOnce();
    }
  });

  it('keeps one bounded head per project without retaining jumps or deeper pages', async () => {
    const fetches = vi.fn().mockImplementation(() =>
      Promise.resolve(
        new Response(JSON.stringify({ sessions, total: 200 }), { headers: { ETag: '"head"' } }),
      ),
    );
    vi.stubGlobal('fetch', fetches);
    const gateway = await import('./gateway');
    const client = new gateway.GatewayClient(conn);
    const pins = new Map();
    const root = '/Users/dev/alpha';
    await client.listProjectPage(root, 15, '', pins, undefined, true);
    const resized = await client.listProjectPage(root, 20, '', pins, undefined, true);
    await client.listProjectPage(root, 60, '', pins);
    await client.listProjectPage(root, 150, '', pins, undefined, true);
    await client.listProjectPage(root, 20, 'deeper', pins, undefined, true);
    gateway.persistGatewayCaches();

    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    expect(cold.heldProjectPage(root, 20, '', new Map())).toEqual(resized);
    expect(cold.heldProjectPage(root, 150, '', new Map())).toBeNull();
    expect(cold.heldProjectPage(root, 20, 'deeper', new Map())).toBeNull();
  });

  // The list grows by one screen of rows when the reader scrolls, and its saved head grows
  // with it. The next start asks for one screen: it found no head of that size, so no row
  // showed until the gateway answered.
  it('opens the first rows of a longer saved head, and asks the gateway for a whole answer', async () => {
    const rows = Array.from({ length: 30 }, (_, index) => ({ id: `s${index}`, title: `Row ${index}` }));
    const answer = (count: number) => new Response(
      JSON.stringify({ sessions: rows.slice(0, count), total: 80, next_cursor: `after-${count}`, awaiting: [rows[20]] }),
      { headers: { ETag: `"${count}"` } },
    );
    const fetches = vi.fn(async (url: string, _init?: RequestInit) =>
      answer(Number(new URL(url).searchParams.get('limit'))));
    vi.stubGlobal('fetch', fetches);
    const gateway = await import('./gateway');
    const root = '/Users/dev/alpha';
    const read = (client: InstanceType<typeof gateway.GatewayClient>, limit: number, pins = new Map()) =>
      client.listProjectPage(root, limit, '', pins, undefined, true, 'exclude', undefined, false, 0);
    const client = new gateway.GatewayClient(conn);
    await read(client, 15);
    const grown = await read(client, 30);
    gateway.persistGatewayCaches();

    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    const held = (limit: number) =>
      cold.heldProjectPage(root, limit, '', new Map(), 'exclude', undefined, 0);
    expect(held(30)).toEqual(grown);
    // The total still says that more rows follow. The cursor of row 30 is not the one of row 15.
    expect(held(15)).toEqual({ ...grown, rows: grown.rows.slice(0, 15), nextCursor: '' });
    expect(held(31)).toBeNull();

    // Each other question keeps its own answer: a cut head never crosses into it.
    const other = new (await import('./gateway')).GatewayClient({ url: 'http://second.example.com' });
    expect(other.heldProjectPage(root, 15, '', new Map(), 'exclude', undefined, 0)).toBeNull();
    expect(cold.heldProjectPage('/Users/dev/beta', 15, '', new Map(), 'exclude', undefined, 0)).toBeNull();
    expect(cold.heldProjectPage(root, 15, 'after-15', new Map(), 'exclude', undefined, 0)).toBeNull();
    expect(cold.heldProjectPage(root, 15, '', new Map(), 'only', undefined, 0)).toBeNull();
    expect(cold.heldProjectPage(root, 15, '', new Map(), 'exclude', { limit: 10, offset: 0 }, 0)).toBeNull();
    expect(cold.heldProjectPage(root, 15, '', new Map(), 'exclude', undefined, 60)).toBeNull();
    const drafts = await import('./draft-messages');
    const draft = drafts.draftMessageKey(cold.base, 's3');
    drafts.writeDraftMessage(draft, { text: 'Unsent work' });
    expect(held(15)).toBeNull();
    drafts.clearDraftMessage(draft);

    // The validator belongs to 30 rows, so the read of 15 sends none and gets its own.
    const shown = held(15)!;
    fetches.mockClear();
    const fresh = await read(cold, 15);
    expect(new Headers(fetches.mock.calls[0][1]?.headers).get('If-None-Match')).toBeNull();
    expect(fresh).toMatchObject({ total: 80, nextCursor: 'after-15' });
    expect(fresh.rows[14]).toBe(shown.rows[14]);
  });

  it('reads an archive as its own list, and never as the project head', async () => {
    const fetches = vi.fn().mockImplementation((url: string) =>
      Promise.resolve(
        new Response(
          JSON.stringify(
            String(url).includes('archived=only')
              ? { sessions: [{ id: 'put-away', title: 'Archived session' }], total: 1 }
              : { sessions, total: 1 },
          ),
          { headers: { ETag: '"head"' } },
        ),
      ),
    );
    vi.stubGlobal('fetch', fetches);
    const gateway = await import('./gateway');
    const client = new gateway.GatewayClient(conn);
    const root = '/Users/dev/alpha';
    const pins = new Map();
    const active = await client.listProjectPage(root, 15, '', pins, undefined, true);
    const away = await client.listProjectPage(root, 15, '', pins, undefined, true, 'only');
    expect(String(fetches.mock.calls[0][0])).not.toContain('archived=');
    expect(String(fetches.mock.calls[1][0])).toContain('archived=only');
    expect(away).not.toEqual(active);

    // THE HEAD THIS DEVICE HOLDS IS THE ACTIVE LIST. A reveal is read live and kept out of
    // that snapshot, so the project a cold start opens is still the one with sessions in it
    // — and a held page is never handed to a view it was not read for.
    expect(client.heldProjectPage(root, 15, '', new Map(), 'only')).toBeNull();
    expect(client.heldProjectPage(root, 15, '', new Map())).toEqual(active);
    gateway.persistGatewayCaches();

    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    expect(cold.heldProjectPage(root, 15, '', new Map())).toEqual(active);
    expect(cold.heldProjectPage(root, 15, '', new Map(), 'only')).toBeNull();
  });

  it('restores group names with a conditional project-head read after restart', async () => {
    const spacePage = {
      project_id: 'alpha',
      spaces: [{ id: 'g1', project_id: 'alpha', name: 'Named group', color: 'blue', session_count: 1 }],
      total: 1, session_total: 1, limit: null, offset: 0, has_more: false,
    };
    const fetches = vi.fn((_url: string, _init?: RequestInit) => Promise.resolve(new Response(null, { status: 304 })))
      .mockResolvedValueOnce(new Response(JSON.stringify({ sessions, total: 1, space_page: spacePage }), {
        headers: { ETag: '"head"' },
      }));
    vi.stubGlobal('fetch', fetches);
    const gateway = await import('./gateway');
    const root = '/Users/dev/alpha';
    const client = new gateway.GatewayClient(conn);
    const pins = new Map();
    await client.listProjectPage(root, 15, '', pins, undefined, true);
    expect(await client.listProjectPage(root, 15, '', pins)).toMatchObject({ spacePage });
    gateway.persistGatewayCaches();

    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    expect(await cold.listProjectPage(root, 15, '', new Map())).toMatchObject({ spacePage });
    expect(new Headers(fetches.mock.calls[2][1]?.headers).get('if-none-match')).toBe('"head"');
  });

  // THE BAND WINDOW IS PART OF THE QUESTION. A project's rows are answered for the page of
  // GROUPS the reader is standing on, so a page held for another page of bands is not an
  // answer to this one.
  it('carries the band window on the read, and holds each window apart', async () => {
    const fetches = vi.fn().mockImplementation(() =>
      Promise.resolve(
        new Response(JSON.stringify({ sessions, total: 1 }), { headers: { ETag: '"head"' } }),
      ),
    );
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const root = '/Users/dev/alpha';
    const pins = new Map();
    const first = await client.listProjectPage(root, 15, '', pins, undefined, true, 'exclude', {
      limit: 10,
      offset: 0,
    });
    const second = await client.listProjectPage(root, 15, '', pins, undefined, true, 'exclude', {
      limit: 10,
      offset: 10,
    });
    expect(String(fetches.mock.calls[0][0])).toContain('&space_limit=10&space_offset=0');
    expect(String(fetches.mock.calls[1][0])).toContain('&space_limit=10&space_offset=10');

    // Each window keeps its own answer in the reader's own store.
    expect(client.heldProjectPage(root, 15, '', pins, 'exclude', { limit: 10, offset: 0 })).toBe(
      first,
    );
    expect(client.heldProjectPage(root, 15, '', pins, 'exclude', { limit: 10, offset: 10 })).toBe(
      second,
    );
    // A read that asked for no window asked a different question, and this device holds no
    // answer to that one.
    expect(client.heldProjectPage(root, 15, '', pins)).toBeNull();

    // The wall itself is asked for one page at a time, in the same window.
    await client.listSpaces(undefined, 'exclude', { limit: 10, offset: 20 });
    const wall = String(fetches.mock.calls[2][0]);
    expect(wall).toContain('/v1/spaces?');
    expect(wall).toContain('limit=10');
    expect(wall).toContain('offset=20');
  });

  // THE WALL A PROJECT OPENS ON IS HELD LIKE ITS HEAD. Reported in this Vis session
  // (paraphrased: opening the app painted every band as "Group" until the names arrived).
  // A cold start names the first page of bands before the gateway answers again.
  it('holds the first page of the Spaces across a cold start', async () => {
    const wallet = {
      id: 'space-wallet',
      owner_id: 'local',
      name: 'Wallet work',
      color: 'blue',
      session_count: 2,
    };
    const page = {
      spaces: [wallet],
      total: 1,
      session_total: 2,
      limit: 10,
      offset: 0,
      has_more: false,
    };
    const fetches = vi.fn(async (url: string, init?: RequestInit) =>
      new Response(
        JSON.stringify(
          init?.method === 'POST'
            ? { ...wallet, id: 'space-new', name: 'New work' }
            : init?.method === 'PATCH'
              ? { ...wallet, name: 'Renamed work' }
              : String(url).includes('archived=only')
                ? { ...page, spaces: [] }
                : page,
        ),
      ),
    );
    vi.stubGlobal('fetch', fetches);
    const gateway = await import('./gateway');
    const client = new gateway.GatewayClient(conn);
    const bands = { limit: 10, offset: 0 };
    await client.listSpaces(undefined, 'exclude', bands);
    await client.listSpaces(undefined, 'only', bands);
    await client.listSpaces(undefined, 'exclude', { limit: 10, offset: 10 });
    gateway.persistGatewayCaches();

    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    expect(cold.heldSpaces('exclude', bands)).toEqual(page);
    // Only the active first page is held: a reveal, a deeper page, another or another page
    // size asked a different question.
    expect(cold.heldSpaces('only', bands)).toBeNull();
    expect(cold.heldSpaces('exclude', { limit: 10, offset: 10 })).toBeNull();
    expect(cold.heldSpaces('exclude', { limit: 20, offset: 0 })).toBeNull();

    // A band changed on this device is never painted back from the wall saved before it.
    await cold.updateSpace(wallet.id, { name: 'Renamed work' });
    expect(cold.heldSpaces('exclude', bands)).toBeNull();
    await cold.listSpaces(undefined, 'exclude', bands);
    await cold.createSpace('New work');
    expect(cold.heldSpaces('exclude', bands)).toBeNull();
  });

  // Reported in this Vis session: each poll read the wall of each painted project in full
  // (8 reads of `/v1/spaces` with a 200 every 6 seconds), and each read saved the
  // wall again. The gateway gives each wall a validator, so a poll asks with it.
  it('asks for a project wall again with its validator, also after a cold start', async () => {
    const page = {
      spaces: [{ id: 'space-wallet', owner_id: 'local', name: 'Wallet work', session_count: 2 }],
      total: 1,
      session_total: 2,
      limit: 10,
      offset: 0,
      has_more: false,
    };
    const asked: Array<string | null> = [];
    const fetches = vi.fn(async (_url: string, init?: RequestInit) => {
      const validator = new Headers(init?.headers).get('If-None-Match');
      asked.push(validator);
      return validator === 'W/"wall-1"'
        ? new Response(null, { status: 304, headers: { ETag: 'W/"wall-1"' } })
        : new Response(JSON.stringify(page), { headers: { ETag: 'W/"wall-1"' } });
    });
    vi.stubGlobal('fetch', fetches);
    const gateway = await import('./gateway');
    const client = new gateway.GatewayClient(conn);
    const bands = { limit: 10, offset: 0 };
    const first = await client.listSpaces(undefined, 'exclude', bands);
    gateway.persistGatewayCaches();
    const writes = vi.spyOn(storage, 'setItem');
    expect(await client.listSpaces(undefined, 'exclude', bands)).toBe(first);
    gateway.persistGatewayCaches();
    expect(writes).not.toHaveBeenCalled();

    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    expect(await cold.listSpaces(undefined, 'exclude', bands)).toEqual(page);
    expect(asked).toEqual([null, 'W/"wall-1"', 'W/"wall-1"']);
  });

  // Reported in this Vis session: the saved cache of one desktop install held 747 settings
  // rows (9 for each of about 80 sessions) and 149 list pins, one for each draft overlay.
  // They filled the storage budget, so a cold start kept the history of one session only.
  it('keeps the scoped rows of the recent sessions and each gateway-wide row', async () => {
    const base = 'http://gateway.example.com:7890';
    const setting = (query: string) => `${base}\u0000setting\u0000${query}/reasoning`;
    const saved = { snapshots: new Map<string, unknown>(), stamps: new Map(), windows: new Map() };
    saved.snapshots.set(setting('scope=global'), { id: 'reasoning' });
    for (let session = 0; session < 12; session += 1) {
      saved.snapshots.set(setting(`scope=session&target_id=s${session}`), { id: 'reasoning' });
      saved.snapshots.set(`${base}\u0000model-default\u0000s${session}`, { model: 'm' });
      saved.snapshots.set(`${base}\u0000sessions-pin\u0000s${session}`, { etag: 'W/"1"', total: 1 });
    }
    saved.snapshots.set(`${base}\u0000model-default`, { model: 'm' });
    saved.snapshots.set(`${base}\u0000sessions-pin`, { etag: 'W/"1"', total: 1 });
    (await import('./snapshot-store')).flushSnapshots(saved);

    vi.resetModules();
    (await import('./gateway')).persistGatewayCaches();
    vi.resetModules();
    const cold = { snapshots: new Map<string, unknown>(), stamps: new Map(), windows: new Map() };
    (await import('./snapshot-store')).hydrateSnapshots(cold);
    const kept = [...cold.snapshots.keys()];
    expect(kept).toContain(setting('scope=global'));
    expect(kept).toContain(setting('scope=session&target_id=s11'));
    expect(kept).not.toContain(setting('scope=session&target_id=s1'));
    expect(kept.filter((key) => key.includes('\u0000setting\u0000'))).toHaveLength(11);
    expect(kept.filter((key) => key.includes('\u0000model-default'))).toHaveLength(11);
    expect(kept).toContain(`${base}\u0000model-default`);
    expect(kept.filter((key) => key.includes('\u0000sessions-pin'))).toEqual([
      `${base}\u0000sessions-pin\u0000s11`,
      `${base}\u0000sessions-pin`,
    ]);
  });

  // Report: an opened review read its whole view again after each change of one file.
  it('reads only the frames that a held app view missed, or the whole view when they do not fit', async () => {
    const { base, target, frame } = viewCases.delta;
    const wire = (seq: number, patch: string) => ({
      id: 'live-one',
      title: 'Review',
      placement: 'attachment',
      seq,
      nodes: [{ id: 'change', type: 'diff', patch }],
    });
    const answers: unknown[] = [{ patches: [frame] }, { patches: [frame] }, { view: wire(2, target) }];
    const fetches = vi.fn(async (_url: string) => new Response(JSON.stringify(answers.shift())));
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const { liveViewFromWire } = await import('./live-view');
    const client = new GatewayClient(conn);
    const asked = (call: number) => new URL(fetches.mock.calls[call]![0]).searchParams.get('since');

    const read = await client.liveView('s1', 'live-one', undefined, liveViewFromWire(wire(1, base)));
    expect(asked(0)).toBe('1');
    expect(read).toMatchObject({ seq: 2, nodes: [{ patch: target }] });
    expect(fetches).toHaveBeenCalledTimes(1);
    // The edits are not for this string: the client reads the whole view.
    const other = await client.liveView('s1', 'live-one', undefined, liveViewFromWire(wire(1, `${base}+more\n`)));
    expect(other).toMatchObject({ seq: 2, nodes: [{ patch: target }] });
    expect(asked(2)).toBeNull();
  });

  it('sends group archive and restoration as PATCH requests', async () => {
    const fetches = vi.fn(async (_url: string, _init: RequestInit) =>
      new Response(JSON.stringify({ id: 'wallet', archived_at: null })),
    );
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await client.updateSpace('group/wallet', { archived: true });
    await client.updateSpace('group/wallet', { archived: false });

    for (const [index, archived] of [true, false].entries()) {
      const [url, init] = fetches.mock.calls[index]!;
      expect(String(url)).toContain('/v1/spaces/group%2Fwallet');
      expect(init.method).toBe('PATCH');
      expect(JSON.parse(String(init.body))).toEqual({ archived });
    }
  });

  // Filing changes membership, never the execution state or the active turn.
  it('adds and removes running, idle and stopped sessions without stopping a turn', async () => {
    const rows = [
      { id: 'running', status: 'running', live: true, current_turn_id: 'turn-running' },
      { id: 'idle', status: 'idle', live: false, current_turn_id: null },
      { id: 'stopped', status: 'suspended', live: false, current_turn_id: null },
    ];
    const fetches = vi.fn(async (url: string, init: RequestInit) => {
      const source = rows.find((row) => url.endsWith(`/v1/sessions/${row.id}/spaces/group%2Fwallet`))!;
      return new Response(
        JSON.stringify({ ...source, space_ids: init.method === 'PUT' ? ['other', 'group/wallet'] : ['other'], root: '/CryptoSafe' }),
      );
    });
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    for (const row of rows) {
      const added = await client.setSessionInSpace(row.id, 'group/wallet', true);
      expect(added).toMatchObject({ ...row, space_ids: ['other', 'group/wallet'] });
      const removed = await client.setSessionInSpace(row.id, 'group/wallet', false);
      expect(removed).toMatchObject({ ...row, space_ids: ['other'] });
    }
    expect(fetches.mock.calls.map(([, init]) => init.method)).toEqual(['PUT', 'DELETE', 'PUT', 'DELETE', 'PUT', 'DELETE']);
    expect(fetches.mock.calls.every(([, init]) => init.body == null)).toBe(true);
  });

  it('never reuses a project validator for a different draft overlay', async () => {
    const fetches = vi.fn().mockImplementation(() =>
      Promise.resolve(
        new Response(JSON.stringify({ sessions, total: 1 }), { headers: { ETag: '"head"' } }),
      ),
    );
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const drafts = await import('./draft-messages');
    const client = new GatewayClient(conn);
    const root = '/Users/dev/alpha';
    await client.listProjectPage(root, 15, '', new Map(), undefined, true);
    drafts.writeDraftMessage(drafts.draftMessageKey(client.base, 'session-2'), {
      text: 'Unsent work',
    });
    expect(client.heldProjectPage(root, 15, '', new Map())).toBeNull();
    await client.listProjectPage(root, 15, '', new Map(), undefined, true);
    expect(String(fetches.mock.calls[1][0])).toContain('dirty=session-2');
    expect(new Headers(fetches.mock.calls[1][1].headers).get('If-None-Match')).toBeNull();
  });

  it('replaces a saved validator when the new head has no ETag', async () => {
    const fetches = vi
      .fn()
      .mockResolvedValueOnce(
        new Response(JSON.stringify({ sessions, total: 1 }), {
          headers: { ETag: '"old"' },
        }),
      )
      .mockResolvedValueOnce(new Response(JSON.stringify({ sessions: [], total: 0 })));
    vi.stubGlobal('fetch', fetches);
    const gateway = await import('./gateway');
    const client = new gateway.GatewayClient(conn);
    const root = '/Users/dev/alpha';
    const pins = new Map();
    await client.listProjectPage(root, 15, '', pins, undefined, true);
    const empty = await client.listProjectPage(root, 15, '', pins, undefined, true);
    gateway.persistGatewayCaches();

    vi.resetModules();
    const cold = new (await import('./gateway')).GatewayClient(conn);
    expect(cold.heldProjectPage(root, 15, '', new Map())).toEqual(empty);
    const reload = vi.fn().mockImplementation((_url: string, init: RequestInit) => {
      expect(new Headers(init.headers).get('If-None-Match')).toBeNull();
      return Promise.resolve(new Response(JSON.stringify({ sessions: [], total: 0 })));
    });
    vi.stubGlobal('fetch', reload);
    await cold.listProjectPage(root, 15, '', new Map(), undefined, true);
    expect(reload).toHaveBeenCalledOnce();
  });

  it.each(['forget', 'rename', 'star'])(
    'invalidates only affected project heads after %s',
    async (action) => {
      const { GatewayClient } = await import('./gateway');
      const client = new GatewayClient(conn);
      const other = new GatewayClient({ url: 'http://second.example.com' });
      const root = '/Users/dev/alpha';
      const beta = '/Users/dev/beta';
      vi.stubGlobal(
        'fetch',
        vi.fn().mockImplementation(() =>
          Promise.resolve(
            new Response(JSON.stringify({ sessions, total: 1 }), { headers: { ETag: '"head"' } }),
          ),
        ),
      );
      await client.listProjectPage(root, 15, '', new Map(), undefined, true);
      const otherPage = await other.listProjectPage(root, 15, '', new Map(), undefined, true);
      vi.stubGlobal(
        'fetch',
        vi.fn().mockImplementation(() =>
          Promise.resolve(
            new Response(JSON.stringify({ sessions: [{ id: 'untouched' }], total: 1 }), {
              headers: { ETag: '"beta"' },
            }),
          ),
        ),
      );
      const betaPage = await client.listProjectPage(beta, 15, '', new Map(), undefined, true);
      vi.stubGlobal(
        'fetch',
        vi.fn().mockResolvedValue(
          new Response(JSON.stringify({ ...sessions[0], title: 'Changed', favorite_rank: 1 })),
        ),
      );
      if (action === 'forget') client.forgetSession('session-1');
      else if (action === 'rename') await client.renameSession('session-1', 'Changed');
      else await client.setSessionFavorite('session-1', true);
      expect(client.heldProjectPage(root, 15, '', new Map())).toBeNull();
      expect(client.heldProjectPage(beta, 15, '', new Map())).toBe(betaPage);
      expect(other.heldProjectPage(root, 15, '', new Map())).toBe(otherPage);
    },
  );
});

describe('GatewayClient canonical queued turn state', () => {
  it('rejects an incomplete session response without caching it or making a fallback request', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValue(new Response(JSON.stringify({ id: 'session-1', title: 'Session' })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await expect(client.session('session-1', undefined, true)).rejects.toThrow(
      'Gateway response omitted queued_turns',
    );
    expect(fetchMock).toHaveBeenCalledOnce();
    expect(client.cachedSession('session-1')).toBeNull();
  });

  // Regression, Vis session 57dfea5e-0c2d-4190-a82c-0e1992e352c3: the session
  // response restored queued rows without the hold that made them actionable.
  it('caches the paused marker beside the queued rows from one session response', async () => {
    vi.stubGlobal(
      'fetch',
      vi.fn().mockResolvedValue(
        new Response(
          JSON.stringify({
            id: 'session-1',
            title: 'Session',
            queued_turns: [
              { turn_id: 'waiting', status: 'queued', request: 'Run this after recovery' },
            ],
            queue_paused: { reason: 'turn_failed', held: 1 },
          }),
        ),
      ),
    );
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await client.session('session-1', undefined, true);

    expect(client.cachedQueuedTurns('session-1')?.[0]?.turnId).toBe('waiting');
    expect(client.cachedQueuePaused('session-1')).toEqual({ reason: 'turn_failed', held: 1 });
  });
});
// The one fact about its own list the gateway cannot know is which sessions are
// holding words typed on THIS device. It is SENT — and a window whose ETag was
// issued while the overlay said one thing must never answer a list asked for
// with another, or the row just typed into stays missing until something else
// moves.
describe('GatewayClient session-list overlay', () => {
  it('sends the sessions holding unsent words, and re-asks when they change', async () => {
    const answered = vi.fn().mockImplementation(() =>
      Promise.resolve(
        new Response(JSON.stringify({ sessions, total: 1, has_more: false }), {
          headers: { ETag: '"sessions-v1"' },
        }),
      ),
    );
    vi.stubGlobal('fetch', answered);
    const mod = await import('./gateway');
    const drafts = await import('./draft-messages');
    const client = new mod.GatewayClient(conn);

    await client.listSessions();
    expect(String(answered.mock.calls[0][0])).not.toContain('dirty=');

    drafts.writeDraftMessage(drafts.draftMessageKey(client.base, 'session-2'), {
      text: 'half a thought',
    });
    await client.listSessions();

    expect(String(answered.mock.calls[1][0])).toContain('dirty=session-2');
    const init = answered.mock.calls[1][1] as RequestInit;
    expect(new Headers(init.headers).get('If-None-Match')).toBe(null);
  });
});

// Regression, user report (paraphrased: "opening the session list fires request after
// request for every page, over and over, as though the totals kept accumulating"): the
// list DRAINED the machine — every window below the head, on every poll — and then re-cut
// what came back into a page of ten. Measured against a 1192-session machine: 12 serial
// requests every ten seconds, eleven of them reporting that nothing had happened.
describe('GatewayClient session list', () => {
  const fleet = (count: number) =>
    Array.from({ length: count }, (_, index) => ({
      id: `session-${index}`,
      title: `Session ${index}`,
      // Freshest content first, which is the order the gateway ranks them in.
      modified_at: 1_000_000 - index,
    }));

  type Row = { id: string; title: string; modified_at: number };

  /**
   * The head window `url` asks for, validated as the gateway validates it: the ETag
   * covers the rows and the total, so a rename is a 200 and an untouched head is a 304.
   */
  const gateway = (rows: () => Row[]) =>
    vi.fn((url: string, init?: RequestInit) => {
      const limit = Number(
        new URL(url, 'http://gateway.example.com').searchParams.get('limit') ?? 100,
      );
      const page = rows().slice(0, limit);
      const etag = `"${rows().length}-${page.map((row) => `${row.id}@${row.title}`).join('|')}"`;
      if (new Headers(init?.headers).get('If-None-Match') === etag)
        return Promise.resolve(new Response(null, { status: 304, headers: { ETag: etag } }));
      return Promise.resolve(
        new Response(
          JSON.stringify({
            sessions: page,
            total: rows().length,
            has_more: page.length < rows().length,
            next_cursor: page.length
              ? `${page[page.length - 1]!.modified_at}:${page[page.length - 1]!.id}`
              : null,
          }),
          { headers: { ETag: etag } },
        ),
      );
    });

  it('reads ONE window however deep the machine is', async () => {
    const rows = fleet(1192);
    const fetched = gateway(() => rows);
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');

    const list = await new GatewayClient(conn).listSessions();

    // One request, and never an `after=`: what is below the head is answered BESIDE
    // the window (`total`, `overview`, `awaiting`) or by the project's own page.
    expect(fetched).toHaveBeenCalledTimes(1);
    expect(String(fetched.mock.calls[0]![0])).not.toContain('after=');
    // ONE window is whatever limit the client asked for, and never the fleet: the
    // size is the client's to choose, the "one page, not 1192 rows" is the contract.
    const asked = Number(
      new URL(String(fetched.mock.calls[0]![0]), 'http://gateway.example.com').searchParams.get(
        'limit',
      ),
    );
    expect(asked).toBeLessThan(rows.length);
    expect(list).toHaveLength(asked);
    expect(list[0]?.id).toBe('session-0');
  });

  it('takes the window the gateway re-cut when a row moved', async () => {
    let rows = fleet(1192);
    const fetched = gateway(() => rows);
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const first = await client.listSessions();
    // The oldest session finishes a turn and ranks to the very top. The head is a
    // WINDOW of the gateway's own ordering, so it comes back re-cut, not spliced here.
    rows = [{ ...rows[1191]!, modified_at: 2_000_000 }, ...rows.slice(0, 1191)];
    const second = await client.listSessions();

    expect(second).not.toBe(first);
    expect(second[0]?.id).toBe('session-1191');
    const asked = Number(
      new URL(String(fetched.mock.calls[1]![0]), 'http://gateway.example.com').searchParams.get(
        'limit',
      ),
    );
    expect(second).toHaveLength(asked);
    // Still one request per poll, and every row served once.
    expect(fetched).toHaveBeenCalledTimes(2);
    expect(new Set(second.map((row) => row.id)).size).toBe(second.length);
  });
});

// The transcript cache is a per-machine working set: recently opened sessions
// remain instant, while one busy gateway cannot evict another gateway's history.
describe('GatewayClient rolling transcript cache', () => {
  const transcriptResponse = (sid: string) =>
    new Response(
      JSON.stringify({
        turns: [{ turn_id: `turn-${sid}`, status: 'completed' }],
        total: 1,
        offset: 0,
        has_more: false,
      }),
    );

  it('keeps the ten most recently used transcripts on each machine', async () => {
    vi.stubGlobal(
      'fetch',
      vi.fn((input: string) => {
        const match = new URL(String(input)).pathname.match(/\/v1\/sessions\/([^/]+)\/transcript/);
        return Promise.resolve(transcriptResponse(decodeURIComponent(match?.[1] ?? 'missing')));
      }),
    );
    const { GatewayClient, persistGatewayCaches } = await import('./gateway');
    const first = new GatewayClient(conn);
    const second = new GatewayClient({ url: 'http://second.example.com:7890' });

    for (let index = 1; index <= 10; index += 1) {
      await first.transcript(`session-${index}`);
    }
    await second.transcript('other-session');
    expect(first.cachedTranscript('session-1')?.map((turn) => turn.turn_id)).toEqual(['turn-session-1']);

    await first.transcript('session-11');

    expect(first.cachedTranscript('session-2')).toBeNull();
    expect(first.cachedTranscript('session-1')?.map((turn) => turn.turn_id)).toEqual(['turn-session-1']);
    expect(first.cachedTranscript('session-11')?.map((turn) => turn.turn_id)).toEqual(['turn-session-11']);
    expect(second.cachedTranscript('other-session')?.map((turn) => turn.turn_id)).toEqual([
      'turn-other-session',
    ]);

    persistGatewayCaches();
    vi.resetModules();
    const cold = await import('./gateway');
    const coldFirst = new cold.GatewayClient(conn);
    const coldSecond = new cold.GatewayClient({ url: 'http://second.example.com:7890' });
    expect(coldFirst.cachedTranscript('session-2')).toBeNull();
    expect(coldFirst.cachedTranscript('session-1')?.map((turn) => turn.turn_id)).toEqual(['turn-session-1']);
    expect(coldFirst.cachedTranscript('session-11')?.map((turn) => turn.turn_id)).toEqual([
      'turn-session-11',
    ]);
    expect(coldSecond.cachedTranscript('other-session')?.map((turn) => turn.turn_id)).toEqual([
      'turn-other-session',
    ]);
  });

  it('prefetches active transcripts behind the session-list response', async () => {
    const rows = [
      {
        id: 'active-session',
        title: 'Active',
        live: true,
        turn_count: 1,
        modified_at: '2026-08-15T12:00:00Z',
      },
      {
        id: 'idle-session',
        title: 'Idle',
        live: false,
        turn_count: 1,
        modified_at: '2026-08-15T11:00:00Z',
      },
    ];
    let releaseTranscript!: (response: Response) => void;
    const pendingTranscript = new Promise<Response>((resolve) => {
      releaseTranscript = resolve;
    });
    const fetched = vi.fn((input: string) => {
      const path = new URL(String(input)).pathname;
      if (path.endsWith('/transcript')) return pendingTranscript;
      return Promise.resolve(
        new Response(JSON.stringify({ sessions: rows, total: rows.length, has_more: false })),
      );
    });
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await expect(client.listSessions()).resolves.toHaveLength(2);
    expect(client.cachedTranscript('active-session')).toBeNull();
    expect(
      fetched.mock.calls.some(([url]) => String(url).includes('/active-session/transcript')),
    ).toBe(true);
    expect(
      fetched.mock.calls.some(([url]) => String(url).includes('/idle-session/transcript')),
    ).toBe(false);

    releaseTranscript(
      new Response(
        JSON.stringify({
          turns: [{ turn_id: 'turn-active-session', status: 'running' }],
          total: 1,
          offset: 0,
          has_more: false,
        }),
      ),
    );
    await vi.waitFor(() =>
      expect(client.cachedTranscript('active-session')?.map((turn) => turn.turn_id)).toEqual([
        'turn-active-session',
      ]),
    );
    await client.listSessions();
    await Promise.resolve();

    expect(
      fetched.mock.calls.filter(([url]) => String(url).includes('/active-session/transcript')),
    ).toHaveLength(1);
  });

  // Regression, Vis session 448b3266-8836-4115-9cf5-6ed0679aa2f9: the list painted
  // NEW as soon as a running row settled, while its finished transcript still needed a
  // round trip after the row was pressed.
  it('warms a newly settled transcript before returning its NEW row', async () => {
    let settled = false;
    let transcriptReads = 0;
    let releaseFinished!: (response: Response) => void;
    const finishedTranscript = new Promise<Response>((resolve) => {
      releaseFinished = resolve;
    });
    const fetched = vi.fn((input: string) => {
      const path = new URL(String(input)).pathname;
      if (path.endsWith('/transcript')) {
        transcriptReads += 1;
        if (transcriptReads === 1) {
          return Promise.resolve(
            new Response(
              JSON.stringify({
                turns: [
                  { turn_id: 'turn-1', status: 'completed' },
                  { turn_id: 'turn-2', status: 'running' },
                ],
                total: 2,
                offset: 0,
                has_more: false,
              }),
            ),
          );
        }
        if (transcriptReads === 2)
          return Promise.resolve(new Response('warming failed', { status: 503 }));
        return finishedTranscript;
      }
      const row = {
        id: 'news-session',
        title: 'News',
        live: !settled,
        status: settled ? 'idle' : 'running',
        turn_count: 2,
        modified_at: settled ? '2026-08-15T12:01:00Z' : '2026-08-15T12:00:00Z',
      };
      return Promise.resolve(
        new Response(JSON.stringify({ sessions: [row], total: 1, has_more: false })),
      );
    });
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await client.listSessions();
    await vi.waitFor(() =>
      expect(client.cachedTranscript('news-session')?.map((turn) => turn.turn_id)).toEqual([
        'turn-1',
        'turn-2',
      ]),
    );

    settled = true;
    const held = await client.listSessions();
    expect(held[0]?.live).toBe(true);
    expect(client.cachedTranscript('news-session')?.at(-1)?.status).toBe('running');
    let listReturned = false;
    const completedList = client.listSessions().then((rows) => {
      listReturned = true;
      return rows;
    });

    await vi.waitFor(() => expect(transcriptReads).toBe(3));
    expect(listReturned).toBe(false);
    expect(client.cachedTranscript('news-session')?.at(-1)?.status).toBe('running');

    releaseFinished(
      new Response(
        JSON.stringify({
          turns: [
            { turn_id: 'turn-1', status: 'completed' },
            { turn_id: 'turn-2', status: 'completed' },
          ],
          total: 2,
          offset: 0,
          has_more: false,
        }),
      ),
    );

    const rows = await completedList;
    expect(rows[0]?.live).toBe(false);
    expect(client.cachedTranscript('news-session')?.at(-1)?.status).toBe('completed');
  });
});

// Regression: slash discovery used a gateway-global route, so the palette was resolved
// against the daemon's launch directory instead of the open session's nested project.
describe('GatewayClient session slash palette', () => {
  it('requests slash commands in the session scope', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValue(
        new Response(
          JSON.stringify({ slashes: { commands: [{ name: '/impeccable init', doc: 'Initialize' }] } }),
        ),
      );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    expect(await client.slashes('session-1')).toEqual([{ name: '/impeccable init', doc: 'Initialize' }]);
    expect(fetchMock).toHaveBeenCalledExactlyOnceWith(
      `${conn.url}/v1/sessions/session-1?include=slashes&channel=web`, expect.anything(),
    );
  });
});

// A path in a transcript names a file on the machine that RAN the step: this device
// holds the words, that one holds the tree and the editor, so the press is posted back.
describe('GatewayClient session file opening', () => {
  it('asks the session machine to open one session path', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValue(
        new Response(JSON.stringify({ path: '/Users/ana/vis/AGENTS.md', is_open: true })),
      );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const opened = await client.openPath('session-1', '~/vis/AGENTS.md');

    expect(String(fetchMock.mock.calls[0]?.[0])).toContain(
      '/v1/sessions/session-1/fs/actions/open',
    );
    expect(fetchMock.mock.calls[0]?.[1]).toMatchObject({ method: 'POST' });
    expect(JSON.parse(String(fetchMock.mock.calls[0]?.[1]?.body))).toEqual({
      path: '~/vis/AGENTS.md',
    });
    expect(opened).toEqual({ path: '/Users/ana/vis/AGENTS.md', is_open: true });
  });

  it('reads a bounded window of one session file, around a line', async () => {
    const answer = JSON.stringify({
      kind: 'text',
      path: '/Users/ana/vis/AGENTS.md',
      line: 40,
      first_line: 1,
      lines: ['first'],
      is_truncated: false,
      size_bytes: 12,
    });
    const fetchMock = vi.fn().mockImplementation(() => Promise.resolve(new Response(answer)));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const read = await client.readPath('session-1', 'src/app.ts', 40);

    expect(String(fetchMock.mock.calls[0]?.[0])).toContain(
      '/v1/sessions/session-1/fs/file?path=src%2Fapp.ts&line=40',
    );
    expect(fetchMock.mock.calls[0]?.[1]).toMatchObject({ method: 'GET' });
    expect(read).toMatchObject({ kind: 'text', lines: ['first'] });

    await client.readPath('session-1', 'src/app.ts');
    expect(String(fetchMock.mock.calls[1]?.[0])).not.toContain('line=');
  });
});

// Regression: the gateway scoped POST /v1/sessions/:sid/cancel-current to the
// idempotency_key its submitter sent, and the app sent none — so every Stop in the
// mobile app and the web answered 409 :not-owner and the turn kept running.
it('reads the full display request from the named turn row', async () => {
  const fetchMock = vi.fn(async () => Response.json({
    status: 'streaming', request: 'Expanded engine request', display_request: 'Full visible request',
  }));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);

  await expect(client.turnStatus('session-1', 'turn-1')).resolves.toMatchObject({
    status: 'streaming', request: 'Full visible request',
  });
  expect(fetchMock).toHaveBeenCalledExactlyOnceWith(`${conn.url}/v1/sessions/session-1/turns/turn-1`, expect.anything());
});

describe('GatewayClient turn cancellation', () => {
  it('cancels the current turn under the correlation id it submitted with', async () => {
    const fetchMock = vi
      .fn()
      .mockImplementation(() =>
        Promise.resolve(new Response(JSON.stringify({ turn_id: 'turn-1' }))),
      );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await client.submitTurn('session-1', 'hello');
    await client.cancelCurrentTurn('session-1');

    const submitBody = JSON.parse(String(fetchMock.mock.calls[0]?.[1]?.body));
    const cancelBody = JSON.parse(String(fetchMock.mock.calls[1]?.[1]?.body));
    expect(String(fetchMock.mock.calls[1]?.[0])).toContain('/v1/sessions/session-1/cancel-current');
    expect(submitBody.idempotency_key).toMatch(/\S/);
    expect(cancelBody.idempotency_key).toBe(submitBody.idempotency_key);
  });

  // Regression #299: non-loopback HTTP has getRandomValues but no randomUUID.
  it('submits and cancels turns over non-secure HTTP', async () => {
    vi.stubGlobal('crypto', {
      getRandomValues: globalThis.crypto.getRandomValues.bind(globalThis.crypto),
    });
    const fetchMock = vi
      .fn()
      .mockImplementation(() =>
        Promise.resolve(new Response(JSON.stringify({ turn_id: 'turn-1' }))),
      );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await client.submitTurn('session-1', 'hello');
    await client.cancelCurrentTurn('session-1');
    await client.submitTurn('session-1', 'another message');

    const first = JSON.parse(String(fetchMock.mock.calls[0]?.[1]?.body));
    const cancel = JSON.parse(String(fetchMock.mock.calls[1]?.[1]?.body));
    const second = JSON.parse(String(fetchMock.mock.calls[2]?.[1]?.body));
    expect(first.idempotency_key).toMatch(
      /^companion:[0-9a-f]{8}-[0-9a-f]{4}-4[0-9a-f]{3}-[89ab][0-9a-f]{3}-[0-9a-f]{12}$/,
    );
    expect(first.request).toBe('hello');
    expect(cancel.idempotency_key).toBe(first.idempotency_key);
    expect(second.idempotency_key).not.toBe(first.idempotency_key);
  });

  it('captures per-turn submission options', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValue(new Response(JSON.stringify({ turn_id: 'turn-fast' })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    await new GatewayClient(conn).submitTurn('session-1', 'hello', {
      extraBody: { service_tier: 'priority' },
      turnFeatures: { voice_projection: true },
    });

    const body = JSON.parse(String(fetchMock.mock.calls[0]?.[1]?.body));
    expect(body.extra_body).toEqual({ service_tier: 'priority' });
    expect(body.turn_features).toEqual({ voice_projection: true });
  });

  it('orders sends through upload retries without blocking another session', async () => {
    const posts: string[] = [];
    let uploads = 0;
    vi.stubGlobal('fetch', async (url: string, init: RequestInit) => {
      if (url.includes('/attachments?')) return Response.json({ upload_id: String(++uploads), size: 3 });
      const { request } = JSON.parse(String(init.body));
      posts.push(request);
      if (request === 'listen' && uploads === 1) {
        return Response.json({ error: { type: 'invalid-upload', upload_ids: ['1'] } }, { status: 400 });
      }
      return Response.json({ turn_id: request });
    });
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    await Promise.all([
      client.submitTurn('session-1', 'listen', {
        attachments: [{ filename: 'clip.wav', media_type: 'audio/wav', base64: 'YWJj', native_input: true }],
      }),
      client.submitTurn('session-1', 'next'),
      client.submitTurn('session-2', 'independent'),
    ]);
    expect(posts).toEqual(['independent', 'listen', 'listen', 'next']);
  });

  it('unblocks the next send after an upload fails', async () => {
    vi.stubGlobal('fetch', async (url: string) => url.includes('/attachments?')
      ? Response.json({}, { status: 413 })
      : Response.json({ turn_id: 'next' }));
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const first = client.submitTurn('session-1', 'listen', {
      attachments: [{ filename: 'clip.wav', media_type: 'audio/wav', base64: 'YWJj' }],
    });
    const next = client.submitTurn('session-1', 'next');
    await expect(first).rejects.toThrow();
    await expect(next).resolves.toMatchObject({ turn_id: 'next' });
  });

  it('keeps the native recording flag on the upload reference', async () => {
    const fetchMock = vi.fn()
      .mockResolvedValueOnce(Response.json({ upload_id: 'recording', size: 3 }))
      .mockResolvedValueOnce(Response.json({ turn_id: 'spoken' }));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    await new GatewayClient(conn).submitTurn('session-1', 'listen', {
      attachments: [{ filename: 'clip.wav', media_type: 'audio/wav', base64: 'YWJj', native_input: true }],
    });
    expect(JSON.parse(fetchMock.mock.calls[1][1].body).attachments[0]).toMatchObject({
      upload_id: 'recording', native_input: true,
    });
  });

  it('uploads attachment bytes before submitting only opaque references', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValueOnce(new Response(JSON.stringify({ upload_id: 'upload-1', size: 3 })))
      .mockResolvedValueOnce(new Response(JSON.stringify({ turn_id: 'turn-media' })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    await new GatewayClient(conn).submitTurn('session-1', 'inspect', {
      attachments: [
        {
          filename: 'tiny.png',
          media_type: 'image/png',
          base64: 'data:image/png;base64,YWJj',
          reference: '[IMAGE #7]',
        },
      ],
    });

    expect(String(fetchMock.mock.calls[0]?.[0])).toContain('/v1/sessions/session-1/attachments');
    expect(fetchMock.mock.calls[0]?.[1]?.body).toBeInstanceOf(Blob);
    expect(await (fetchMock.mock.calls[0]![1]!.body as Blob).text()).toBe('abc');
    const submitBody = JSON.parse(String(fetchMock.mock.calls[1]?.[1]?.body));
    expect(submitBody.attachments).toEqual([
      {
        upload_id: 'upload-1',
        filename: 'tiny.png',
        media_type: 'image/png',
        size: 3,
        reference: '[IMAGE #7]',
      },
    ]);
    expect(JSON.stringify(submitBody)).not.toContain('YWJj');
  });

  it('refreshes transcription metadata without downloading audio again', async () => {
    const fetchMock = vi.fn().mockResolvedValue(
      new Response(
        JSON.stringify({
          attachments: [
            {
              filename: 'memo.m4a',
              media_type: 'audio/mp4',
              transcription: 'ready words',
            },
          ],
        }),
      ),
    );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    client.rememberSentAttachments('session-1', 'turn-audio', [
      {
        filename: 'memo.m4a',
        media_type: 'audio/mp4',
        base64: 'AAAAIGZ0eXBNNEEg',
      },
    ]);

    const rows = await client.fetchTurnAttachments('session-1', 'turn-audio', undefined, true);

    expect(String(fetchMock.mock.calls[0]?.[0])).toContain('transcription_only=true');
    expect(rows[0]?.base64).toBe('AAAAIGZ0eXBNNEEg');
    expect(rows[0]?.transcription).toBe('ready words');
  });

  it('does not reuse a metadata read that started before the attachment update', async () => {
    const row = { id: 'a1', filename: 'talk.m4a', media_type: 'audio/mp4' };
    let release!: (response: Response) => void;
    const fetchMock = vi.fn()
      .mockImplementationOnce(() => new Promise<Response>((resolve) => { release = resolve; }))
      .mockResolvedValueOnce(Response.json({ attachments: [{ ...row, duration: 12 }] }));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const poll = client.fetchTurnAttachments('session-1', 'turn-1', undefined, true);
    const event = client.fetchTurnAttachments('session-1', 'turn-1', undefined, true, true);
    release(Response.json({ attachments: [row] }));
    expect(await poll).toEqual([row]);
    expect(await event).toEqual([{ ...row, duration: 12 }]);
    expect(fetchMock).toHaveBeenCalledTimes(2);
  });

  it('does not reuse the original recording bytes after the stored format and size change', async () => {
    const row = { id: 'a1', filename: 'talk.wav', media_type: 'audio/mp4', size: 32, duration: 12, peaks: [0, 100] };
    const fetchMock = vi.fn().mockResolvedValueOnce(Response.json({ attachments: [row] }))
      .mockResolvedValueOnce(new Response('compacted bytes', { headers: { 'Content-Type': row.media_type } }));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    client.rememberSentAttachments('session-1', 'turn-1', [{ ...row, media_type: 'audio/wav', size: 100, base64: 'AAAA' }]);

    const metadata = await client.fetchTurnAttachments('session-1', 'turn-1', undefined, true);
    expect(metadata).toEqual([row]);
    const blob = await client.fetchAttachmentBlob('session-1', 'turn-1', 'a1');
    expect(blob.type).toBe('audio/mp4');
    expect(await blob.text()).toBe('compacted bytes');
  });

  it('restores attachment metadata without bytes and still reads inline bytes for editing', async () => {
    const row = { id: 'a1', filename: 'talk.m4a', media_type: 'audio/mp4', size: 32_000_000 };
    const fetchMock = vi.fn(async (url: string) => new Response(JSON.stringify({
      attachments: [url.endsWith('?transcription_only=true') ? row : { ...row, base64: 'AAAA' }],
    })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const metadata = await client.fetchTurnAttachments('session-1', 'turn-1', undefined, true);
    const editable = await client.fetchTurnAttachments('session-1', 'turn-1');

    expect(metadata).toEqual([row]);
    expect(fetchMock.mock.calls.map(([url]) => new URL(url).search)).toEqual(['?transcription_only=true', '']);
    expect(editable).toEqual([{ ...row, base64: 'AAAA' }]);
  });

  it('keeps an older gateway path attachment inline without keeping other payloads', async () => {
    const pathImage = { filename: 'shot.png', media_type: 'image/png' };
    const recording = { id: 'a1', filename: 'talk.m4a', media_type: 'audio/mp4' };
    const fetchMock = vi.fn().mockResolvedValueOnce(new Response(JSON.stringify({
      attachments: [pathImage, recording],
    }))).mockResolvedValueOnce(new Response(JSON.stringify({
      attachments: [{ ...pathImage, base64: 'iVBORw0KGgo=' }, { ...recording, base64: 'AAAA' }],
    })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const rows = await client.fetchTurnAttachments('session-1', 'turn-1', undefined, true);

    expect(fetchMock.mock.calls.map(([url]) => new URL(url).search)).toEqual(['?transcription_only=true', '']);
    expect(rows).toEqual([{ ...pathImage, base64: 'iVBORw0KGgo=' }, recording]);
  });

  // Session 1fb27f24: a recording of a turn that was not stored yet has no id, and
  // each refresh of its metadata read its whole upload again.
  it('reads no bytes for a recording that has no id yet', async () => {
    const recording = { filename: 'talk.m4a', media_type: 'audio/mp4', size: 28_000_000 };
    const fetchMock = vi.fn(async (_url: string) => Response.json({ attachments: [recording] }));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    const rows = await client.fetchTurnAttachments('session-1', 'turn-1', undefined, true);

    expect(fetchMock.mock.calls.map(([url]) => new URL(String(url)).search)).toEqual(['?transcription_only=true']);
    expect(rows).toEqual([recording]);
  });

  // Session 475b983a-62be-400c-aaf7-ff7bb4822c88: a transcript row leaves large bytes
  // in the store, and the row that shows the attachment reads them.
  it('reads the bytes of one stored attachment by its id', async () => {
    const fetchMock = vi.fn().mockResolvedValue(new Response(new Uint8Array([0, 0, 0])));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    const bytes = await new GatewayClient(conn).fetchAttachmentBytes('session-1', 'turn-1', 'a1');

    expect(String(fetchMock.mock.calls[0]?.[0])).toContain('/v1/sessions/session-1/turns/turn-1/attachments/a1');
    expect(bytes).toBe('AAAA');
  });

  it('resolves a turn attachment ticket to a stream URL and maps only 404 to fallback', async () => {
    const path = '/v1/sessions/session-1/turns/turn-1/attachments/a1';
    const link = { content_url: `${path}?expires=123&ticket=abc`, expires_at: 123 };
    const schema = gatewaySchema.$defs.turn_attachment_link.properties;
    expect(link.content_url).toMatch(new RegExp(schema.content_url.pattern));
    expect(link.expires_at).toBeGreaterThanOrEqual(schema.expires_at.minimum);
    const fetchMock = vi.fn()
      .mockResolvedValueOnce(Response.json(link))
      .mockResolvedValueOnce(Response.json({ error: { type: 'not-found' } }, { status: 404 }))
      .mockResolvedValueOnce(Response.json({ error: { type: 'forbidden' } }, { status: 403 }));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await expect(client.turnAttachmentStreamUrl('session-1', 'turn-1', 'a1')).resolves.toBe(`${conn.url}${link.content_url}`);
    await expect(client.turnAttachmentStreamUrl('session-1', 'turn-1', 'a1')).resolves.toBeNull();
    await expect(client.turnAttachmentStreamUrl('session-1', 'turn-1', 'a1')).rejects.toMatchObject({ status: 403 });
    expect(fetchMock.mock.calls.map(([url]) => url)).toEqual(Array(3).fill(`${conn.url}${path}/link`));
  });

  it('keeps a downloaded attachment in a Blob without encoding base64', async () => {
    const fetchMock = vi.fn().mockResolvedValue(
      new Response(new Uint8Array([0, 128, 255]), { headers: { 'Content-Type': 'audio/mp4' } }),
    );
    vi.stubGlobal('fetch', fetchMock);
    const encode = vi.fn(() => { throw new Error('Unexpected base64 encoding'); });
    vi.stubGlobal('btoa', encode);
    const { GatewayClient } = await import('./gateway');

    const blob = await new GatewayClient(conn).fetchAttachmentBlob('session-1', 'turn-1', 'a1');

    expect(String(fetchMock.mock.calls[0]?.[0])).toContain('/v1/sessions/session-1/turns/turn-1/attachments/a1');
    expect(blob.type).toBe('audio/mp4');
    expect(new Uint8Array(await blob.arrayBuffer())).toEqual(new Uint8Array([0, 128, 255]));
    expect(encode).not.toHaveBeenCalled();
  });

  it('decodes a legacy JSON attachment into a Blob', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValueOnce(
        new Response(JSON.stringify({ error: { type: 'not-found', message: 'no such route' } }), { status: 404 }),
      )
      .mockResolvedValueOnce(
        new Response(JSON.stringify({ attachments: [{ id: 'a1', media_type: 'audio/mp4', base64: 'AID/' }] })),
      );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    const blob = await new GatewayClient(conn).fetchAttachmentBlob('session-1', 'turn-1', 'a1');

    expect(String(fetchMock.mock.calls[1]?.[0])).toContain('/v1/sessions/session-1/turns/turn-1/attachments?id=a1');
    expect(blob.type).toBe('audio/mp4');
    expect(new Uint8Array(await blob.arrayBuffer())).toEqual(new Uint8Array([0, 128, 255]));
  });

  it('reads one attachment from an older gateway with the JSON route', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValueOnce(
        new Response(JSON.stringify({ error: { type: 'not-found', message: 'no such route' } }), { status: 404 }),
      )
      .mockResolvedValueOnce(new Response(JSON.stringify({ attachments: [{ id: 'a1', base64: 'AAAA' }] })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    const bytes = await new GatewayClient(conn).fetchAttachmentBytes('session-1', 'turn-1', 'a1');

    expect(String(fetchMock.mock.calls[1]?.[0])).toContain('/v1/sessions/session-1/turns/turn-1/attachments?id=a1');
    expect(bytes).toBe('AAAA');
  });

  // Session 475b983a-62be-400c-aaf7-ff7bb4822c88: a 33 MB recording took 16.8 s to send
  // at 2 MB each second. The limit of a request is 30 s with its body, so a link of
  // 1 MB each second failed the same upload and the same read.
  it('gives a large upload the time that its bytes need', async () => {
    vi.useFakeTimers();
    const fetchMock = vi
      .fn()
      .mockImplementationOnce(
        () =>
          new Promise<Response>((resolve) => {
            setTimeout(
              () => resolve(new Response(JSON.stringify({ upload_id: 'upload-1', size: 1 }))),
              40_000,
            );
          }),
      )
      .mockResolvedValueOnce(new Response(JSON.stringify({ turn_id: 'turn-media' })));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    const outcome = new GatewayClient(conn)
      .submitTurn('session-1', 'listen', {
        attachments: [
          { filename: 'talk.m4a', media_type: 'audio/mp4', base64: btoa('a'.repeat(4 * 1024 * 1024)) },
        ],
      })
      .then(
        (turn) => turn,
        (error: Error) => error.message,
      );
    await vi.advanceTimersByTimeAsync(41_000);

    expect(await outcome).toMatchObject({ turn_id: 'turn-media' });
  });

  it('gives the read of a large attachment the time that its bytes need', async () => {
    vi.useFakeTimers();
    const fetchMock = vi.fn().mockImplementationOnce(
      () =>
        new Promise<Response>((resolve) => {
          setTimeout(
            () => resolve(new Response(new Uint8Array([0, 0, 0]))),
            40_000,
          );
        }),
    );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    const outcome = new GatewayClient(conn)
      .fetchAttachmentBytes('session-1', 'turn-1', 'a1', undefined, 33_208_749)
      .then(
        (bytes) => bytes,
        (error: Error) => error.message,
      );
    await vi.advanceTimersByTimeAsync(41_000);

    expect(await outcome).toBe('AAAA');
  });

  it('gives a long transcript export the time that its bytes need', async () => {
    vi.useFakeTimers();
    let sent = 0;
    const body = new ReadableStream<Uint8Array>({
      pull: (controller) =>
        new Promise<void>((resolve) => {
          setTimeout(() => {
            if (sent < 12) controller.enqueue(new Uint8Array(1024 * 1024).fill(97));
            else controller.close();
            sent += 1;
            resolve();
          }, 4_000);
        }),
    });
    vi.stubGlobal('fetch', vi.fn(async () => new Response(body)));
    const { GatewayClient } = await import('./gateway');

    const outcome = new GatewayClient(conn).transcriptMd('session-1').then(
      (markdown) => markdown.length,
      (error: Error) => error.message,
    );
    await vi.advanceTimersByTimeAsync(60_000);

    expect(await outcome).toBe(12 * 1024 * 1024);
  });

  // The app sent each upload plain: it could not read that the gateway inflates gzip.
  // A recording does not get smaller (measured: 33.21 MB to 32.44 MB), a text file does.
  it('sends an upload as gzip only when gzip makes it smaller and the gateway inflates it', async () => {
    const inflates = { headers: { 'Accept-Encoding': 'gzip' } };
    const fetchMock = vi.fn(async (url: string, _init?: RequestInit) =>
      String(url).includes('/attachments')
        ? new Response(JSON.stringify({ upload_id: 'upload-1', size: 1 }), inflates)
        : new Response(JSON.stringify({ turn_id: 'turn-1' }), inflates),
    );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const text = 'one line of a log file\n'.repeat(20_000);
    const noise = new Uint8Array(300 * 1024);
    for (let at = 0; at < noise.length; at += 65_536) crypto.getRandomValues(noise.subarray(at, at + 65_536));
    const attachments = [
      { filename: 'notes.txt', media_type: 'text/plain', base64: btoa(text) },
      {
        filename: 'talk.m4a',
        media_type: 'audio/mp4',
        base64: btoa(Array.from(noise, (byte) => String.fromCharCode(byte)).join('')),
      },
    ];
    const uploads = (filename: string) =>
      fetchMock.mock.calls
        .filter(([url]) => String(url).includes(`filename=${filename}`))
        .map(([, init]) => ({
          coding: new Headers(init?.headers).get('Content-Encoding'),
          body: init?.body as Blob,
        }));
    const client = new GatewayClient(conn);

    // The gateway has not answered yet: the app does not know that it inflates.
    await client.submitTurn('session-1', 'first', { attachments });
    await client.submitTurn('session-1', 'second', { attachments });

    const [plainNotes, packedNotes] = uploads('notes.txt');
    expect(plainNotes?.coding).toBeNull();
    expect(packedNotes?.coding).toBe('gzip');
    expect(packedNotes!.body.size).toBeLessThan(text.length / 10);
    const inflated = packedNotes!.body.stream().pipeThrough(new DecompressionStream('gzip'));
    expect(await new Response(inflated).text()).toBe(text);
    const [, laterTalk] = uploads('talk.m4a');
    expect(laterTalk?.coding).toBeNull();
    expect(laterTalk?.body.size).toBe(noise.length);
  });

  it('asks the gateway for a turn whose cached rows have no bytes', async () => {
    const fetchMock = vi.fn().mockResolvedValue(
      new Response(
        JSON.stringify({
          attachments: [{ id: 'a1', filename: 'talk.m4a', media_type: 'audio/mp4', base64: 'AAAA' }],
        }),
      ),
    );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    client.rememberSentAttachments('session-1', 'turn-1', [
      { id: 'a1', filename: 'talk.m4a', media_type: 'audio/mp4' },
    ]);

    const rows = await client.fetchTurnAttachments('session-1', 'turn-1');

    expect(rows[0]?.base64).toBe('AAAA');
  });

  it('cancels a known turn by id, which needs no correlation id', async () => {
    const fetchMock = vi.fn().mockResolvedValue(new Response(JSON.stringify({})));
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');

    await new GatewayClient(conn).cancelTurn('session-1', 'turn-1');

    expect(String(fetchMock.mock.calls[0]?.[0])).toContain(
      '/v1/sessions/session-1/turns/turn-1/cancel',
    );
  });
});

// Reported from a phone: the sessions list says a session has been answered, but
// opening it paints the transcript from before that answer and never corrects
// itself. The body a `transcript` read wrote was stamped with the session row
// the CACHE happened to hold at that moment — a row that can already describe a
// turn the body does not contain — so every later `transcriptIfMoved` answered
// "nothing moved" about a transcript that was missing the newest turn.
describe('GatewayClient transcript revalidation', () => {
  it('does not stamp a transcript page with a session row that outruns it', async () => {
    const answered = sessionRow({
      id: 'session-1',
      title: 'Cached session',
      live: false,
      current_turn_id: null,
      turn_count: 2,
      server_time_ms: 0,
      modified_at: Date.parse('2026-08-14T03:00:02Z'),
    });
    const stale = [{ turn_id: 'turn-1', request: 'first', status: 'completed' }];
    const fresh = [...stale, { turn_id: 'turn-2', request: 'second', status: 'completed' }];
    let turns = stale;
    vi.stubGlobal(
      'fetch',
      vi
        .fn()
        .mockImplementation((url: string) =>
          Promise.resolve(
            new Response(
              JSON.stringify(
                String(url).includes('/transcript')
                  ? { turns, total: turns.length, offset: 0, has_more: false }
                  : answered,
              ),
            ),
          ),
        ),
    );
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    // The list already knows the session was answered; the transcript read that
    // follows still comes back one turn short.
    await client.session('session-1');
    await client.transcript('session-1');
    expect(client.cachedTranscript('session-1')).toHaveLength(1);

    // Re-opening the session must go and fetch, not trust that stamp.
    turns = fresh;
    expect(await client.transcriptIfMoved('session-1', answered)).toHaveLength(2);
  });

  // Audit of Companion polls: the 5 s reconcile reread the transcript page on every
  // tick of a running turn, because a cached 'running' row always counted as moved.
  // The row still naming that turn as live is no news; the row letting it go is.
  it('rereads a running placeholder only once the row no longer names it live', async () => {
    const running = sessionRow({
      id: 'session-1',
      title: 'Running',
      live: true,
      current_turn_id: 'turn-1',
      turn_count: 1,
      server_time_ms: 0,
      modified_at: Date.parse('2026-08-14T03:00:00Z'),
    });
    const fetched = vi.fn((url: string) =>
      Promise.resolve(
        new Response(
          JSON.stringify(
            String(url).includes('/transcript')
              ? { turns: [{ turn_id: 'turn-1', status: 'running' }], total: 1, offset: 0 }
              : running,
          ),
        ),
      ),
    );
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const pages = () => fetched.mock.calls.filter(([url]) => String(url).includes('/transcript'));

    expect(await client.transcriptIfMoved('session-1', running)).toHaveLength(1);
    expect(await client.transcriptIfMoved('session-1', running)).toBeNull();
    expect(pages()).toHaveLength(1);

    const settled = { ...running, live: false, current_turn_id: null };
    expect(await client.transcriptIfMoved('session-1', settled)).toHaveLength(1);
    expect(pages()).toHaveLength(2);
  });
});

// Regression, this Vis session (paraphrased: "switching between sessions on the web is
// very slow"): a cold open asked for its transcript only after the screen's own polls
// had filled this gateway's four request slots, so it waited out whole round trips.
describe('GatewayClient opening a session', () => {
  const page = (sid: string) =>
    new Response(
      JSON.stringify({
        turns: [{ turn_id: `turn-${sid}`, status: 'completed' }],
        total: 1,
        offset: 0,
        has_more: false,
      }),
    );

  it('reads the opening transcript while queued polls wait for their slots', async () => {
    const paths: string[] = [];
    const held: Array<() => void> = [];
    vi.stubGlobal(
      'fetch',
      vi.fn((input: string) => {
        const url = new URL(String(input));
        paths.push(url.pathname);
        if (url.pathname.endsWith('/transcript')) return Promise.resolve(page('session-1'));
        return new Promise<Response>((resolve) => held.push(() => resolve(new Response('{}'))));
      }),
    );
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    // Two polls take the slots that polls may use, and five more queue behind them.
    for (let index = 0; index < 7; index += 1) void client.status().catch(() => null);
    await vi.waitFor(() => expect(paths).toHaveLength(2));
    const opening = client.openingTranscript('session-1');

    await vi.waitFor(() => expect(paths).toHaveLength(3));
    expect(paths[2]).toBe('/v1/sessions/session-1/transcript');
    expect((await opening).map((turn) => turn.turn_id)).toEqual(['turn-session-1']);
    for (const release of held.splice(0)) release();
  });

  it('joins the transcript read its row started instead of asking again', async () => {
    let answer: (() => void) | undefined;
    const fetch = vi.fn(
      () => new Promise<Response>((resolve) => (answer = () => resolve(page('session-1')))),
    );
    vi.stubGlobal('fetch', fetch);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const row = sessionRow({
      id: 'session-1',
      title: 'Reached for',
      live: false,
      turn_count: 1,
      modified_at: Date.parse('2026-08-15T12:00:00Z'),
    }) as Session;

    client.warmTranscript(row);
    const opening = client.openingTranscript('session-1');
    await vi.waitFor(() => expect(fetch).toHaveBeenCalledTimes(1));
    answer?.();

    expect((await opening).map((turn) => turn.turn_id)).toEqual(['turn-session-1']);
    expect(fetch).toHaveBeenCalledTimes(1);
  });
});

// A cloned voice IS a recording, so "create a voice" is an upload: the clip has to
// reach the gateway as ITSELF, and everything said about it rides in the query.
describe('GatewayClient imported voices', () => {
  it('posts the recording verbatim to the machine, not to a session', async () => {
    const fetchMock = vi
      .fn()
      .mockResolvedValue(
        new Response(
          JSON.stringify({ voice: { id: 'my-own', label: 'My Own', is_imported: true } }),
          { status: 201 },
        ),
      );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const clip = new Blob([new Uint8Array([82, 73, 70, 70])], { type: 'audio/wav' });

    const voice = await new GatewayClient(conn).importSpeechVoice(
      clip,
      {
        name: 'My Own',
        lang: 'en-GB',
        text: 'what the clip says',
      },
      { engine: 'zonos3-local' },
    );

    const [url, init] = fetchMock.mock.calls[0] ?? [];
    const asked = new URL(String(url));
    expect(asked.pathname).toBe('/v1/speech/voices');
    expect(asked.searchParams.get('name')).toBe('My Own');
    expect(asked.searchParams.get('lang')).toBe('en-GB');
    expect(asked.searchParams.get('text')).toBe('what the clip says');
    expect(asked.searchParams.get('engine')).toBe('zonos3-local');
    // The BYTES travel, not a JSON envelope around them — and the clip keeps its own
    // media type, so nothing stamps `application/json` on a WAV.
    expect((init as RequestInit).body).toBe(clip);
    expect(new Headers((init as RequestInit).headers).get('Content-Type')).toBeNull();
    expect(voice.id).toBe('my-own');
  });

  it('lists and forgets voices on the machine-level route', async () => {
    const fetchMock = vi
      .fn()
      .mockImplementation(
        () => new Response(JSON.stringify({ engine: { id: 'zonos3' }, voices: [] })),
      );
    vi.stubGlobal('fetch', fetchMock);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);

    await client.speechVoices({ engine: 'zonos3-local' });
    await client.forgetSpeechVoice('my own', { engine: 'zonos3-local' });

    const listed = new URL(String(fetchMock.mock.calls[0]?.[0]));
    const forgotten = new URL(String(fetchMock.mock.calls[1]?.[0]));
    expect(listed.pathname).toBe('/v1/speech/voices');
    expect(listed.searchParams.get('engine')).toBe('zonos3-local');
    expect(listed.pathname).not.toContain('/sessions/');
    expect(forgotten.pathname).toBe('/v1/speech/voices/my%20own');
    expect(forgotten.searchParams.get('engine')).toBe('zonos3-local');
    expect(fetchMock.mock.calls[1]?.[1]?.method).toBe('DELETE');
  });
});

// A reply spoken by the machine that answered it: the caller wants the AUDIO, and a
// long line's job is plumbing the client hides.
describe('GatewayClient speakText', () => {
  it.each(['session-1', null])('answers with short audio for scope %s', async (sid) => {
    const fetchMock = vi.fn().mockResolvedValue(
      new Response(new Uint8Array([82, 73, 70, 70]), {
        headers: { 'Content-Type': 'audio/wav' },
      }),
    );
    vi.stubGlobal('fetch', fetchMock);
    const mod = await import('./gateway');

    const audio = await new mod.GatewayClient(conn).speakText(sid, 'Say this out loud', {
      voice: 'savannah',
      engine: 'zonos3-local',
    });

    expect(audio.size).toBe(4);
    const [url, init] = fetchMock.mock.calls[0] as [string, RequestInit];
    expect(url).toBe(
      `http://gateway.example.com:7890/v1${sid ? '/sessions/session-1' : ''}/speech?engine=zonos3-local`,
    );
    expect(init.method).toBe('POST');
    expect(JSON.parse(init.body as string)).toEqual({
      text: 'Say this out loud',
      voice: 'savannah',
    });
  });

  it.each(['session-1', null])(
    'follows a 202 job to its audio and forgets it for scope %s',
    async (sid) => {
      const seen: string[] = [];
      const fetchMock = vi.fn().mockImplementation((url: string, init: RequestInit) => {
        seen.push(`${init.method ?? 'GET'} ${url.replace('http://gateway.example.com:7890', '')}`);
        if (url.endsWith('/speech') && init.method === 'POST') {
          return Promise.resolve(
            new Response(
              JSON.stringify({
                id: 'job-1',
                phase: 'queued',
                progress: 0,
                is_done: false,
              }),
              {
                status: 202,
                headers: { 'Content-Type': 'application/json' },
              },
            ),
          );
        }
        if (url.endsWith('/audio')) {
          return Promise.resolve(new Response(new Uint8Array([1, 2, 3])));
        }
        if (init.method === 'DELETE') return Promise.resolve(new Response(null, { status: 204 }));
        const done = { id: 'job-1', phase: 'spoken', progress: 1, is_done: true };
        if (url.endsWith('/events')) {
          return Promise.resolve(
            new Response(`event: speech.job\ndata: ${JSON.stringify(done)}\n\n`, {
              headers: { 'Content-Type': 'text/event-stream' },
            }),
          );
        }
        return Promise.resolve(
          new Response(JSON.stringify(done), {
            headers: { 'Content-Type': 'application/json' },
          }),
        );
      });
      vi.stubGlobal('fetch', fetchMock);
      const mod = await import('./gateway');

      const audio = await new mod.GatewayClient(conn).speakText(sid, 'A long answer');

      expect(audio.size).toBe(3);
      const base = `/v1${sid ? '/sessions/session-1' : ''}/speech`;
      // The job's own stream pushes the end: no 400 ms reads of the job resource.
      expect(seen).toEqual([
        `POST ${base}`,
        'GET /v1/speech/jobs/job-1/events',
        'GET /v1/speech/jobs/job-1/audio',
        'DELETE /v1/speech/jobs/job-1',
      ]);
    },
  );

  it('finishes an elided snapshot before applying the next data line in the same frame', async () => {
    const queued = { id: 'job-1', phase: 'queued', progress: 0, is_done: false };
    const done = { ...queued, phase: 'spoken', progress: 1, is_done: true };
    const snapshot = vi.fn(async () => Response.json(queued));
    vi.stubGlobal('fetch', async (url: string, init: RequestInit) => {
      if (init.method === 'POST') return Response.json(queued, { status: 202 });
      if (init.method === 'DELETE') return new Response(null, { status: 204 });
      if (url.endsWith('/audio')) return new Response(new Uint8Array([1]));
      if (url.endsWith('/events')) {
        const lines = ['event: speech.job', 'data: {"is_elided":true}', `data: ${JSON.stringify(done)}`, '', ''];
        return new Response(lines.join('\n'), { headers: { 'Content-Type': 'text/event-stream' } });
      }
      if (snapshot.mock.calls.length) throw new Error('The stream already delivered the final job');
      return snapshot();
    });
    const { GatewayClient } = await import('./gateway');
    const audio = await new GatewayClient(conn).speakText(null, 'Read this');
    expect(audio.size).toBe(1);
    expect(snapshot).toHaveBeenCalledOnce();
  });

  it('reads the job resource when its event stream fails', async () => {
    const seen: string[] = [];
    vi.stubGlobal(
      'fetch',
      vi.fn().mockImplementation((url: string, init: RequestInit) => {
        const path = url.replace('http://gateway.example.com:7890', '');
        seen.push(`${init.method ?? 'GET'} ${path}`);
        const json = (body: unknown, status = 200) =>
          Promise.resolve(
            new Response(JSON.stringify(body), {
              status,
              headers: { 'Content-Type': 'application/json' },
            }),
          );
        if (init.method === 'POST') {
          return json({ id: 'job-1', phase: 'queued', progress: 0, is_done: false }, 202);
        }
        if (path.endsWith('/events')) return json({ error: { message: 'proxy' } }, 502);
        if (path.endsWith('/audio')) return Promise.resolve(new Response(new Uint8Array([1, 2])));
        if (init.method === 'DELETE') return Promise.resolve(new Response(null, { status: 204 }));
        return json({ id: 'job-1', phase: 'spoken', progress: 1, is_done: true });
      }),
    );
    const mod = await import('./gateway');

    const audio = await new mod.GatewayClient(conn).speakText('session-1', 'A long answer');

    expect(audio.size).toBe(2);
    expect(seen).toEqual([
      'POST /v1/sessions/session-1/speech',
      'GET /v1/speech/jobs/job-1/events',
      'GET /v1/speech/jobs/job-1',
      'GET /v1/speech/jobs/job-1/audio',
      'DELETE /v1/speech/jobs/job-1',
    ]);
  });

  it('names what the machine refused instead of a bare status', async () => {
    vi.stubGlobal(
      'fetch',
      vi.fn().mockResolvedValue(
        new Response(
          JSON.stringify({
            error: { type: 'engine-unavailable', message: 'no speech engine is registered' },
          }),
          {
            status: 501,
            headers: { 'Content-Type': 'application/json' },
          },
        ),
      ),
    );
    const mod = await import('./gateway');

    await expect(new mod.GatewayClient(conn).speakText('session-1', 'Anything')).rejects.toThrow(
      'no speech engine is registered',
    );
  });
});

// Regression, user report: the model was installed and voice still failed, and the app
// only ever showed "HTTP 501" — the sentence the gateway wrote never reached the screen.
describe('GatewayClient speech engines', () => {
  it('asks the MACHINE about each direction, with no session in the path', async () => {
    const fetchMock = vi
      .fn()
      .mockImplementation(() =>
        Promise.resolve(
          new Response(JSON.stringify({ status: 'ready', engine: 'gigaam-local' })),
        ),
      );
    vi.stubGlobal('fetch', fetchMock);
    const mod = await import('./gateway');
    const client = new mod.GatewayClient(conn);

    expect((await client.voiceModel({ engine: 'gigaam-local' })).status).toBe('ready');
    await client.speechModel({ start: true, engine: 'zonos3-local' });

    const calls = fetchMock.mock.calls.map((call: unknown[]) => {
      const init = call[1] as RequestInit | undefined;
      return `${init?.method ?? 'GET'} ${String(call[0])}`;
    });
    expect(calls).toEqual([
      'GET http://gateway.example.com:7890/v1/voice/model?engine=gigaam-local',
      'POST http://gateway.example.com:7890/v1/speech/model?engine=zonos3-local',
    ]);
    expect(calls.some((call: string) => call.includes('/sessions/'))).toBe(false);
  });

  it('carries the refusal the gateway wrote, and what failed to load with it', async () => {
    const reasons = ['speech: the inference library did not load'];
    vi.stubGlobal(
      'fetch',
      vi.fn().mockResolvedValue(
        new Response(
          JSON.stringify({
            error: {
              type: 'engine-unavailable',
              message: 'no speech transcription engine is registered - ' + reasons[0],
              reasons,
            },
          }),
          { status: 501 },
        ),
      ),
    );
    const mod = await import('./gateway');

    await expect(new mod.GatewayClient(conn).voiceModel()).rejects.toMatchObject({
      status: 501,
      message: 'no speech transcription engine is registered - ' + reasons[0],
      body: { error: { reasons } },
    });
  });
});

// Regression, user report (paraphrased: "it cannot fire four or five requests at
// every machine — it has to be one"): the same device list was fetched by the
// launch sweep, again by push registration asking whether that machine can sign
// for this device, again to answer the notifications row in advance, and again
// by the panel the moment it was opened.
describe('GatewayClient device list', () => {
  const listing = () => ({
    devices: [],
    push: { is_available: true, provider: 'apns', devices: 0 },
  });

  it('answers every caller of one machine from a single request', async () => {
    const asked = vi
      .fn()
      .mockImplementation(() => Promise.resolve(new Response(JSON.stringify(listing()))));
    vi.stubGlobal('fetch', asked);
    const mod = await import('./gateway');
    const client = new mod.GatewayClient(conn);

    // Two callers overlapping (the sweep and a panel opening on top of it),
    // then a third arriving after they settled, then push registration asking
    // the same machine whether it can sign at all.
    const [first, second] = await Promise.all([client.devices(), client.devices()]);
    const third = await client.devices();
    await new mod.GatewayClient(conn).pushTarget().status();

    expect(asked).toHaveBeenCalledOnce();
    expect(second).toBe(first);
    expect(third).toBe(first);
  });

  it('asks again once this device is taken off that machine', async () => {
    const asked = vi
      .fn()
      .mockImplementation((_url: string, init?: RequestInit) =>
        Promise.resolve(
          new Response(
            JSON.stringify(init?.method === 'DELETE' ? { is_removed: true } : listing()),
          ),
        ),
      );
    vi.stubGlobal('fetch', asked);
    const mod = await import('./gateway');
    const client = new mod.GatewayClient(conn);

    await client.devices();
    await client.unregisterDevice('device-token');
    await client.devices();

    // The read, the delete, and the read that is no longer allowed to answer
    // from a list this app itself just changed.
    expect(asked).toHaveBeenCalledTimes(3);
  });
});

// A gateway can raise its protocol floor under a running app: someone updates
// Vis on the machine and bounces the daemon. Every call then answers 426, and
// the connect-time compatibility verdict is already long read — so the refusal
// itself has to be what re-opens the question, or the app paints a stream of
// unrelated request failures instead of the screen naming which half is behind.
describe('a gateway that stops serving this build', () => {
  const refusal = {
    error: {
      type: 'incompatible_protocol',
      title: 'Update this client',
      message: 'The gateway speaks protocol 3 and no longer serves clients below protocol 3.',
      remedy: ['Update Vis on this device to the version running the gateway.'],
    },
  };

  it('announces a 426 to the app instead of leaving it inside one failed call', async () => {
    vi.stubGlobal(
      'fetch',
      vi.fn().mockResolvedValue(
        new Response(JSON.stringify(refusal), {
          status: 426,
          headers: { 'Content-Type': 'application/json' },
        }),
      ),
    );
    const mod = await import('./gateway');
    const seen: number[] = [];
    const stop = mod.onGatewayIncompatible((error) => seen.push(error.status));

    await expect(new mod.GatewayClient(conn).listSessions()).rejects.toThrow(
      /no longer serves clients/,
    );

    expect(seen).toEqual([mod.INCOMPATIBLE_STATUS]);
    stop();
  });

  it('says nothing for ordinary failures, which are that call’s problem alone', async () => {
    vi.stubGlobal(
      'fetch',
      vi
        .fn()
        .mockResolvedValue(
          new Response(
            JSON.stringify({ error: { type: 'session-not-found', message: 'no such session' } }),
            { status: 404 },
          ),
        ),
    );
    const mod = await import('./gateway');
    const seen: number[] = [];
    const stop = mod.onGatewayIncompatible((error) => seen.push(error.status));

    await expect(new mod.GatewayClient(conn).listSessions()).rejects.toThrow(/no such session/);

    expect(seen).toEqual([]);
    stop();
  });
});

// Regression: a screen that left (unmounted, session switched) aborted its signal, and
// the request path still started the fetch before racing it — the abandoned fetch then
// rejected with nobody listening, so Node called it an unhandled rejection and the whole
// companion suite exited non-zero with all 174 files passing.
describe('GatewayClient abandoned requests', () => {
  it('handles the rejection of a fetch its caller had already aborted', async () => {
    const stop = new AbortController();
    stop.abort();
    // A plain function, never `vi.fn`: the spy tracks the promise it returns, which
    // attaches the very handler whose absence is the defect.
    let calls = 0;
    vi.stubGlobal('fetch', () => {
      calls += 1;
      return Promise.reject(new DOMException('Aborted', 'AbortError'));
    });
    const { GatewayClient } = await import('./gateway');
    // Reached through `globalThis` because this app compiles without Node types.
    const node = globalThis as unknown as {
      process: {
        on: (event: string, listener: (reason: unknown) => void) => void;
        off: (event: string, listener: (reason: unknown) => void) => void;
      };
    };
    const unhandled: unknown[] = [];
    const record = (reason: unknown) => unhandled.push(reason);
    node.process.on('unhandledRejection', record);
    try {
      await expect(new GatewayClient(conn).status(stop.signal)).rejects.toThrow();
      // Node reports an abandoned rejection a macrotask after the microtasks drain.
      await new Promise((resolve) => setTimeout(resolve, 0));
      await new Promise((resolve) => setTimeout(resolve, 0));
    } finally {
      node.process.off('unhandledRejection', record);
    }

    expect(calls).toBe(1);
    expect(unhandled).toEqual([]);
  });
});

describe('session goal revisions', () => {
  it('uses schema status alternatives and text bounds without a vocabulary catalog', async () => {
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    vi.stubGlobal(
      'fetch',
      vi.fn().mockResolvedValue(new Response(JSON.stringify({ id: 's1', goal: null }))),
    );
    await client.session('s1');
    const properties = gatewaySchema.$defs.session_goal.properties;
    let revision = 1;
    for (const { const: status } of gatewaySchema.$defs.goal_status.oneOf) {
      const goal = {
        ...STORY_GOAL,
        status,
        revision: revision++,
        objective: 'o'.repeat(properties.objective.maxLength),
      };
      expect(client.noteSessionGoal('s1', goal)?.goal).toEqual(goal);
    }
    const current = client.cachedSession('s1')?.goal;
    for (const invalid of [
      { objective: 'o'.repeat(properties.objective.maxLength + 1) },
      { status: 'unknown' },
      { history: [null] },
      { history: [{ status: 'active', changed_at: -1, actor: 'user', reason: 'goal_set' }] },
      { history: [{ status: 'active', changed_at: Number.MAX_SAFE_INTEGER, actor: 'user', reason: 'goal_set' }] },
    ]) {
      expect(
        client.noteSessionGoal('s1', { ...STORY_GOAL, revision: revision++, ...invalid })?.goal,
      ).toEqual(current);
    }
  });
  it('keeps live state across replay, stale reads and a cold initial fetch', async () => {
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    const live = { ...STORY_GOAL, revision: 10, status: 'complete' as const };
    expect(client.noteSessionGoal('s1', live)).toBeNull();
    vi.stubGlobal(
      'fetch',
      vi
        .fn()
        .mockImplementation(() =>
          Promise.resolve(new Response(JSON.stringify({ id: 's1', goal: STORY_GOAL }))),
        ),
    );
    expect((await client.session('s1')).goal).toEqual(live);
    expect(client.noteSessionGoal('s1', STORY_GOAL)?.goal).toEqual(live);
    expect(
      client.noteSessionGoal('s1', { ...live, revision: 11, status: 'invalid' })?.goal,
    ).toEqual(live);
    for (const invalid of [
      { ...live, revision: 11, iteration_budget: 0 },
      { ...live, revision: 11, iterations_used: -1 },
      { ...live, revision: 11, iterations_used: 1.5 },
      { ...live, revision: 11, iterations_used: undefined },
    ])
      expect(client.noteSessionGoal('s1', invalid)?.goal).toEqual(live);
    const pending = client.session('s1');
    const replacement = { ...STORY_GOAL, id: 'replacement', revision: 12 };
    client.noteSessionGoal('s1', replacement);
    expect((await pending).goal).toEqual(replacement);
    expect(client.cachedSession('s1')?.goal).toEqual(replacement);
  });
});

it('encodes literal log search and retains bounded match offsets', async () => {
  const page = {
    node_id: 'log',
    from: 200,
    lines: ['error'],
    total: 1000,
    matched: 201,
    line_numbers: [998],
  };
  expect(Object.keys(page).sort()).toEqual([...gatewaySchema.$defs.view_log.required].sort());
  const fetchMock = vi.fn().mockResolvedValue(new Response(JSON.stringify(page)));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  expect(await client.liveViewLog('s1', 'v1', 'jobs/glms#6064', 200, 200, '[disk]&Ł')).toEqual(page);
  const url = new URL(String(fetchMock.mock.calls[0][0]));
  expect(url.pathname).toBe('/v1/sessions/s1/views/live/v1/log');
  expect(url.searchParams.get('node')).toBe('jobs/glms#6064');
  expect(url.searchParams.get('query')).toBe('[disk]&Ł');
  expect(url.searchParams.get('from')).toBe('200');
  expect(url.searchParams.get('limit')).toBe('200');
});

it('reads the HTML page, the Markdown file and the snapshot of a session as files, with header authentication', async () => {
  const fetches = vi
    .fn()
    .mockResolvedValueOnce(new Response('<html></html>', { status: 200 }))
    .mockResolvedValueOnce(new Response('# Turn 1', { status: 200 }))
    .mockResolvedValueOnce(new Response(new Uint8Array([1, 2, 255]), { status: 200 }));
  vi.stubGlobal('fetch', fetches);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient({ ...conn, token: 'fixture-token' });
  expect(await (await client.transcriptHtml('session/one')).text()).toBe('<html></html>');
  expect(await (await client.transcriptMarkdown('session/one')).text()).toBe('# Turn 1');
  expect(new Uint8Array(await (await client.sessionSnapshot('session/one')).arrayBuffer())).toEqual(
    new Uint8Array([1, 2, 255]),
  );
  expect(fetches.mock.calls.map(([url]) => new URL(url).pathname)).toEqual([
    '/v1/sessions/session%2Fone/transcript.html',
    '/v1/sessions/session%2Fone/transcript.md',
    '/v1/sessions/session%2Fone/snapshot',
  ]);
  for (const [, init] of fetches.mock.calls)
    expect(new Headers(init.headers).get('Authorization')).toBe('Bearer fixture-token');
});

it('gives the reason of a refused session export, and names a network failure', async () => {
  const refusal = { error: { type: 'session/snapshot-too-large', message: 'The session snapshot exceeds the size limit' } };
  const fetches = vi
    .fn()
    .mockResolvedValueOnce(new Response(JSON.stringify(refusal), { status: 413 }))
    .mockRejectedValueOnce(new TypeError('Failed to fetch'));
  vi.stubGlobal('fetch', fetches);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  await expect(client.sessionSnapshot('s1')).rejects.toMatchObject({
    status: 413,
    message: 'The session snapshot exceeds the size limit',
  });
  await expect(client.transcriptHtml('s1')).rejects.toMatchObject({
    status: 0,
    message: 'network error: Failed to fetch',
  });
});

// #212: paging remains authenticated and does not replace the form's source identity.
it('reads and validates a durable Activity page and exports with header authentication', async () => {
  const { activityHistoryPage } = await import('../dev/activity-history');
  const page = activityHistoryPage(32, 'operation');
  const fetches = vi
    .fn()
    .mockResolvedValueOnce(new Response(JSON.stringify(page), { status: 200 }))
    .mockResolvedValueOnce(new Response('all activity', { status: 200 }));
  vi.stubGlobal('fetch', fetches);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient({ ...conn, token: 'fixture-token' });
  expect(await client.activityPage('session/one', page.history!.id, 32, 'operation')).toEqual(page);
  const [url, init] = fetches.mock.calls[0];
  expect(url).toContain('/v1/sessions/session%2Fone/activity/');
  expect(new URL(url).searchParams.get('q')).toBe('operation');
  expect(new Headers(init.headers).get('Authorization')).toBe('Bearer fixture-token');
  expect(await (await client.activityExport('session/one', page.history!.id, undefined, page.history!.revision)).text()).toBe(
    'all activity',
  );
  expect(new URL(fetches.mock.calls[1][0]).pathname).toContain('/export');
  expect(new URL(fetches.mock.calls[1][0]).searchParams.get('revision')).toBe('1');
  expect(new Headers(fetches.mock.calls[1][1].headers).get('Authorization')).toBe(
    'Bearer fixture-token',
  );
  const conflict = { error: { code: 'activity_changed', message: 'Activity changed; reload the history and retry' } };
  fetches.mockResolvedValueOnce(new Response(JSON.stringify(conflict), { status: 409 }));
  await expect(client.activityExport('session/one', page.history!.id, undefined, page.history!.revision)).rejects.toMatchObject({
    status: 409,
    message: conflict.error.message,
  });
  expect(client.cachedTranscript('session/one')).toBeNull();
  fetches.mockResolvedValueOnce(
    new Response(JSON.stringify({ ...page, history: { ...page.history, after: 0 } })),
  );
  await expect(client.activityPage('session/one', page.history!.id, 32)).rejects.toThrow(
    'does not match',
  );
});

// #212: a stream adapter may close normally after the server marks an incomplete export.
it('rejects a marked HTTP 200 Activity export and preserves ordinary body failures', async () => {
  const marker = '\n\nINCOMPLETE EXPORT: Activity changed. Reload and retry.\n';
  const fetches = vi.fn().mockResolvedValueOnce(
    new Response('retained output\n'.repeat(4) + marker, { status: 200 }),
  );
  vi.stubGlobal('fetch', fetches);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  await expect(client.activityExport('s1', 'history')).rejects.toThrow(
    'Activity changed. Reload and retry.',
  );
  const aborted = new DOMException('Export aborted', 'AbortError');
  fetches.mockResolvedValueOnce({ ok: true, blob: () => Promise.reject(aborted) });
  await expect(client.activityExport('s1', 'history')).rejects.toBe(aborted);
  // An example mentioning the marker within a complete export is not a failure trailer.
  const complete = marker + 'More retained activity follows.\n';
  fetches.mockResolvedValueOnce(new Response(complete));
  expect(await (await client.activityExport('s1', 'history')).text()).toBe(complete);
});

describe('GatewayClient search scopes', () => {
  it('keeps the Council entry on a matched request', async () => {
    const { council, request, request_kind } = councilWake.turns[0];
    vi.stubGlobal('fetch', vi.fn(async () => new Response(JSON.stringify({
      sessions: [{ id: 'lead', match: { hits: [{ side: 'request', snippet: request, request_kind, council }] } }],
    }))));
    const { GatewayClient } = await import('./gateway');
    const search = await new GatewayClient(conn).searchSessions('completed');
    expect(search.matches[0].hits).toEqual([{ side: 'request', snippet: request, at: null, requestKind: 'council', council }]);
  });

  it('sends project and OR-group scopes with the cursor and keeps empty scopes explicit', async () => {
    const fetches = vi.fn(async (_input: RequestInfo | URL) => new Response(JSON.stringify({ sessions: [], total: 0 })));
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    await client.searchSessions('needle', undefined, {
      projectId: 'p/one', spaceIds: ['g1', 'g2'], limit: 1, after: 'next',
    });
    await client.searchSessions('', undefined, { root: '', spaceIds: [] });
    await client.searchSessions('');
    const queries = fetches.mock.calls.map(([input]) => new URL(String(input)).searchParams);
    expect(queries[0].get('project_id')).toBe('p/one');
    expect(queries[0].get('space_ids')).toBe('g1,g2');
    expect(queries[0].get('after')).toBe('next');
    expect(queries[0].get('limit')).toBe('1');
    expect(queries[1].get('root')).toBe('');
    expect(queries[1].get('space_ids')).toBe('');
    expect(queries[2].has('root')).toBe(false);
    expect(queries[2].has('space_ids')).toBe(false);
  });

  it('reads archived and empty projects from the complete catalog', async () => {
    const projects = [{ id: 'empty', name: 'Empty', root: '/empty', archived_at: 1 }];
    const fetches = vi.fn(async (_input: RequestInfo | URL) => new Response(JSON.stringify({ projects })));
    vi.stubGlobal('fetch', fetches);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient(conn);
    expect(await client.listProjectCatalog()).toEqual({ projects, spaces: null });
    expect(String(fetches.mock.calls[0][0])).toContain('/v1/projects?archived=include');
  });
});

describe('mergeQueueBacklog', () => {
  // Review of `→` (Council #240): a newer live row must replace the read's stale copy.
  const row = (turnId: string, deliver: 'turn_end' | 'next_iteration' = 'turn_end') => ({
    turnId,
    request: turnId,
    preview: turnId,
    attachments: [],
    deliver,
  });

  it('replaces a stale row in place with the newer live row', () => {
    const deltas = new Map([['b', { at: 200, row: row('b', 'next_iteration') }]]);
    const merged = mergeQueueBacklog([row('a'), row('b'), row('c')], deltas, 100);
    expect(merged.rows.map((item) => [item.turnId, item.deliver])).toEqual([
      ['a', 'turn_end'],
      ['b', 'next_iteration'],
      ['c', 'turn_end'],
    ]);
    expect(merged.forget).toEqual([]);
  });

  it('trusts the read over a delta that it already saw, and prunes that delta', () => {
    const deltas = new Map([['b', { at: 50, row: row('b', 'next_iteration') }]]);
    const merged = mergeQueueBacklog([row('a'), row('b')], deltas, 100);
    expect(merged.rows.map((item) => item.deliver)).toEqual(['turn_end', 'turn_end']);
    expect(deltas.size).toBe(0);
  });

  it('still drops a row that left the queue after the read started', () => {
    const deltas = new Map([['a', { at: 200, row: null }]]);
    const merged = mergeQueueBacklog([row('a'), row('b')], deltas, 100);
    expect(merged.rows.map((item) => item.turnId)).toEqual(['b']);
    expect(merged.forget).toEqual(['a']);
  });
});

// Report: a session with a long review opened slowly on a phone. Two list requests
// ran at each open, and each carried the whole patch of the review.
it('reads the views and the apps of a session with one summary request', async () => {
  const app = { id: 'app-1', title: 'Review', placement: 'attachment', icon: 'review', seq: 4, created_at: 1, is_summary: true };
  const run = { id: 'run-1', title: 'CI', seq: 1, created_at: 2, nodes: [{ id: 'n', type: 'paragraph', text: 'Hi' }] };
  const fetchMock = vi.fn(async (_input: string) => Response.json({ live_views: { views: [app, run] }, input_views: { requests: [] } }));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  const aborted = new AbortController();
  const exiting = client.inputViews('s1', aborted.signal);
  const reading = Promise.all([client.liveViews('s1'), client.inputViews('s1')]);
  aborted.abort();
  await expect(exiting).rejects.toMatchObject({ name: 'AbortError' });
  const [views, inputs] = await reading;
  expect(inputs).toEqual([]);
  expect(fetchMock).toHaveBeenCalledExactlyOnceWith(
    `${conn.url}/v1/sessions/s1?include=live_views,input_views&summary=true`, expect.anything(),
  );
  expect(views.map((view) => view.id)).toEqual(['app-1', 'run-1']);
  expect(views[0]).toEqual(expect.objectContaining({ id: 'app-1', nodes: [], is_summary: true }));
});

// A late view close names one stored turn. Ask for its steps, not a transcript page.
it('reads the steps of the turn that filed the record', async () => {
  const attachment = { index: 0, view_id: 'v1', attachment_id: 'record-1', iteration_id: 'step-1' };
  const steps = [{ id: 'turn-with-record:1', position: 1, revision: 1, status: 'done', blocks: [], attachments: [attachment] }];
  const fetchMock = vi.fn(async (_input: string) => Response.json({
    turn_id: 'turn-with-record', revisions: [{ id: steps[0]!.id, position: 1, revision: 1, status: 'done' }], steps,
  }));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  expect(await client.turnSteps('session-with-views', 'turn-with-record', new AbortController().signal)).toEqual(steps);
  expect(fetchMock).toHaveBeenCalledTimes(1);
  expect(String(fetchMock.mock.calls[0]![0]))
    .toBe(`${conn.url}/v1/sessions/session-with-views/turns/turn-with-record/steps`);
});

it('keeps a missing turn as a 404 without a history fallback', async () => {
  const fetchMock = vi.fn(async (_input: string) => new Response(null, { status: 404 }));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  await expect(client.turnSteps('s1', 'missing')).rejects.toMatchObject({ status: 404 });
  expect(fetchMock).toHaveBeenCalledExactlyOnceWith(
    `${conn.url}/v1/sessions/s1/turns/missing/steps`, expect.anything(),
  );
});


it('keeps shell tasks stopped when their subagent ended', async () => {
  const { taskFromWire } = await import('./gateway');
  const { default: task } = await import('../../../../contract/fixtures/task-owner-ended.json');
  expect(taskFromWire(task)).toMatchObject({ id: 'p1', kind: 'shell', state: 'cancelled', cancel_reason: 'owner_ended' });
});

it('reads one setting through the batch route and keeps its row status', async () => {
  const row = { id: 'simplified_thinking_modes', type: 'boolean', enabled: false };
  const fetchMock = vi.fn(async (_input: string) => Response.json({ items: {
    [row.id]: { setting: row }, missing: { status: 404, error: { message: 'Unknown setting' } },
  } }));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  expect(await client.setting(row.id)).toEqual(row);
  expect(client.cachedSetting(row.id)).toEqual(row);
  expect(fetchMock).toHaveBeenCalledExactlyOnceWith(
    `${conn.url}/v1/settings?scope=global&ids=${row.id}`, expect.anything(),
  );
  await expect(client.setting('missing')).rejects.toMatchObject({ status: 404, message: 'Unknown setting' });
});

it('files a loose session in its new folder and can detach it without changing folders', async () => {
  const loose = { id: 's1', root: '/work/docs', project_id: null };
  const filed = { ...loose, project_id: 'p1' };
  const fetchMock = vi.fn()
    .mockResolvedValueOnce(Response.json(loose))
    .mockResolvedValueOnce(Response.json(filed))
    .mockResolvedValueOnce(Response.json(loose));
  vi.stubGlobal('fetch', fetchMock);
  const { GatewayClient } = await import('./gateway');
  const client = new GatewayClient(conn);
  await client.switchSessionProject('s1', loose.root, filed.project_id);
  expect(client.cachedSession('s1')).toMatchObject(filed);
  await client.switchSessionProject('s1', null, null);
  expect(client.cachedSession('s1')).toMatchObject(loose);
  expect(fetchMock.mock.calls.map(([, request]) => JSON.parse(request.body))).toEqual([
    { root: loose.root }, { project_id: filed.project_id }, { project_id: null },
  ]);
});
