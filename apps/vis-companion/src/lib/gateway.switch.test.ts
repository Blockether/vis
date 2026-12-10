// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import './gateway';

beforeEach(() => { localStorage.clear(); vi.resetModules(); });
afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks(); });

describe('bounded reads during session switches', () => {
  it('shares overlapping reads and requests only recent iterations', async () => {
    let release!: (response: Response) => void;
    const pending = new Promise<Response>((resolve) => { release = resolve; });
    const fetched = vi.fn((_input: RequestInfo | URL) => pending);
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    const other = new GatewayClient({ url: 'http://gateway.example.com' });
    const controller = new AbortController();
    const first = client.transcript('s1', controller.signal);
    const second = other.openingTranscript('s1');
    await vi.waitFor(() => expect(fetched).toHaveBeenCalledOnce());
    controller.abort();
    const url = new URL(String(fetched.mock.calls[0][0]));
    expect(url.searchParams.get('iteration_limit')).toBe('8');
    expect(url.searchParams.get('limit')).toBe('24');
    const rows = [{ turn_id: 't1', status: 'running', iterations: [{ position: 100 }], iterations_offset: 99 }];
    release(new Response(JSON.stringify({ turns: rows, total: 1, offset: 0 })));
    expect(await first).toEqual(rows);
    expect(await second).toEqual(rows);
    expect(client.cachedTranscript('s1')).toEqual(rows);
    expect(fetched).toHaveBeenCalledOnce();
  });

  // Regression, phone diagnostics: a turn ran while the app was away, and the next turn
  // carried a screenshot. The byte cap answered every newest page with that one turn, so
  // the held 'running' row of the turn before it was never read again.
  it('reads again a running row that the newest page no longer covers', async () => {
    const page = (turns: unknown[], offset: number) =>
      new Response(JSON.stringify({ turns, total: 6, offset, has_more: offset > 0 }));
    const fetched = vi.fn()
      .mockResolvedValueOnce(page([{ turn_id: 't5', status: 'running' }], 4))
      .mockResolvedValueOnce(page([{ turn_id: 't6', status: 'done' }], 5))
      .mockResolvedValueOnce(page([{ turn_id: 't5', status: 'done' }], 4));
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    await client.transcript('s1');
    const rows = await client.transcript('s1');
    const reread = new URL(String(fetched.mock.calls[2][0])).searchParams;
    expect([reread.get('offset'), reread.get('limit')]).toEqual(['4', '1']);
    expect(rows.map((turn) => [turn.turn_id, turn.status])).toEqual([['t5', 'done'], ['t6', 'done']]);
  });

  it('retries a failed shared read rather than retaining its rejection', async () => {
    const fetched = vi.fn().mockResolvedValueOnce(new Response('', { status: 403 }))
      .mockResolvedValueOnce(new Response(JSON.stringify({ turns: [], total: 0, offset: 0 })));
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    // A flush from another test can write its transcript after storage is cleared.
    const sid = 'retry-shared-read';
    await expect(client.transcript(sid)).rejects.toThrow();
    await expect(client.transcript(sid)).resolves.toEqual([]);
    expect(fetched).toHaveBeenCalledTimes(2);
  });

  it('reuses a pending warm read even when the returned turn is still running', async () => {
    let release!: (response: Response) => void;
    const fetched = vi.fn(() => new Promise<Response>((resolve) => { release = resolve; }));
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    const row = { id: 's1', live: true, turn_count: 1, modified_at: '2026-08-15T12:00:00Z' };
    client.warmTranscript(row as import('./types').Session);
    await vi.waitFor(() => expect(fetched).toHaveBeenCalledOnce());
    const foreground = client.transcriptIfMoved('s1', row as import('./types').Session);
    release(new Response(JSON.stringify({ turns: [
      { turn_id: 't1', status: 'running', iterations: [{ position: 100 }], iterations_offset: 99 },
    ], total: 1, offset: 0 })));
    const foregroundRows = await foreground;
    expect(foregroundRows).toEqual(client.cachedTranscript('s1'));
    expect(client.cachedTranscript('s1')?.[0].iterations_offset).toBe(99);
    expect(fetched).toHaveBeenCalledOnce();
  });

  // Regression, user report: each visit grew a long turn in view a moment after the session opened.
  it('keeps a complete turn trace for the next visit', async () => {
    const steps = [{ position: 1 }, { position: 2 }, { position: 3 }];
    const fetched = vi.fn(async () => new Response(JSON.stringify({ trace: { iterations: steps } })));
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    const turn: import('./types').TranscriptTurn = {
      turn_id: 't1', status: 'completed', iterations: [{ position: 3 }], iterations_offset: 2, iterations_total: 3,
    };
    expect(client.cachedTurnTrace('s1', turn)).toBeNull();
    expect(await client.turnTrace('s1', 't1')).toEqual(steps);
    expect(client.cachedTurnTrace('s1', turn)).toEqual(steps);
    // A trace that was read while the turn ran is short of the settled turn.
    expect(client.cachedTurnTrace('s1', { ...turn, iterations_total: 4 })).toBeNull();
    client.forgetSession('s1');
    expect(client.cachedTurnTrace('s1', turn)).toBeNull();
    expect(fetched).toHaveBeenCalledOnce();
  });

  it('opens with one page and only asks for the missing trace prefix on demand', async () => {
    const steps = Array.from({ length: 10 }, (_, at) => ({
      position: at + 1, assistant_prose: 'x'.repeat(1024),
    }));
    const turn = (id: string) => ({
      turn_id: id, status: 'done', iterations: steps.slice(2), iterations_offset: 2, iterations_total: 10,
    });
    const oldPage = { turns: [turn('t1'), turn('t2')], total: 2, offset: 0 };
    const page = { ...oldPage, turns: oldPage.turns.map((row) => ({ ...row, trace_revision: 'a'.repeat(64) })) };
    const full = { trace: { iterations: steps } };
    const prefix = { trace: { iterations: steps.slice(0, 2), prefix_revision: page.turns[1].trace_revision } };
    const bodies: string[] = [];
    const fetched = vi.fn(async (input: RequestInfo | URL) => {
      const body = JSON.stringify(new URL(String(input)).searchParams.get('include') === 'trace' ? prefix : page);
      bodies.push(body);
      return new Response(body);
    });
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    const rows = await client.openingTranscript('s1');
    expect(fetched).toHaveBeenCalledOnce();
    expect(bodies.join('').length).toBeLessThan(JSON.stringify(oldPage).length + 2 * JSON.stringify(full).length);
    expect(await client.turnTrace('s1', 't2', undefined, rows[1])).toEqual(steps);
    expect(String(fetched.mock.calls[1][0])).toContain(`/turns/t2?include=trace&before=2&trace_revision=${prefix.trace.prefix_revision}`);
    expect(fetched).toHaveBeenCalledTimes(2);
    expect(bodies[1].length).toBeLessThan(JSON.stringify(full).length);
    expect(client.cachedTurnTrace('s1', rows[1])).toEqual(steps);
    expect(client.cachedTurnTrace('s1', { ...rows[1], trace_revision: 'different' })).toBeNull();
  });

  it('uses the full replacement without appending a stale suffix when a revision changes', async () => {
    const fetched = vi.fn(async () => new Response(JSON.stringify({ trace: { iterations: [{ position: 1 }] } })));
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    const turn = { turn_id: 'changed', trace_revision: 'old', iterations_offset: 1, iterations: [{ position: 2 }] };
    expect(await client.turnTrace('s1', 'changed', undefined, turn)).toEqual([{ position: 1 }]);
    expect(client.cachedTurnTrace('s1', turn)).toBeNull();
    expect(fetched).toHaveBeenCalledOnce();
  });

  it('keeps only the newest turn traces', async () => {
    vi.stubGlobal('fetch', vi.fn(async () => new Response(JSON.stringify({ trace: { iterations: [{ position: 2 }] } }))));
    const { GatewayClient, TURN_TRACE_CACHE_LIMIT } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    const turn = (turn_id: string) => ({ turn_id, iterations: [], iterations_offset: 1 });
    for (let index = 0; index <= TURN_TRACE_CACHE_LIMIT; index += 1) await client.turnTrace('s1', `t${index}`);
    expect(client.cachedTurnTrace('s1', turn('t0'))).toBeNull();
    expect(client.cachedTurnTrace('s1', turn(`t${TURN_TRACE_CACHE_LIMIT}`))).toHaveLength(1);
  });
});
