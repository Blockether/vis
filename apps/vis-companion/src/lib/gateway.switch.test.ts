// @vitest-environment jsdom
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { gatewayCall } from '../test-gateway';
import './gateway';
import { sessionRow } from '../test-wire';

beforeEach(() => { localStorage.clear(); vi.resetModules(); });
afterEach(() => { vi.unstubAllGlobals(); vi.restoreAllMocks(); });

describe('bounded reads during session switches', () => {
  it('shares overlapping reads and requests only recent steps', async () => {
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
    expect(gatewayCall(String(fetched.mock.calls[0][0]))).toMatchObject({
      route: 'transcript', params: { sid: 's1' }, query: { iteration_limit: '16', limit: '2' },
    });
    const step = { id: 't1:100', position: 100, revision: 1, status: 'running' };
    const rows = [{ turn_id: 't1', status: 'running', revisions: [step], steps: [{ ...step, blocks: [] }] }];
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
    expect(gatewayCall(String(fetched.mock.calls[2][0]))).toMatchObject({
      route: 'transcript', query: { offset: '4', limit: '1' },
    });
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
    const row = sessionRow({ id: 's1', live: true, turn_count: 1, modified_at: Date.parse('2026-08-15T12:00:00Z') });
    client.retainTranscript(row)();
    await vi.waitFor(() => expect(fetched).toHaveBeenCalledOnce());
    const foreground = client.transcriptIfMoved('s1', row);
    release(new Response(JSON.stringify({ turns: [
      { turn_id: 't1', status: 'running', revisions: [{ id: 't1:100', position: 100, revision: 1, status: 'running' }],
        steps: [{ id: 't1:100', position: 100, revision: 1, status: 'running', blocks: [] }] },
    ], total: 1, offset: 0 })));
    const foregroundRows = await foreground;
    expect(foregroundRows).toEqual(client.cachedTranscript('s1'));
    expect(client.cachedTranscript('s1')?.[0].steps.map((held) => held.position)).toEqual([100]);
    expect(fetched).toHaveBeenCalledOnce();
  });

  // Regression, user report: each visit grew a long turn in view a moment after the session opened.
  it('keeps the steps of a turn for the next visit and reads only the missing ones', async () => {
    const step = (position: number) => ({
      id: `t1:${position}`, position, revision: 1, status: 'done' as const, blocks: [],
    });
    const steps = [step(1), step(2), step(3)];
    const revisions = steps.map(({ id, position, revision, status }) => ({ id, position, revision, status }));
    const turn = { turn_id: 't1', status: 'completed', revisions, steps: steps.slice(2) };
    const fetched = vi.fn(async (input: string) => new Response(JSON.stringify(
      gatewayCall(input).route === 'transcript'
        ? { turns: [turn], total: 1, offset: 0 }
        : { turn_id: 't1', revisions, steps: steps.slice(0, 2) },
    )));
    vi.stubGlobal('fetch', fetched);
    const { GatewayClient } = await import('./gateway');
    const client = new GatewayClient({ url: 'http://gateway.example.com' });
    const sid = 'revisit-turn-steps';
    const [row] = await client.openingTranscript(sid);
    expect(client.heldTurnSteps(sid, row!)).toBeNull();
    expect(await client.turnSteps(sid, 't1')).toEqual(steps);
    expect(gatewayCall(String(fetched.mock.calls[1]![0]))).toMatchObject({
      route: 'turnSteps', params: { sid, tid: 't1' }, query: { positions: '1,2' },
    });
    expect(client.heldTurnSteps(sid, row!)).toEqual(steps);
    expect(await client.turnSteps(sid, 't1')).toEqual(steps);
    expect(fetched).toHaveBeenCalledTimes(2);
    client.forgetSession(sid);
    expect(client.heldTurnSteps(sid, row!)).toBeNull();
  });
});
