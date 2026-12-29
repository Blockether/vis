// @vitest-environment jsdom
// Regression, user report ("it says Reconnecting every few moments"): the
// gateway was healthy and answering every poll. A webview gives an HTTP/1.1
// origin about six sockets, and a resumed screen fired its whole poll set at
// once, so the live session and fleet streams reopened behind that burst and
// never got their headers inside the stream connect timeout. The phone's
// diagnostics show the aborted stream opens sitting at a median of thirteen
// concurrent requests, against six for the ones that connected.
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';
import { gatewayCall } from '../test-gateway';

const startGatewayRequestDiagnostic = vi.hoisted(() =>
  vi.fn(() => ({ request_id: 'req-test', finish: vi.fn() })),
);
vi.mock('./diagnostics', () => ({ startGatewayRequestDiagnostic }));

import { GatewayClient } from './gateway';

const conn = { url: 'https://gateway.example.com', token: 'private-token' };

/** Let every pending microtask and queued continuation run. */
const settle = () => new Promise((resolve) => setTimeout(resolve, 0));

/** A gateway that answers only when this test says so. */
function heldGateway() {
  const pending: Array<(body: Response) => void> = [];
  const wire = vi.fn(
    async (_input: RequestInfo | URL) =>
      await new Promise<Response>((resolve) => {
        pending.push(resolve);
      }),
  );
  vi.stubGlobal('fetch', wire);
  return {
    /** Requests actually put on the wire so far. */
    get started() {
      return wire.mock.calls.length;
    },
    /** How many of those read a transcript. */
    get transcripts() {
      return wire.mock.calls.filter(([input]) => gatewayCall(input).route === 'transcript').length;
    },
    async answerOne() {
      pending.shift()?.(
        new Response('{}', { status: 200, headers: { 'Content-Type': 'application/json' } }),
      );
      await settle();
    },
    async answerAll() {
      while (pending.length) await this.answerOne();
    },
  };
}

afterEach(() => {
  vi.unstubAllGlobals();
});

describe('requests to one gateway', () => {
  it('leaves the live streams their sockets by queueing the rest', async () => {
    const gateway = heldGateway();
    const client = new GatewayClient(conn);
    const polls = Array.from({ length: 7 }, () => client.status().catch(() => null));
    await settle();

    // Polls get two of the four slots; the other two wait for a read the reader needs.
    expect(gateway.started).toBe(2);

    // A slot is handed straight to the next waiter: the cap holds, and nothing
    // stalls behind a request that has already been answered.
    await gateway.answerOne();
    expect(gateway.started).toBe(3);
    await gateway.answerOne();
    expect(gateway.started).toBe(4);

    await gateway.answerAll();
    expect(gateway.started).toBe(7);
    await Promise.all(polls);
  });

  // Regression, user report ("opening a session still feels very slow"): on a
  // slowed phone, the transcript being opened and its first traces waited about
  // 250 ms for settings, artifacts and read-state polls to free a slot.
  it('lets the transcript a reader is opening past a poll burst, within the cap', async () => {
    const gateway = heldGateway();
    const client = new GatewayClient(conn);
    const polls = Array.from({ length: 7 }, () => client.status().catch(() => null));
    await settle();
    const opening = ['a', 'b', 'c'].map((sid) => client.openingTranscript(sid).catch(() => null));
    await settle();

    expect(gateway.transcripts).toBe(2);
    expect(gateway.started).toBe(4);

    // The cap holds for them too, and the first freed slot goes to the waiting
    // transcript, not to a queued poll.
    await gateway.answerOne();
    expect(gateway.transcripts).toBe(3);
    expect(gateway.started).toBe(5);

    await gateway.answerAll();
    await Promise.all([...polls, ...opening]);
  });

  it('puts a request nothing is holding up on the wire in the same tick', async () => {
    const gateway = heldGateway();
    const poll = new GatewayClient(conn).status().catch(() => null);
    // A tap on `Retry` reaches the machine now, not on some later turn of the
    // event loop: the gate only ever makes a request WAIT for a busy gateway.
    expect(gateway.started).toBe(1);
    await gateway.answerAll();
    await poll;
  });

  // Regression: a phone whose main gateway was silent showed no session list for 60 s. Two
  // reads held both slots for 30 s each, and the list read behind them could not give up
  // after its own 9 s, because it was not on the wire yet.
  it('lets a waiting request leave when its caller gives up', async () => {
    const gateway = heldGateway();
    const client = new GatewayClient(conn);
    const polls = Array.from({ length: 3 }, () => client.status().catch(() => null));
    const caller = new AbortController();
    const left = client.generationModels(caller.signal).then(() => 'answered', () => 'left');
    const last = client.status().catch(() => null);
    await settle();
    expect(gateway.started).toBe(2);

    caller.abort();
    expect(await Promise.race([left, settle().then(() => 'waiting')])).toBe('left');

    // It never reached the wire, and it took no slot with it.
    await gateway.answerAll();
    expect(gateway.started).toBe(4);
    await Promise.all([...polls, last]);
  });

  it('keeps every slot when callers give up at any moment', async () => {
    const gateway = heldGateway();
    const client = new GatewayClient(conn);
    for (let round = 0; round < 6; round += 1) {
      const callers = Array.from({ length: 7 }, () => new AbortController());
      const reads = callers.map((caller) => client.generationModels(caller.signal).catch(() => null));
      await settle();
      // In the queue, on the wire, and in the same tick as the answer that frees a slot.
      callers[(round + 2) % 7].abort();
      callers[round % 2].abort();
      const answer = gateway.answerOne();
      callers[(round + 4) % 7].abort();
      await answer;
      await gateway.answerAll();
      await Promise.all(reads);
    }

    const before = gateway.started;
    const burst = Array.from({ length: 5 }, () => client.status().catch(() => null));
    await settle();
    expect(gateway.started - before).toBe(2);
    await gateway.answerAll();
    expect(gateway.started - before).toBe(5);
    await Promise.all(burst);
  });

  // Regression, user report (paraphrased: a clicked session sometimes does not load): the
  // pictures of the session before took all sockets, and the next one stayed empty for 8 s.
  it('keeps sockets for a session while pictures load', async () => {
    const gateway = heldGateway();
    const client = new GatewayClient(conn);
    const pictures = Array.from({ length: 6 }, (_, index) => client.attachmentUrl('left', 'step', index).catch(() => null));
    await vi.waitFor(() => expect(gateway.started).toBeGreaterThan(0));
    await settle();
    expect(gateway.started).toBe(2);

    const opening = client.openingTranscript('next').catch(() => null);
    await settle();
    expect(gateway.transcripts).toBe(1);

    // A picture that ends, or fails, hands its place to the next one.
    await gateway.answerOne();
    await settle();
    expect(gateway.started).toBe(4);
    for (let left = 0; left < 6; left += 1) await gateway.answerAll();
    await Promise.all([...pictures, opening]);
    expect(gateway.started).toBe(7);
  });

  // The recordings of a session that the reader left held both places for a minute.
  it('ends the downloads of a session when its tiles go', async () => {
    const signals: AbortSignal[] = [];
    vi.stubGlobal('fetch', vi.fn((_input: string, init: RequestInit) => {
      signals.push(init.signal!);
      return new Promise<Response>(() => {});
    }));
    const client = new GatewayClient(conn);
    const show = (sid: string, index: number) => {
      const leave = client.retainAttachment(sid, 'step', index);
      void client.attachmentUrl(sid, 'step', index).catch(() => {});
      return leave;
    };
    const leaves = [0, 1, 2, 3].map((index) => show('left', index));
    await vi.waitFor(() => expect(signals).toHaveLength(2));
    // A tile that mounts again in the same commit keeps its download.
    leaves[0]();
    leaves[0] = show('left', 0);
    await settle();
    expect(signals.map(({ aborted }) => aborted)).toEqual([false, false]);

    for (const leave of leaves) leave();
    const leaveNext = show('next', 0);
    await vi.waitFor(() => expect(signals).toHaveLength(3));
    expect(signals.map(({ aborted }) => aborted)).toEqual([true, true, false]);
    leaveNext();
  });

  /** Downloads that never end, and what the test can see of them. */
  function heldDownloads() {
    const running: { index: string; signal: AbortSignal }[] = [];
    vi.stubGlobal('fetch', vi.fn((input: string, init: RequestInit) => {
      running.push({ index: gatewayCall(input).params.idx, signal: init.signal! });
      return new Promise<Response>(() => {});
    }));
    const client = new GatewayClient(conn);
    return {
      /** The downloads on the wire, in the order in which they started. */
      get open() { return running.filter(({ signal }) => !signal.aborted).map(({ index }) => index); },
      get started() { return running.length; },
      show(index: number, isLong = false) {
        const leave = client.retainAttachment('clips', 'step', index);
        void client.attachmentUrl('clips', 'step', index, isLong).catch(() => {});
        return leave;
      },
    };
  }

  it('leaves a place to a picture beside two long recordings', async () => {
    const downloads = heldDownloads();
    const leaves = [downloads.show(0, true), downloads.show(1, true), downloads.show(2)];
    await vi.waitFor(() => expect(downloads.open).toEqual(['0', '2']));
    for (const leave of leaves) leave();
    const last = [downloads.show(3), downloads.show(4)];
    await vi.waitFor(() => expect(downloads.open).toEqual(['3', '4']));
    for (const leave of last) leave();
    await settle();
  });

  it('goes on with a download that its tile left until another one needs the place', async () => {
    const downloads = heldDownloads();
    const leave = downloads.show(0, true);
    await vi.waitFor(() => expect(downloads.open).toEqual(['0']));
    leave();
    await settle();
    expect(downloads.open).toEqual(['0']);
    const leaveAgain = downloads.show(0, true);
    await settle();
    expect(downloads.started).toBe(1);
    leaveAgain();
    await settle();
    const next = downloads.show(1, true);
    await vi.waitFor(() => expect(downloads.open).toEqual(['1']));
    next();
    const last = [downloads.show(2), downloads.show(3)];
    await vi.waitFor(() => expect(downloads.open).toEqual(['2', '3']));
    for (const end of last) end();
    await settle();
  });

  describe('uploads', () => {
    const uploads: { aborted: boolean }[] = [];
    class Upload {
      aborted = false;
      upload = {};
      onabort?: () => void;
      open() {}
      setRequestHeader() {}
      send() { uploads.push(this); }
      abort() {
        this.aborted = true;
        this.onabort?.();
      }
    }
    const photo = (name: string) => ({ filename: name, media_type: 'image/png', base64: btoa(name) });
    beforeEach(() => {
      uploads.length = 0;
      vi.stubGlobal('XMLHttpRequest', Upload);
      // The bytes go plain, so an upload starts after a few microtasks.
      vi.stubGlobal('CompressionStream', undefined);
    });

    it('do not wait for downloads', async () => {
      const gateway = heldGateway();
      const client = new GatewayClient(conn);
      for (const index of [0, 1, 2]) void client.attachmentUrl('recordings', 'step', index).catch(() => {});
      await vi.waitFor(() => expect(gateway.started).toBe(2));
      const file = photo('beside');
      client.stageTurnAttachment('s1', file);
      await settle();
      expect(uploads).toHaveLength(1);
      client.discardDraftUpload('s1', file);
      while (gateway.started < 3) await gateway.answerOne();
      await gateway.answerAll();
    });

    // Two of them went out in full after the reader left, and nothing could stop them.
    it('of a small file do not wait for two large ones', async () => {
      const client = new GatewayClient(conn);
      const large = ['v1', 'v2', 'v3'].map((name) => ({ ...photo(name), base64: 'A'.repeat(8 * 1024 * 1024) }));
      for (const file of large) client.stageTurnAttachment('s1', file);
      await settle();
      expect(uploads).toHaveLength(2);
      const small = photo('small');
      client.stageTurnAttachment('s2', small);
      await settle();
      expect(uploads).toHaveLength(3);
      client.discardDraftUpload('s2', small);
      for (const file of large) client.discardDraftUpload('s1', file);
      await settle();
    });

    it('that wait do not start after the reader discards all of them', async () => {
      const client = new GatewayClient(conn);
      const files = ['1', '2', '3', '4', '5'].map(photo);
      for (const file of files) client.stageTurnAttachment('s1', file);
      await settle();
      expect(uploads).toHaveLength(3);
      for (const file of files) client.discardDraftUpload('s1', file);
      await settle();
      expect(uploads.map(({ aborted }) => aborted)).toEqual([true, true, true]);
    });
  });

  // An idle connection can be dead without an error, for example after a change of network.
  it('sends a read that its reader waits for again while the first one is silent', async () => {
    vi.useFakeTimers();
    try {
      const signals: AbortSignal[] = [];
      vi.stubGlobal('fetch', vi.fn((_input: string, init: RequestInit) => {
        signals.push(init.signal!);
        return signals.length < 3 ? new Promise<Response>(() => {})
          : Promise.resolve(Response.json({ turns: [], offset: 0, total: 0 }));
      }));
      const client = new GatewayClient(conn);
      const opening = client.openingTranscript('dead-socket');
      const poll = client.status().catch(() => null);
      await vi.advanceTimersByTimeAsync(1_500);
      expect(await opening).toEqual([]);
      // The silent try ends, so its connection closes. The poll waits for its one request.
      expect(signals.map(({ aborted }) => aborted)).toEqual([true, false, false]);
      await vi.advanceTimersByTimeAsync(30_000);
      await poll;
      expect(signals).toHaveLength(3);
    } finally {
      vi.useRealTimers();
    }
  });

  it('opens the gate again once the burst is over', async () => {
    const gateway = heldGateway();
    const client = new GatewayClient(conn);
    const first = Array.from({ length: 4 }, () => client.status().catch(() => null));
    await settle();
    await gateway.answerAll();
    await Promise.all(first);

    const later = client.status().catch(() => null);
    await settle();
    expect(gateway.started).toBe(5);
    await gateway.answerAll();
    await later;
  });
});

describe('probing a candidate address', () => {
  it('gives it a few seconds, not the whole request budget', async () => {
    vi.useFakeTimers();
    const aborted = vi.fn();
    vi.stubGlobal(
      'fetch',
      vi.fn(
        async (_input: RequestInfo | URL, init?: RequestInit) =>
          await new Promise<Response>((_resolve, reject) => {
            init?.signal?.addEventListener('abort', () => {
              aborted();
              reject(new DOMException('aborted', 'AbortError'));
            });
          }),
      ),
    );
    try {
      const answered = new GatewayClient({ url: 'http://192.168.0.31:7890', token: 't' }).ping();
      await vi.advanceTimersByTimeAsync(4_000);
      expect(aborted).not.toHaveBeenCalled();
      await vi.advanceTimersByTimeAsync(1_000);
      expect(await answered).toBe(false);
      expect(aborted).toHaveBeenCalled();
    } finally {
      vi.useRealTimers();
    }
  });
});
