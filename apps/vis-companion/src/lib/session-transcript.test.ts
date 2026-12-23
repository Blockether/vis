import { afterEach, describe, expect, it, vi } from 'vitest';

import fixture from '../../../../contract/fixtures/transcript-steps.json';
import { SessionTranscript, type TurnStepsRead } from './session-transcript';
import type { SseEvent, StepRevision, TranscriptStep, TranscriptTurn, TurnSteps } from './types';

const step = (position: number, revision = 1): TranscriptStep =>
  ({ id: `t:${position}`, position, revision, status: 'done', blocks: [] });
const head = ({ id, position, revision, status }: TranscriptStep) => ({ id, position, revision, status });
const answer = (steps: TranscriptStep[]): TurnSteps => ({ turn_id: 't', revisions: steps.map(head), steps });
/** An attach that lists steps the store does not hold. */
const attach = (store: SessionTranscript, ...steps: TranscriptStep[]) =>
  store.dispatch({ type: 'attach', turnId: 't', steps: steps.map(head) });

const text = (store: SessionTranscript, revision: number, base_revision: number, offset: number, value: string) =>
  store.dispatch({ type: 'event', event: {
    type: 'step.text', turn_id: 't', step_id: 't:1', revision, base_revision, field: 'assistant_prose', offset, text: value,
  } as SseEvent });
/** Let the reads and their answers finish. */
const settled = async () => { for (let turn = 0; turn < 40; turn += 1) await Promise.resolve(); };

afterEach(() => vi.useRealTimers());

describe('the reads of stale steps', () => {
  it('makes one request per turn at a time, and only while a screen listens', async () => {
    let release!: (value: TurnSteps) => void;
    const read = vi.fn<TurnStepsRead>(() => new Promise((resolve) => { release = resolve; }));
    const store = new SessionTranscript(read);
    attach(store, step(1));
    await Promise.resolve();
    expect(read).not.toHaveBeenCalled();

    store.subscribe(() => {});
    await vi.waitFor(() => expect(read).toHaveBeenCalledOnce());
    expect(read.mock.calls[0]!.slice(0, 2)).toEqual(['t', [1]]);
    // An attach voids the read on its way (see below), so the news of step 2 is an event.
    store.dispatch({ type: 'event', event: { type: 'event.elided', turn_id: 't', step_id: 't:2' } as SseEvent });
    await Promise.resolve();
    expect(read).toHaveBeenCalledOnce();

    release(answer([step(1)]));
    await vi.waitFor(() => expect(read).toHaveBeenCalledTimes(2));
    expect(read.mock.calls[1]![1]).toEqual([2]);
    release(answer([step(1), step(2)]));
    await vi.waitFor(() => expect(store.steps('t')).toHaveLength(2));
  });

  it('reads again after an error', async () => {
    vi.useFakeTimers();
    const read = vi.fn<TurnStepsRead>()
      .mockRejectedValueOnce(new Error('offline'))
      .mockResolvedValue(answer([step(1)]));
    const store = new SessionTranscript(read);
    store.subscribe(() => {});
    attach(store, step(1));
    await vi.advanceTimersByTimeAsync(0);
    expect(read).toHaveBeenCalledOnce();
    await vi.advanceTimersByTimeAsync(500);
    expect(read).toHaveBeenCalledTimes(2);
    expect(store.steps('t')).toEqual([step(1)]);
  });

  // Each event of a fast answer arrives while the read is on its way. One read must do.
  it('applies the events that arrive during a read to its answer', async () => {
    const read = vi.fn<TurnStepsRead>();
    let release!: (value: TurnSteps) => void;
    read.mockImplementation(() => new Promise((resolve) => { release = resolve; }));
    const store = new SessionTranscript(read);
    store.subscribe(() => {});
    const open = { ...step(1, 5), status: 'running' as const };
    attach(store, open);
    await vi.waitFor(() => expect(read).toHaveBeenCalledOnce());
    text(store, 6, 5, 'five '.length, 'six ');
    text(store, 7, 6, 'five six '.length, 'seven');
    release(answer([{ ...open, assistant_prose: 'five ' }]));
    await settled();
    expect(store.steps('t')).toEqual([{ ...open, revision: 7, assistant_prose: 'five six seven' }]);
    expect(read).toHaveBeenCalledOnce();
  });

  it('reads again when an event of the step did not fit during the read', async () => {
    let release!: (value: TurnSteps) => void;
    const read = vi.fn<TurnStepsRead>(() => new Promise((resolve) => { release = resolve; }));
    const store = new SessionTranscript(read);
    store.subscribe(() => {});
    attach(store, step(1, 2));
    await vi.waitFor(() => expect(read).toHaveBeenCalledOnce());
    store.dispatch({ type: 'event', event: { type: 'event.elided', turn_id: 't', step_id: 't:1' } as SseEvent });
    release(answer([step(1, 2)]));
    await vi.waitFor(() => expect(read).toHaveBeenCalledTimes(2));
    release(answer([step(1, 3)]));
    await settled();
    expect(store.steps('t')).toEqual([step(1, 3)]);
    expect(read).toHaveBeenCalledTimes(2);
  });

  it('reads again when the stream attached during a read', async () => {
    const release: ((value: TurnSteps) => void)[] = [];
    const read = vi.fn<TurnStepsRead>(() => new Promise((resolve) => { release.push(resolve); }));
    const store = new SessionTranscript(read);
    store.subscribe(() => {});
    attach(store, step(1));
    await vi.waitFor(() => expect(read).toHaveBeenCalledOnce());
    attach(store, step(1));
    release[0]!(answer([step(1)]));
    await vi.waitFor(() => expect(read).toHaveBeenCalledTimes(2));
    release[1]!(answer([step(1)]));
    await settled();
    expect(store.steps('t')).toEqual([step(1)]);
    expect(read).toHaveBeenCalledTimes(2);
  });

  it('makes one request at a time for two views of a turn', async () => {
    const release: (() => void)[] = [];
    const read = vi.fn<TurnStepsRead>((_turn, positions) => new Promise((resolve) => {
      release.push(() => resolve({ ...answer([step(1), step(2)]),
        steps: [step(1), step(2)].filter((one) => !positions || positions.includes(one.position)) }));
    }));
    const store = new SessionTranscript(read);
    const turn = { turn_id: 't', revisions: [head(step(1)), head(step(2))] };
    const first = store.complete(turn);
    await settled();
    const others = [store.complete(turn), store.complete(turn)];
    await settled();
    expect(read).toHaveBeenCalledOnce();
    release[0]!();
    await settled();
    expect(await first).toHaveLength(2);
    for (const steps of await Promise.all(others)) expect(steps).toHaveLength(2);
    expect(read).toHaveBeenCalledOnce();

    // Both missed the same news, and one read answers both.
    store.dispatch({ type: 'event', event: { type: 'event.elided', turn_id: 't', step_id: 't:2' } as SseEvent });
    const busy = store.readAll('t');
    await settled();
    store.dispatch({ type: 'event', event: { type: 'event.elided', turn_id: 't', step_id: 't:2' } as SseEvent });
    const waiting = [store.complete(turn), store.complete(turn)];
    release[1]!();
    await settled();
    expect(read).toHaveBeenCalledTimes(3);
    release[2]!();
    await Promise.all([busy, ...waiting]);
    expect(read).toHaveBeenCalledTimes(3);
  });

  it('spaces the retries, and an attach ends the wait', async () => {
    vi.useFakeTimers();
    const read = vi.fn<TurnStepsRead>().mockRejectedValue(new Error('offline'));
    const store = new SessionTranscript(read);
    store.subscribe(() => {});
    attach(store, step(1));
    await vi.advanceTimersByTimeAsync(5 * 60_000);
    expect(read.mock.calls.length).toBeLessThanOrEqual(16);
    const before = read.mock.calls.length;
    read.mockResolvedValue(answer([step(1)]));
    attach(store, step(1));
    await vi.advanceTimersByTimeAsync(0);
    expect(read).toHaveBeenCalledTimes(before + 1);
    expect(store.steps('t')).toEqual([step(1)]);
  });

  it('does not repeat a read that the gateway refused until the step changes', async () => {
    vi.useFakeTimers();
    const read = vi.fn<TurnStepsRead>().mockRejectedValue(Object.assign(new Error('gone'), { status: 404 }));
    const store = new SessionTranscript(read);
    store.subscribe(() => {});
    attach(store, step(1));
    await vi.advanceTimersByTimeAsync(10 * 60_000);
    expect(read).toHaveBeenCalledOnce();
    attach(store, step(1, 2));
    await vi.advanceTimersByTimeAsync(0);
    expect(read).toHaveBeenCalledTimes(2);
  });
});

describe('the turns of a session', () => {
  const named = (turn: string, position: number, status: TranscriptStep['status'] = 'done'): TranscriptStep =>
    ({ id: `${turn}:${position}`, position, revision: 1, status, blocks: [] });
  const row = (turn_id: string, all: TranscriptStep[], sent = all): TranscriptTurn =>
    ({ turn_id, status: 'completed', revisions: all.map(head), steps: sent, content: [] }) as unknown as TranscriptTurn;

  it('drops the steps of the oldest turns, never those of the running turn', () => {
    const store = new SessionTranscript(vi.fn());
    store.dispatch({ type: 'event', event: { type: 'step.updated', turn_id: 'live', step: named('live', 1, 'running') } as SseEvent });
    for (let at = 0; at < 200; at += 1) store.page([row(`t${at}`, [named(`t${at}`, 1)])], store.state.seq);
    expect(store.state.turns.size).toBeLessThanOrEqual(48);
    expect(store.steps('live')).toHaveLength(1);
    expect(store.steps('t199')).toHaveLength(1);
    expect(store.steps('t0')).toHaveLength(0);
    // The row keeps the steps that it came with.
    const old = row('t0', [named('t0', 1)]);
    expect(store.withSteps(old)).toBe(old);
  });

  // The view adds the earlier steps when the scroll rests. A row that grew by itself moved the reader.
  it('does not add earlier steps to a stored row that shows a window', async () => {
    const all = [named('t', 1), named('t', 2), named('t', 3)];
    const store = new SessionTranscript(async () => answer(all.slice(0, 2)));
    const shown = row('t', all, all.slice(2));
    store.page([shown], 0);
    expect(await store.complete(shown)).toEqual(all);
    expect(store.withSteps(shown)).toBe(shown);
    expect(store.heldSteps(shown)).toEqual(all);
    // A row that arrives while the store holds the whole turn shows it at once.
    expect(store.wholeRows([shown])[0]!.steps).toEqual(all);
  });
});

type Case = { name: string; log: SseEvent[]; states: TranscriptStep[][]; stored: TranscriptStep[]; restart?: number };

describe.each(fixture.cases as unknown as Case[])('the contract log: $name', ({ log, states, stored, restart }) => {
  const turnId = log[0]!.turn_id as string;
  const last = log.length - 1;
  const served = (at: number) => (at >= last ? stored : (states[at] ?? []));
  const heads = (steps: TranscriptStep[]): StepRevision[] => steps.map(head);
  /** A store that reads from a gateway which is at event `now`. */
  const session = () => {
    let now = 0;
    const read = vi.fn<TurnStepsRead>(async (_turn, positions) => {
      const steps = served(now);
      return { turn_id: turnId, revisions: heads(steps),
        steps: steps.filter((one) => !positions || positions.includes(one.position)) };
    });
    const store = new SessionTranscript(read);
    store.subscribe(() => {});
    return {
      store, read,
      at: (at: number) => { now = at; },
      attach: (at: number, withOpen = true) => {
        now = at;
        const open = served(at).find((one) => one.status === 'running');
        store.dispatch({ type: 'attach', turnId, steps: heads(served(at)), openStep: withOpen ? open : undefined });
      },
      event: (at: number) => { now = at; store.dispatch({ type: 'event', event: log[at]! }); },
    };
  };

  it('repairs every run of lost events by itself', async () => {
    for (let from = 1; from < last; from += 1) {
      for (let to = from; to < last; to += 1) {
        const held = session();
        for (let at = 0; at <= last; at += 1) {
          held.at(at);
          if (at === restart) held.attach(at);
          if (at < from || at > to) held.event(at);
          await settled();
        }
        expect(held.store.steps(turnId), `lost ${from} to ${to}`).toEqual(stored);
      }
    }
  });

  it.each([true, false])('attaches at each point (open step sent: %s)', async (withOpen) => {
    for (let seen = 0; seen <= last; seen += 1) {
      for (let back = Math.max(seen, restart ?? 0); back < last; back += 1) {
        const held = session();
        for (let at = 0; at <= seen; at += 1) {
          if (at === restart) held.attach(at);
          held.event(at);
        }
        held.attach(back, withOpen);
        await settled();
        expect(held.store.steps(turnId), `saw ${seen}, attached ${back}`).toEqual(states[back]);
        const reads = held.read.mock.calls.length;
        for (let at = back + 1; at <= last; at += 1) held.event(at);
        await settled();
        expect(held.store.steps(turnId), `saw ${seen}, attached ${back}`).toEqual(stored);
        expect(held.read.mock.calls.length, `saw ${seen}, attached ${back}`).toBe(reads);
      }
    }
  });

  it('holds the stored turn after one read when the end was missed', async () => {
    for (let seen = 0; seen < last; seen += 1) {
      const held = session();
      for (let at = 0; at <= seen; at += 1) {
        if (at === restart) held.attach(at);
        held.event(at);
      }
      await settled();
      held.at(last);
      const reads = held.read.mock.calls.length;
      const since = held.store.state.seq;
      held.store.page([{ turn_id: turnId, revisions: heads(stored), steps: stored } as unknown as TranscriptTurn], since);
      await settled();
      expect(held.store.steps(turnId), `saw ${seen}`).toEqual(stored);
      expect(held.read.mock.calls.length).toBe(reads);
    }
  });
});
