import { describe, expect, it } from 'vitest';

import { blockBusyDetail, progressFromEvent, providerWaitDetail, type ProviderWait } from './turn-progress';
import type { SseEvent } from './types';

function event(value: Record<string, unknown>): SseEvent {
  return value as unknown as SseEvent;
}

const progressOf = progressFromEvent;

describe('the provider wait notice', () => {
  const notice = (extra: Record<string, unknown> = {}) =>
    event({
      type: 'turn.progress',
      turn_id: 'gw-thinking',
      progress: 'provider-wait',
      iteration: 2,
      model: 'model-a',
      silent_ms: 25_000,
      connection: 'alive',
      awaiting_output: true,
      deadline_in_ms: 215_000,
      deadline_action: 'retry',
      ...extra,
    });

  const wait: ProviderWait = {
    silentMs: 25_000,
    receivedAt: 1_000,
    awaitingOutput: true,
    connection: 'alive',
    deadline: { inMs: 215_000, action: 'retry' },
  };

  it('keeps the silence, the connection and the deadline of the attempt', () => {
    const before = Date.now();
    const turn = progressOf(notice());

    expect(turn).toMatchObject({ kind: 'provider-wait', iteration: 2, model: 'model-a' });
    expect(turn?.wait).toMatchObject({
      silentMs: 25_000,
      awaitingOutput: true,
      connection: 'alive',
      deadline: { inMs: 215_000, action: 'retry' },
    });
    expect(turn?.wait?.receivedAt).toBeGreaterThanOrEqual(before);
  });

  it('moves both clocks on from the moment the notice arrived', () => {
    expect(providerWaitDetail(wait, 1_000)).toBe(
      'No response for 25s · connection alive · retry in 3m 35s',
    );
    expect(providerWaitDetail(wait, 41_000)).toBe(
      'No response for 1m 5s · connection alive · retry in 2m 55s',
    );
  });

});

// A code block can run for minutes without a tool call. The ticker said only
// "running", so a busy block looked like a hung session.
describe('the busy code block notice', () => {
  const notice = (extra: Record<string, unknown> = {}) =>
    event({
      type: 'turn.progress',
      turn_id: 'gw-thinking',
      progress: 'running-block',
      display_language: 'Echo',
      iteration: 3,
      busy_ms: 72_000,
      deadline_in_ms: 228_000,
      cpu_percent: 99,
      ...extra,
    });

  it('keeps the busy time, the CPU use and the deadline of the block', () => {
    const before = Date.now();
    const turn = progressOf(notice());

    expect(turn).toMatchObject({ kind: 'running-block', displayLanguage: 'Echo', iteration: 3 });
    expect(turn?.busy).toMatchObject({ busyMs: 72_000, cpuPercent: 99, deadlineInMs: 228_000 });
    expect(turn?.busy?.receivedAt).toBeGreaterThanOrEqual(before);
  });

  it('names the CPU use of a block that computes', () => {
    const busy = progressOf(notice())?.busy;

    expect(busy && blockBusyDetail(busy, busy.receivedAt + 5_000)).toBe(
      'No tool call for 1m 17s · Echo CPU 99% · stops in 3m 43s',
    );
  });

  // Regression, user report: a block that sleeps showed "CPU 0%", which
  // looked like a stopped process.
  it('says that the runtime waits when the block uses no CPU', () => {
    const busy = progressOf(notice({ cpu_percent: 0 }))?.busy;

    expect(busy && blockBusyDetail(busy, busy.receivedAt)).toBe(
      'No tool call for 1m 12s · Echo is waiting · stops in 3m 48s',
    );
  });

  it('takes the language only from the notice', () => {
    const turn = progressOf(notice({ display_language: undefined }));
    expect(turn?.kind).toBe('running-block');
    expect(turn?.displayLanguage).toBeUndefined();
    expect(turn?.busy && blockBusyDetail(turn.busy, turn.busy.receivedAt)).toContain('Runtime CPU 99%');
  });

  it('ends the notice when the block ends', () => {
    const turn = progressOf(
      notice({ busy_ms: undefined, deadline_in_ms: undefined, cpu_percent: undefined }),
    );

    expect(turn?.kind).toBe('running-block');
    expect(turn?.busy).toBeUndefined();
  });

});

describe('the provider retry notice', () => {
  it('keeps the attempt, the delay and the error', () => {
    expect(progressOf(event({
      type: 'turn.progress', progress: 'provider-retry', attempt: 2, max_retries: 5, delay_ms: 4_000,
      error: { type: 'llm.routing/provider-retry', message: 'overloaded' },
    }))).toMatchObject({
      kind: 'provider-retry',
      retry: { attempt: 2, maxRetries: 5, delayMs: 4_000, error: 'overloaded' },
    });
  });
});
