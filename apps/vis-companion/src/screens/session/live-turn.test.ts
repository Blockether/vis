import { describe, expect, it } from 'vitest';

import councilWake from '../../../../../contract/fixtures/council-wake.json';
import { attachedLiveTurn, reduceLiveTurn, type RunningTurn } from './live-turn';
import type { SseEvent } from '../../lib/types';

function event(value: Record<string, unknown>): SseEvent {
  return value as unknown as SseEvent;
}

const runningTurn: RunningTurn = {
  id: 'gw-thinking',
  request: 'show your plan',
  startedAt: 5_000,
  status: 'running',
};

describe('Council request provenance', () => {
  it('preserves the actual entry and kind from the live event', () => {
    const { council, turn_id, request, request_kind } = councilWake.turns[0];
    const turn = reduceLiveTurn(
      null,
      event({
        type: 'turn.started',
        turn_id,
        request,
        request_kind,
        council,
      }),
    );
    expect(turn?.requestKind).toBe('council');
    expect(turn?.request).toBe(council.content);
    expect(turn?.council).toEqual(council);
    expect(reduceLiveTurn(turn, event({ type: 'turn.completed' }))?.council).toEqual(council);
  });
});


describe('canonical turn header metadata', () => {
  const createdAt = 1_789_545_327_000;

  it('learns metadata from a progress frame after the durable turn is allocated', () => {
    const updated = reduceLiveTurn(
      runningTurn,
      event({
        type: 'turn.progress',
        turn_id: runningTurn.id,
        position: 42,
        created_at: createdAt,
        progress: 'thinking',
        iteration: 7,
      }),
    );
    expect(updated).toMatchObject({
      position: 42,
      createdAt,
      startedAt: runningTurn.startedAt,
      progress: { kind: 'thinking', iteration: 7 },
    });
    expect(reduceLiveTurn(updated, event({ type: 'step.text', turn_id: runningTurn.id }))).toMatchObject({
      position: 42,
      createdAt,
    });
  });

  it('does not take metadata from a different turn', () => {
    const updated = reduceLiveTurn(
      runningTurn,
      event({
        type: 'turn.progress',
        turn_id: 'other-turn',
        position: 99,
        created_at: createdAt,
      }),
    );
    expect(updated?.position).toBeUndefined();
    expect(updated?.createdAt).toBeUndefined();
  });

  it('uses a known start-frame position without replacing the device elapsed clock', () => {
    const updated = reduceLiveTurn(
      runningTurn,
      event({
        type: 'turn.started',
        turn_id: runningTurn.id,
        position: 42,
        created_at: createdAt,
        started_at: createdAt,
      }),
    );
    expect(updated).toMatchObject({ position: 42, createdAt, startedAt: runningTurn.startedAt });
  });
});

// Regression, reported from a phone: "when a new turn starts there is sometimes a
// flicker, as if the status went from sent to accepted by the gateway". The
// elapsed line under "Vis" counts `Date.now() - startedAt` on the DEVICE, and
// `turn.started` carries the GATEWAY host's `started_at`: adopting it moved the
// counter by the whole clock difference the instant the frame landed — forward by
// the skew, or back to 0ms on a phone running ahead.
describe('the turn this device started', () => {
  const optimistic = { ...runningTurn, id: '', startedAt: 1_000_000 };
  const startedFrame = (id: string, at: number) =>
    event({ type: 'turn.started', turn_id: id, request: 'show your plan', started_at: at });

  it('keeps its own clock when turn.started names it', () => {
    const started = reduceLiveTurn(optimistic, startedFrame('gw-1', 1_009_000));

    expect(started?.startedAt).toBe(1_000_000);
    expect(started?.id).toBe('gw-1');
  });

  it("takes the gateway's stamp for a turn it is not painting yet", () => {
    expect(reduceLiveTurn(null, startedFrame('gw-2', 1_700_000))?.startedAt).toBe(
      1_700_000,
    );
  });
});

// Reported: after a gateway restart the bubble lost its work and looked as if the
// message was sent again. The resumed turn announces the same id again, and the
// Reported: after a gateway restart the bubble lost its work and looked as if the
// message was sent again. The resumed turn announces the same id again.
describe('a turn that a gateway restart continued', () => {
  const again = event({ type: 'turn.started', turn_id: 'gw-thinking', request: 'show your plan', resumed: true });

  it('keeps the restart notice until the first progress frame', () => {
    const resumed = reduceLiveTurn(runningTurn, again);
    expect(resumed?.resumed).toBe(true);
    const progressing = reduceLiveTurn(
      resumed,
      event({ type: 'turn.progress', turn_id: 'gw-thinking', progress: 'provider-call', iteration: 3 }),
    );
    expect(progressing?.resumed).toBeUndefined();
  });

  it('does not mark another turn as resumed', () => {
    expect(reduceLiveTurn(runningTurn, event({ type: 'turn.started', turn_id: 'gw-other' }))?.resumed)
      .toBeUndefined();
  });
});

describe('extension readiness before the first iteration', () => {
  it('keeps readiness in the header and clears it on provider progress', () => {
    const waiting = reduceLiveTurn(
      runningTurn,
      event({
        type: 'turn.progress',
        turn_id: runningTurn.id,
        progress: 'extension-readiness',
        extension_wait: { stage: 'preparing', started_at: 1_000, package: 'vis-spel' },
      }),
    );
    expect(waiting?.progress?.extensionWait).toEqual({
      stage: 'preparing',
      started_at: 1_000,
      package: 'vis-spel',
    });
    const otherTurn = reduceLiveTurn(
      waiting,
      event({ type: 'turn.progress', turn_id: 'other-turn', progress: 'starting' }),
    );
    expect(otherTurn).toBe(waiting);
    for (const progress of ['starting', 'provider-call']) {
      const next = reduceLiveTurn(
        waiting,
        event({ type: 'turn.progress', turn_id: runningTurn.id, progress }),
      );
      expect(next?.progress?.extensionWait).toBeUndefined();
    }
  });
});

describe('a provider wait notice', () => {
  const waiting = reduceLiveTurn(runningTurn, event({
    type: 'turn.progress', turn_id: runningTurn.id, progress: 'provider-wait',
    silent_ms: 20_000, awaiting_output: true,
  }));

  it.each([
    ['the step opens', { type: 'step.updated', step: { id: 'gw-thinking:1', position: 1, status: 'running' } }],
    ['the first text', { type: 'step.text', step_id: 'gw-thinking:1', field: 'thinking', offset: 0, text: 'Plan' }],
    ['the first block', { type: 'block.updated', step_id: 'gw-thinking:1', block: { index: 0, status: 'running' } }],
  ])('ends at %s', (_name, output) => {
    expect(waiting?.progress?.wait?.silentMs).toBe(20_000);
    const next = reduceLiveTurn(waiting, event({ ...output, turn_id: runningTurn.id }));
    expect(next?.progress?.wait).toBeUndefined();
  });

  it('stays while another turn makes output', () => {
    expect(reduceLiveTurn(waiting, event({ type: 'step.text', turn_id: 'gw-other', text: 'Plan' }))).toBe(waiting);
  });
});

describe('the turn at attach', () => {
  const attached = { turn_id: 'gw-thinking', start: { turn_id: 'gw-thinking', request: 'show your plan', started_at: 1_000 }, steps: [] };

  it('keeps the clock of an own bubble', () => {
    expect(attachedLiveTurn(runningTurn, attached, 9_000).startedAt).toBe(5_000);
  });

  it('measures the elapsed time on the clock of the gateway', () => {
    const before = Date.now();
    const turn = attachedLiveTurn(null, attached, 9_000);
    expect(turn.startedAt).toBeGreaterThanOrEqual(before - 8_000);
    expect(turn.startedAt).toBeLessThanOrEqual(Date.now() - 8_000);
  });
});
