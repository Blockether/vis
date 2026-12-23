import { describe, expect, it, vi } from 'vitest';

import councilWake from '../../../../contract/fixtures/council-wake.json';
import activityFixture from '../../../../contract/fixtures/activity.json';
import {
  providerWaitDetail,
  blockBusyDetail,
  reduceRunningTurnEvent,
  foldAttachedTurn,
  mergeStoredPrefix,
  withStoredSteps,
  type RunningTurn,
  type ProviderWait,
} from './running-turn';
import fixture from '../../../../contract/fixtures/attach-stream.json';
import type { AttachedTurn, SseEvent } from './types';

const runningTurn = {
  id: 'gw-thinking',
  request: 'show your plan',
  answer: '',
  iterations: [],
  startedAt: Date.now(),
  status: 'running' as const,
};

function event(value: Record<string, unknown>): SseEvent {
  return value as unknown as SseEvent;
}

function reasoning(text: string): SseEvent {
  return event({
    type: 'content.block.delta',
    turn_id: 'gw-thinking',
    seq: 6,
    iteration: 0,
    block_id: 'gw-thinking:reasoning:0',
    field: 'text',
    text,
    offset: 0,
  });
}

function completed(thinking: string | null): SseEvent {
  return event({
    type: 'iteration.completed',
    turn_id: 'gw-thinking',
    seq: 7,
    iteration: 0,
    thinking,
  });
}

function thought(turn: ReturnType<typeof reduceRunningTurnEvent>): string | undefined {
  return turn?.iterations[0]?.thinking;
}

describe('Council request provenance', () => {
  it('preserves the actual entry and kind from the live event', () => {
    const { council, turn_id, request, request_kind } = councilWake.turns[0];
    const turn = reduceRunningTurnEvent(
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
    expect(reduceRunningTurnEvent(turn, event({ type: 'turn.completed' }))?.council).toEqual(council);
  });
});

// Regression td-a972c8: the Companion kept streamed reasoning that the engine removed.
describe('shared reasoning settlement', () => {
  it('keeps a complete heading supplied by the settled boundary', () => {
    const running = reduceRunningTurnEvent(runningTurn, reasoning('**Planning**'));
    expect(thought(running)).toBe('**Planning**');
    expect(thought(reduceRunningTurnEvent(running, completed('**Planning**')))).toBe(
      '**Planning**',
    );
  });

  it('removes partially streamed prose when the settled boundary rejects it', () => {
    const running = reduceRunningTurnEvent(runningTurn, reasoning('I should inspect the parser…'));
    expect(thought(running)).toBe('I should inspect the parser…');
    expect(thought(reduceRunningTurnEvent(running, completed(null)))).toBe('');
  });
});

describe('Activity ownership inside a running turn', () => {
  const started = () =>
    reduceRunningTurnEvent(
      reduceRunningTurnEvent(null, event({ type: 'turn.started', turn_id: 't-activity' })),
      event({
        type: 'block.started',
        iteration: 1,
        form_index: 0,
        scope: 'python',
        code: 'work()',
      }),
    );

  it('never invents a form for an orphan Activity snapshot', () => {
    const turn = reduceRunningTurnEvent(
      reduceRunningTurnEvent(null, event({ type: 'turn.started', turn_id: 't-orphan' })),
      event({
        type: 'block.activity',
        iteration: 1,
        form_index: 0,
        activity: activityFixture,
      }),
    );

    expect(turn?.iterations).toEqual([]);

    // The iteration exists but owns no such form: the frame must change nothing.
    const owner = started();
    expect(
      reduceRunningTurnEvent(
        owner,
        event({
          type: 'block.activity',
          iteration: 1,
          form_index: 7,
          activity: activityFixture,
        }),
      ),
    ).toBe(owner);
  });

  it('keeps ticker progress separate from the form-owned Activity snapshot', () => {
    const withActivity = reduceRunningTurnEvent(
      started(),
      event({
        type: 'block.activity',
        iteration: 1,
        form_index: 0,
        activity: activityFixture,
      }),
    );
    const withProgress = reduceRunningTurnEvent(
      withActivity,
      event({
        type: 'turn.progress',
        progress: 'provider-call',
        iteration: 1,
        model: 'model-a',
      }),
    );

    expect(withProgress?.progress).toMatchObject({
      kind: 'provider-call',
      model: 'model-a',
    });
    expect(withProgress?.iterations[0]?.forms?.[0]?.activity?.state).toBe('running');
    expect(withProgress).not.toHaveProperty('activity');
  });

  it('accepts settled Activity only from block.activity, never block.output', () => {
    const settledActivity = { ...activityFixture, state: 'succeeded' };
    const settled = reduceRunningTurnEvent(
      started(),
      event({
        type: 'block.activity',
        iteration: 1,
        form_index: 0,
        activity: settledActivity,
      }),
    );
    const afterOutput = reduceRunningTurnEvent(
      settled,
      event({
        type: 'block.output',
        iteration: 1,
        form_index: 0,
        code: 'work()',
        stdout: 'done\n',
        activity: activityFixture,
      }),
    );

    expect(afterOutput?.iterations[0]?.forms?.[0]?.activity?.state).toBe('succeeded');
  });

  it('ignores a form frame that has no owner coordinate', () => {
    const turn = reduceRunningTurnEvent(
      reduceRunningTurnEvent(null, event({ type: 'turn.started', turn_id: 't-ownerless' })),
      event({
        type: 'block.started',
        iteration: 1,
        scope: 'python',
        code: 'work()',
      }),
    );

    expect(turn?.iterations).toEqual([]);
  });
});

describe('canonical turn header metadata', () => {
  const createdAt = 1_789_545_327_000;

  it('learns metadata from a progress frame after the durable turn is allocated', () => {
    const updated = reduceRunningTurnEvent(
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
    expect(reduceRunningTurnEvent(updated, reasoning('working'))).toMatchObject({
      position: 42,
      createdAt,
    });
  });

  it('does not take metadata from a different turn', () => {
    const updated = reduceRunningTurnEvent(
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
    const updated = reduceRunningTurnEvent(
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
    const started = reduceRunningTurnEvent(optimistic, startedFrame('gw-1', 1_009_000));

    expect(started?.startedAt).toBe(1_000_000);
    expect(started?.id).toBe('gw-1');
  });

  it("takes the gateway's stamp for a turn it is not painting yet", () => {
    expect(reduceRunningTurnEvent(null, startedFrame('gw-2', 1_700_000))?.startedAt).toBe(
      1_700_000,
    );
  });
});

// Reported: after a gateway restart the bubble lost its work and looked as if the
// message was sent again. The resumed turn announces the same id again, and the
// stream replays only the steps of the new process.
describe('a turn that a gateway restart continued', () => {
  const step = (position: number) => ({ position, thinking: `step ${position}`, forms: [] });
  const painted: RunningTurn = { ...runningTurn, iterations: [step(1), step(2)], answer: 'so far' };
  const again = event({ type: 'turn.started', turn_id: 'gw-thinking', request: 'show your plan', resumed: true });

  it('keeps the steps it painted when turn.started names it again', () => {
    const resumed = reduceRunningTurnEvent(painted, again);

    expect(resumed?.iterations.map((iteration) => iteration.position)).toEqual([1, 2]);
    expect(resumed?.answer).toBe('so far');
    expect(resumed?.resumed).toBe(true);
  });

  it('ends the restart notice at the first progress frame', () => {
    const resumed = reduceRunningTurnEvent(painted, again);
    expect(resumed?.resumed).toBe(true);
    const progressing = reduceRunningTurnEvent(
      resumed,
      event({ type: 'turn.progress', turn_id: 'gw-thinking', progress: 'provider-call', iteration: 3 }),
    );

    expect(progressing?.resumed).toBeUndefined();
  });

  it('starts empty for a turn it did not paint', () => {
    const other = reduceRunningTurnEvent(painted, event({ type: 'turn.started', turn_id: 'gw-other' }));

    expect(other?.iterations).toEqual([]);
    expect(other?.resumed).toBeUndefined();
  });

  it('shows the stored steps before the first live step once', () => {
    const live: RunningTurn = { ...runningTurn, iterations: [step(3), step(4)] };
    const row = { turn_id: 'gw-thinking', iterations: [step(1), step(2), step(3)], iterations_offset: 5 };
    const merged = withStoredSteps(live, row);

    expect(merged.iterations.map((iteration) => iteration.position)).toEqual([1, 2, 3, 4]);
    expect(merged.iterationsOffset).toBe(5);
    expect(withStoredSteps({ ...runningTurn, iterations: [] }, row).iterations).toHaveLength(3);
    expect(withStoredSteps(live, { ...row, turn_id: 'gw-other' })).toBe(live);
  });
});

// A queued message sent with `→` (PLAN-queue-send-now, Task 4): the gateway's stored
// `turn.input` frame names the step the message reached, and the bubble belongs to
// that step, before any of its reasoning.
describe('a queued message delivered into the running turn', () => {
  const input = (iteration: number, messages: unknown[]) =>
    event({ type: 'turn.input', turn_id: runningTurn.id, seq: 9, iteration, messages });
  const sent = { queued_turn_id: 'q-1', request: 'Also check the tests' };

  it('places the messages on the step the frame names, creating that step', () => {
    const turn = reduceRunningTurnEvent(runningTurn, input(2, [sent]));

    expect(turn?.iterations.map((iteration) => iteration.position)).toEqual([2]);
    expect(turn?.iterations[0]?.user_input).toEqual([sent]);
  });

  it('keeps the reasoning that step already streamed', () => {
    const thinking = reduceRunningTurnEvent(runningTurn, reasoning('plan'));
    const turn = reduceRunningTurnEvent(thinking, input(0, [sent]));

    expect(turn?.iterations[0]).toMatchObject({ thinking: 'plan', user_input: [sent] });
  });

  it('replaces the list on a replayed frame instead of doubling it', () => {
    const once = reduceRunningTurnEvent(runningTurn, input(1, [sent]));
    const twice = reduceRunningTurnEvent(once, input(1, [sent]));

    expect(twice?.iterations[0]?.user_input).toEqual([sent]);
  });

  it('ignores a frame without a readable message', () => {
    const turn = reduceRunningTurnEvent(runningTurn, input(1, [{ queued_turn_id: 'q-2' }]));

    expect(turn).toBe(runningTurn);
  });

  it('leaves a settled bubble alone', () => {
    const settled = { ...runningTurn, status: 'completed' as const };

    expect(reduceRunningTurnEvent(settled, input(1, [sent]))).toBe(settled);
  });
});

describe('extension readiness before the first iteration', () => {
  it('keeps readiness separate from iterations and clears it on provider progress', () => {
    const waiting = reduceRunningTurnEvent(
      runningTurn,
      event({
        type: 'turn.progress',
        turn_id: runningTurn.id,
        progress: 'extension-readiness',
        extension_wait: { stage: 'preparing', started_at: 1_000, package: 'vis-spel' },
      }),
    );
    expect(waiting?.iterations).toEqual([]);
    expect(waiting?.progress?.extensionWait).toEqual({
      stage: 'preparing',
      started_at: 1_000,
      package: 'vis-spel',
    });
    const otherTurn = reduceRunningTurnEvent(
      waiting,
      event({ type: 'turn.progress', turn_id: 'other-turn', progress: 'starting' }),
    );
    expect(otherTurn).toBe(waiting);
    for (const progress of ['starting', 'provider-call']) {
      const next = reduceRunningTurnEvent(
        waiting,
        event({ type: 'turn.progress', turn_id: runningTurn.id, progress }),
      );
      expect(next?.progress?.extensionWait).toBeUndefined();
    }
  });
});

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
    const turn = reduceRunningTurnEvent(runningTurn, notice());

    expect(turn?.progress).toMatchObject({ kind: 'provider-wait', iteration: 2, model: 'model-a' });
    expect(turn?.progress?.wait).toMatchObject({
      silentMs: 25_000,
      awaitingOutput: true,
      connection: 'alive',
      deadline: { inMs: 215_000, action: 'retry' },
    });
    expect(turn?.progress?.wait?.receivedAt).toBeGreaterThanOrEqual(before);
  });

  it('ends when the model sends output', () => {
    const waiting = reduceRunningTurnEvent(runningTurn, notice());

    expect(reduceRunningTurnEvent(waiting, reasoning('Plan'))?.progress).toBeUndefined();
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

// A Python block can run for minutes without a tool call. The ticker said only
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
    const turn = reduceRunningTurnEvent(runningTurn, notice());

    expect(turn?.progress).toMatchObject({ kind: 'running-block', displayLanguage: 'Echo', iteration: 3 });
    expect(turn?.progress?.busy).toMatchObject({ busyMs: 72_000, cpuPercent: 99, deadlineInMs: 228_000 });
    expect(turn?.progress?.busy?.receivedAt).toBeGreaterThanOrEqual(before);
  });

  it('names the CPU use of a block that computes', () => {
    const busy = reduceRunningTurnEvent(runningTurn, notice())?.progress?.busy;

    expect(busy && blockBusyDetail(busy, busy.receivedAt + 5_000)).toBe(
      'No tool call for 1m 17s · Echo CPU 99% · stops in 3m 43s',
    );
  });

  // Regression, user report: a block that sleeps showed "Python CPU 0%", which
  // looked like a stopped process.
  it('says that the runtime waits when the block uses no CPU', () => {
    const busy = reduceRunningTurnEvent(runningTurn, notice({ cpu_percent: 0 }))?.progress?.busy;

    expect(busy && blockBusyDetail(busy, busy.receivedAt)).toBe(
      'No tool call for 1m 12s · Echo is waiting · stops in 3m 48s',
    );
  });

  it('reads the legacy phase and its language', () => {
    const turn = reduceRunningTurnEvent(runningTurn, notice({ progress: 'python', display_language: undefined }));
    expect(turn?.progress).toMatchObject({ kind: 'running-block', displayLanguage: 'Python' });
    expect(turn?.progress?.busy?.displayLanguage).toBe('Python');
  });

  it('ends the notice when the block ends', () => {
    const turn = reduceRunningTurnEvent(
      runningTurn,
      notice({ busy_ms: undefined, deadline_in_ms: undefined, cpu_percent: undefined }),
    );

    expect(turn?.progress?.kind).toBe('running-block');
    expect(turn?.progress?.busy).toBeUndefined();
  });

});

describe('live block text', () => {
  const thinking = (offset: number, text: string) => event({ ...reasoning(text), offset });
  const fold = (frames: SseEvent[]) =>
    frames.reduce<RunningTurn | null>((turn, frame) => reduceRunningTurnEvent(turn, frame), runningTurn);

  it('appends each delta at its offset, and a repeated frame changes nothing', () => {
    const turn = fold([thinking(0, 'Read '), thinking(5, 'the file.'), thinking(5, 'the file.')]);
    expect(thought(turn)).toBe('Read the file.');
  });

  it('replaces the full suffix when the same offset shortens twice', () => {
    expect(thought(fold([thinking(0, 'ABCD'), thinking(0, 'xyz'), thinking(0, 'x')]))).toBe('x');
  });

  it('shows a truncated block tail at its original offset', () => {
    const turn = foldAttachedTurn(null, { turn_id: 'gw-thinking', iteration: 3, is_truncated: true,
      frames: [event({ type: 'turn.started', turn_id: 'gw-thinking' }), { ...thinking(65_536, 'Tail'), iteration: 3 }],
    })!;
    expect(turn.iterations).toMatchObject([{ position: 3, thinking: 'Tail', partial: true }]);
    const more = reduceRunningTurnEvent(turn, { ...thinking(65_540, ' text'), iteration: 3 });
    expect(more?.iterations[0].thinking).toBe('Tail text');
  });

  it('shows the newest text after a gap and rebuilds the block on replay', () => {
    const gap = fold([thinking(5, 'the file.')]);
    expect(thought(gap)).toBe('the file.');
    expect(gap?.streamBases?.['gw-thinking:reasoning:0']).toBe(5);

    const replayed = [thinking(0, 'Read '), thinking(5, 'the file.'), thinking(14, ' Then edit.')].reduce(
      (turn, frame) => reduceRunningTurnEvent(turn, frame),
      gap,
    );
    expect(thought(replayed)).toBe('Read the file. Then edit.');
  });
});

// Regression: typed speech text must not enter the reasoning stream.
describe('typed hands-free records', () => {
  const blocks = [
    { id: 'conversation', type: 'conversation', phase: 'answer', text: 'The diagram is ready.' },
    { id: 'visual', type: 'visual', markdown: '```mermaid\ngraph TD; A-->B;\n```' },
    { id: 'silence', type: 'silence', reason: 'user_requested' },
  ];

  it.each(blocks)('retains and deduplicates a complete $type record on replay', (block) => {
    const frame = event({ type: 'content.block.started', block });
    const first = reduceRunningTurnEvent(runningTurn, frame);
    expect(first?.content).toEqual([block]);
    expect(reduceRunningTurnEvent(first, frame)).toBe(first);
    const snapshot = JSON.stringify(first);
    const restored = JSON.parse(snapshot) as RunningTurn;
    expect(restored.content).toEqual([block]);
    expect(reduceRunningTurnEvent(restored, frame)?.content).toEqual([block]);
    expect(reduceRunningTurnEvent(first, event({
      type: 'content.block.delta', block_id: block.id, field: 'text', text: 'changed', offset: 0,
    }))).toBe(first);
    expect(first?.iterations).toEqual([]);
  });

  it('leaves legacy prose and reasoning starts on their existing delta paths', () => {
    expect(reduceRunningTurnEvent(runningTurn, event({
      type: 'content.block.started', block: { id: 'legacy', type: 'prose', markdown: '' },
    }))).toBe(runningTurn);
  });
});

// Regression: replay may start at iteration completion without content block starts.
describe('presentation iteration replay', () => {
  it('restores canonical history and discards raw assistant prose', () => {
    const content = [{ id: 'replay-progress', type: 'conversation', phase: 'progress', text: 'I am checking.' }];
    const frame = event({ type: 'iteration.completed', iteration: 0, presentation_content: content, assistant_prose: 'RAW JSON' });
    const first = reduceRunningTurnEvent(runningTurn, frame);
    expect(first?.iterations[0].presentation_content).toEqual(content);
    expect(first?.iterations[0].assistant_prose).toBeUndefined();
    const replayed = reduceRunningTurnEvent(first, frame);
    expect(replayed?.iterations).toHaveLength(1);
    expect(replayed?.iterations[0].presentation_content).toEqual(content);
  });
});


it('takes each earlier stored step once and leaves the attached step in place', () => {
  const snapshot = foldAttachedTurn(null, { turn_id: 'gw-thinking', iteration: 3, is_truncated: false,
    frames: [event({ type: 'turn.started', turn_id: 'gw-thinking' }), { ...reasoning('Live step'), iteration: 3 }],
  })!;
  const merged = mergeStoredPrefix(snapshot, [
    { position: 1, thinking: 'First' }, { position: 2, thinking: 'Second' },
    { position: 3, thinking: 'Old open step' },
  ], 3);
  expect(merged.iterations.map(({ position, thinking }) => [position, thinking])).toEqual([
    [1, 'First'], [2, 'Second'], [3, 'Live step'],
  ]);
  expect(mergeStoredPrefix(merged, [{ position: 2, thinking: 'Duplicate' }], 3)).toBe(merged);
});

it('reads a step again when its block ended while the stream was away', () => {
  const start = event({ type: 'turn.started', turn_id: 'gw-thinking' });
  const block = (type: string, iteration: number, rest = {}) =>
    event({ type, turn_id: 'gw-thinking', iteration, form_index: 0, code: 'await tests()', ...rest });
  const held = [
    start,
    block('block.started', 1), block('block.output', 1, { duration_ms: 20 }),
    block('block.started', 2),
  ].reduce<RunningTurn | null>(reduceRunningTurnEvent, null);
  const attached = foldAttachedTurn(held, {
    turn_id: 'gw-thinking', iteration: 3, is_truncated: false, frames: [start, block('block.started', 3)],
  })!;
  expect(attached.iterations.map((step) => [step.position, step.partial ?? false])).toEqual([
    [1, false], [2, true], [3, false],
  ]);
});

const compactions = fixture.compactions as unknown as { name: string; log: SseEvent[]; state: AttachedTurn | null }[];
const foldSteps = (frames: SseEvent[], first: number) => frames.reduce<RunningTurn | null>(reduceRunningTurnEvent, null)
  ?.iterations.filter((step) => (step.position ?? 0) >= first) ?? [];

it.each(compactions)('keeps the open steps: $name', ({ log, state }) => {
  const clock = vi.spyOn(Date, 'now').mockReturnValue(1765000100000);
  try {
    if (!state) {
      expect(log.at(-1)?.type).toBe('turn.completed');
      expect(foldSteps(log, Infinity)).toEqual([]);
      return;
    }
    const snapshot = foldAttachedTurn(null, state)!;
    const stubs = state.frames.filter((frame) => frame.type === 'event.elided' && frame.reason === 'frame_size');
    if (state.is_truncated || stubs.length) {
      expect(snapshot.id).toBe(log[0].turn_id);
      expect(snapshot.latestIteration).toBe(state.iteration);
      expect(snapshot.iterations.find((step) => step.position === state.iteration)?.partial).toBe(true);
      expect(snapshot.progress?.kind).toBe([...state.frames].reverse().find((frame) => frame.type === 'turn.progress')?.progress);
      if (stubs.length) {
        expect(stubs[0].event_type).toBe(log.find((frame) => frame.seq === stubs[0].seq)?.type);
        const normalized = log.map((frame) => {
          const stub = stubs.find((one) => one.seq === frame.seq);
          return stub ? { ...stub, iteration: state.iteration } : frame;
        });
        expect(snapshot.iterations).toEqual(foldSteps(normalized, state.iteration));
      }
    } else {
      expect(snapshot.iterations).toEqual(foldSteps(log, state.iteration));
      expect(snapshot.progress).toEqual(log.reduce<RunningTurn | null>(reduceRunningTurnEvent, null)?.progress);
    }
  } finally {
    clock.mockRestore();
  }
});
