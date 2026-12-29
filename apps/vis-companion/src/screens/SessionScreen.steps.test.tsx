// @vitest-environment jsdom
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { act, cleanup, fireEvent, screen } from '@testing-library/react';

import stepFixture from '../../../../contract/fixtures/transcript-steps.json';
import { stepRevisions } from '../dev/story-steps';
import { attached } from '../lib/attach-test-fixture';
import type { ActivityProjection, Step, TranscriptTurn, TurnProgressPayload } from '../lib/wire.generated';
import { GatewayError } from '../lib/gateway';
import type { EventOf, HeldTurn } from '../lib/types';
import {
  attachedTurn, blockUpdated, renderSessionScreen, sessionFixture, stepText, stepUpdated, subscriptionHub,
  turnEnded, turnRow, turnStep,
} from './session-screen-harness';
import { sseEvent } from '../test-events';

const tid = 't-live';
const START = new Date('2026-10-03T08:00:00Z').getTime();

beforeEach(() => {
  vi.useFakeTimers();
  vi.setSystemTime(START);
});

afterEach(async () => {
  cleanup();
  await act(() => vi.advanceTimersByTimeAsync(0));
  vi.useRealTimers();
  vi.restoreAllMocks();
});

const tick = (ms = 200) => act(() => vi.advanceTimersByTimeAsync(ms));
const running = (code: string, started_at = START) => ({ status: 'running' as const, code, started_at });
const answered = (steps: Step[]) => ({ turn_id: tid, revisions: stepRevisions(steps), steps });

/** The digest rows of the transcript, as `[label, time]`. */
const digests = () => [...document.querySelectorAll('[data-digest-row]')].map((row) => {
  const button = row.querySelector('[data-step-digest]')!;
  return { label: button.getAttribute('aria-label') ?? '', text: row.textContent ?? '' };
});
const runningDigests = () => digests().filter(({ label }) => /running/i.test(label));

type Read = (sid: string, tid: string, positions: number[]) => Promise<unknown>;

function openTurn(steps: Step[], client: Record<string, unknown> = {}, attachProgress?: TurnProgressPayload) {
  const hub = subscriptionHub();
  const readTurnSteps = vi.fn<Read>(() => new Promise(() => {}));
  renderSessionScreen({
    session: sessionFixture({ live: true, status: 'running', current_turn_id: tid, running_request: 'Do the work' }),
    attachSteps: steps,
    attachProgress,
    client: { readTurnSteps, ...client },
    subscriptions: hub,
  });
  return { hub, readTurnSteps: (client.readTurnSteps ?? readTurnSteps) as typeof readTurnSteps };
}

const note = (position: number, text: string, code: string, started_at = START): Step =>
  turnStep(tid, position, { assistant_prose: text, blocks: [running(code, started_at)] });

// Reported: two blocks looked as if they ran at once, and the time of the first never stopped.
it.each(['an attach', 'the next step'])('stops an earlier block whose end was lost, from %s', async (source) => {
  const first = note(1, 'First note.', 'slow()');
  let answer: (value: unknown) => void = () => {};
  const readTurnSteps = vi.fn<Read>(() => new Promise((resolve) => { answer = resolve; }));
  const { hub } = openTurn([first], { readTurnSteps });
  await tick(5_000);
  expect(runningDigests()).toHaveLength(1);
  expect(digests()[0].text).toMatch(/5s/);

  const closed: Step = {
    ...first, status: 'done', revision: 3, blocks: [{ ...first.blocks[0], status: 'done', duration_ms: 2_000 }],
  };
  const second = note(2, 'Second note.', 'next()', START + 5_000);
  act(() => hub.emit(source === 'an attach'
    ? attached('s1', { reset: false, seq: 9, turn: attachedTurn(tid, [closed, second]) })
    : stepUpdated(tid, second, { previous: stepRevisions([closed])[0], seq: 9 })));
  await tick();
  // The read of the closed step still waits. The gateway already said that it ended.
  expect(readTurnSteps.mock.calls.map(([, id, positions]) => [id, positions])).toEqual([[tid, [1]]]);
  expect(digests()).toHaveLength(2);
  expect(runningDigests()).toHaveLength(1);
  expect(digests()[1].label).toMatch(/running/i);
  const stopped = digests()[0].text;
  await tick(4_000);
  expect(digests()[0].text).toBe(stopped);
  expect(digests()[1].text).toMatch(/4s/);

  await act(async () => answer(answered([closed])));
  await tick();
  expect(digests()[0].text).toMatch(/2(\.0)?s/);
  expect(runningDigests()).toHaveLength(1);
  expect(readTurnSteps).toHaveBeenCalledOnce();
});

it.each([true, false])('reads its own turn once when a reconnect finds another turn: %s', async (other) => {
  const work = note(1, 'Work of the first turn.', 'slow()');
  const closed: Step = {
    ...work, status: 'done', revision: 4, assistant_prose: 'Full work of the first turn.',
    blocks: [{ ...work.blocks[0], status: 'done', duration_ms: 1_000 }],
  };
  const content = [{ id: 'answer', type: 'prose' as const, markdown: 'The end that was lost.' }];
  let rows: HeldTurn[] = [];
  const turnStatus = vi.fn(async () => {
    rows = [turnRow({ turn_id: tid, request: 'Do the work', content, steps: [], revisions: stepRevisions([closed]) })];
    return { status: 'completed', content };
  });
  const readTurnSteps = vi.fn<Read>(async () => answered([closed]));
  const { hub } = openTurn([work], { turnStatus, readTurnSteps, transcript: async () => rows });
  await tick();
  expect(screen.getByText('Work of the first turn.')).toBeInTheDocument();

  act(() => hub.emit(attached('s1', { reset: false, seq: 20, turn: other
    ? attachedTurn('t-next', [turnStep('t-next', 1, { assistant_prose: 'Work of the next turn.' })], { request: 'Next request' })
    : null })));
  // No frame without the work of the turn.
  expect(screen.getByText(/ork of the first turn\./)).toBeInTheDocument();
  await tick(3_000);
  expect(turnStatus.mock.calls).toEqual([['s1', tid, expect.any(AbortSignal)]]);
  expect(readTurnSteps.mock.calls.map(([, id, positions]) => [id, positions])).toEqual([[tid, [1]]]);
  expect(screen.getByText('The end that was lost.')).toBeInTheDocument();
  expect(screen.getByText('Full work of the first turn.')).toBeInTheDocument();
  expect(runningDigests()).toHaveLength(0);
  expect(!!screen.queryByText('Work of the next turn.')).toBe(other);
  expect(!!screen.queryByRole('button', { name: 'Stop response' })).toBe(other);
  if (!other) return;
  // The same snapshot again reads nothing.
  act(() => hub.emit(attached('s1', { reset: false, seq: 20, turn: attachedTurn('t-next', [], { request: 'Next request' }) })));
  await tick(1_000);
  expect(turnStatus).toHaveBeenCalledOnce();
});

// A reconnect that finds no turn guesses that the held turn is complete, until its own read.
it.each(['retry', 'next reconnect'])('replaces the guessed end after failed reads, at the %s', async (at) => {
  let isUp = false;
  const content = [{ id: 'n', type: 'notice', code: 'provider', message: 'The provider refused.' }];
  const turnStatus = vi.fn(async () => {
    if (!isUp) throw new GatewayError(503, 'Busy');
    return { status: 'failed', content };
  });
  const { hub } = openTurn([turnStep(tid, 1, { assistant_prose: 'Some work.' })], { turnStatus, transcript: async () => [] });
  await tick();
  act(() => hub.emit(attached('s1', { reset: false, seq: 20, turn: null })));
  await tick();
  expect(turnStatus).toHaveBeenCalledOnce();
  if (at === 'retry') isUp = true;
  await tick(10 * 60_000);
  const reads = turnStatus.mock.calls.length;
  if (at === 'retry') expect(reads).toBe(2);
  else {
    // Bounded: no request after the last wait.
    expect(reads).toBeGreaterThan(2);
    expect(reads).toBeLessThanOrEqual(6);
    isUp = true;
    act(() => hub.emit(attached('s1', { reset: false, seq: 21, turn: null })));
    await tick();
    expect(turnStatus).toHaveBeenCalledTimes(reads + 1);
  }
  expect(screen.getByText('The provider refused.')).toBeInTheDocument();
  expect(screen.getByText('Some work.')).toBeInTheDocument();
  const settled = turnStatus.mock.calls.length;
  act(() => hub.emit(attached('s1', { reset: false, seq: 22, turn: null })));
  await tick(10 * 60_000);
  expect(turnStatus).toHaveBeenCalledTimes(settled);
});

it('starts one read per reconnect and drops the retries of the one before', async () => {
  const turnStatus = vi.fn(async () => { throw new GatewayError(0, 'Offline'); });
  const { hub } = openTurn([turnStep(tid)], { turnStatus });
  await tick();
  for (let seq = 20; seq < 25; seq += 1) {
    act(() => hub.emit(attached('s1', { reset: false, seq, turn: null })));
    await tick(0);
  }
  expect(turnStatus).toHaveBeenCalledTimes(5);
  await tick(10 * 60_000);
  expect(turnStatus.mock.calls.length).toBeLessThanOrEqual(10);
});

it.each([404, 410])('does not repeat a read of a turn that is gone: %i', async (status) => {
  const turnStatus = vi.fn(async () => {
    // The client answers null for 404.
    if (status === 404) return null;
    throw new GatewayError(status, 'Gone');
  });
  const { hub } = openTurn([turnStep(tid, 1, { assistant_prose: 'Some work.' })], { turnStatus });
  await tick();
  expect(screen.getByText('Some work.')).toBeInTheDocument();
  act(() => hub.emit(attached('s1', { reset: false, seq: 20, turn: null })));
  await tick();
  // The gateway does not know the turn, so no row says that it completed.
  expect(screen.queryByText('Some work.')).toBeNull();
  expect(screen.queryByText('Do the work')).toBeNull();
  await tick(10 * 60_000);
  act(() => hub.emit(attached('s1', { reset: false, seq: 21, turn: null })));
  await tick(10 * 60_000);
  expect(turnStatus).toHaveBeenCalledOnce();
});

it('stops the block of a cancelled turn and keeps its work', async () => {
  const work = note(1, 'Work before the stop.', 'slow()');
  const { hub, readTurnSteps } = openTurn([work]);
  await tick(3_000);
  const stopped: Step = {
    ...work, status: 'cancelled', revision: 2,
    blocks: [{ ...work.blocks[0], status: 'cancelled', duration_ms: 3_000 }],
  };
  act(() => {
    hub.emit(stepUpdated(tid, stopped, { seq: 5 }));
    hub.emit(turnEnded(tid, [stopped], { status: 'cancelled', content: [], seq: 6 }));
  });
  await tick();
  expect(screen.getByText('Work before the stop.')).toBeInTheDocument();
  expect(runningDigests()).toHaveLength(0);
  expect(digests()[0].label).toMatch(/cancelled/i);
  const text = digests()[0].text;
  await tick(4_000);
  expect(digests()[0].text).toBe(text);
  expect(screen.queryByRole('button', { name: 'Stop response' })).not.toBeInTheDocument();
  expect(readTurnSteps).not.toHaveBeenCalled();
});

it('stops the block that a gateway restart interrupted and shows the next step', async () => {
  const work = note(1, 'Work before the restart.', 'slow()');
  const { hub } = openTurn([work], { readTurnSteps: vi.fn<Read>(async () => answered([interrupted])) });
  const interrupted: Step = {
    ...work, status: 'interrupted', revision: 2,
    blocks: [{ ...work.blocks[0], status: 'interrupted', duration_ms: 3_000 }],
  };
  await tick(3_000);
  act(() => {
    hub.emit(attached('s1', { epoch: 'epoch-2', reset: true, seq: 1, turn: attachedTurn(tid, [interrupted], { request: 'Do the work' }) }));
    hub.emit(stepUpdated(tid, turnStep(tid, 2), { previous: stepRevisions([interrupted])[0], seq: 2 }));
    hub.emit(stepText(tid, 1, 'Work goes on.', { position: 2, seq: 3 }));
    hub.emit(blockUpdated(tid, 2, running('next()', START + 3_000), { position: 2, seq: 4 }));
  });
  await tick();
  expect(screen.getByText('Work before the restart.')).toBeInTheDocument();
  expect(screen.getByText('Work goes on.')).toBeInTheDocument();
  expect(digests()).toHaveLength(2);
  expect(runningDigests()).toEqual([digests()[1]]);
  const text = digests()[0].text;
  await tick(4_000);
  expect(digests()[0].text).toBe(text);
  expect(screen.getAllByText('Do the work')).toHaveLength(1);
  expect(screen.getByRole('button', { name: 'Stop response' })).toBeInTheDocument();
});

const GATEWAY_STOP = 'Vis stopped before this turn ended.';

// A gateway stop is no cancel of the user and no error of the model.
it.each(['its event', 'a reload', 'a missed end'])('shows a turn that a gateway stop ended, from %s', async (source) => {
  const work = note(1, 'Work before the stop.', 'slow()');
  const stopped: Step = {
    ...work, status: 'interrupted', revision: 2,
    blocks: [{ ...work.blocks[0], status: 'interrupted', duration_ms: 3_000 }],
  };
  const row = turnRow({ turn_id: tid, request: 'Do the work', status: 'interrupted', content: [],
    steps: [stopped], revisions: stepRevisions([stopped]) });
  if (source === 'a reload') {
    renderSessionScreen({ client: { transcript: async () => [row], openingTranscript: async () => [row] } });
  } else {
    const { hub } = openTurn([work], {
      turnStatus: async () => ({ status: 'interrupted', content: [] }),
      transcript: async () => source === 'a missed end' ? [row] : [],
      readTurnSteps: vi.fn<Read>(async () => answered([stopped])),
    });
    await tick();
    act(() => hub.emit(source === 'its event'
      ? turnEnded(tid, [stopped], { status: 'interrupted', content: [], error: 'gateway stopped', seq: 6 })
      : attached('s1', { reset: false, seq: 20, turn: null })));
  }
  await tick(3_000);
  expect(screen.getAllByText(GATEWAY_STOP).length).toBeGreaterThan(0);
  expect(screen.getByText('Work before the stop.')).toBeInTheDocument();
  expect(screen.queryByText(/cancelled by user/i)).toBeNull();
  expect(screen.queryByRole('alert')).toBeNull();
  expect(runningDigests()).toHaveLength(0);
  expect(screen.queryByRole('button', { name: 'Stop response' })).toBeNull();
});

it('shows the calls that a stop left out as not run', async () => {
  const work = note(1, 'Two calls.', 'first()');
  const { hub } = openTurn([work]);
  await tick(3_000);
  const stopped: Step = {
    ...work, status: 'cancelled', revision: 2,
    blocks: [
      { ...work.blocks[0], status: 'done', duration_ms: 3_000 },
      { id: `${tid}:1:1`, index: 1, status: 'cancelled', code: 'second()' },
    ],
  };
  act(() => {
    hub.emit(stepUpdated(tid, stopped, { seq: 5 }));
    hub.emit(turnEnded(tid, [stopped], { status: 'cancelled', content: [], seq: 6 }));
  });
  await tick();
  expect(digests()[0].label).toMatch(/1 not run/);
  expect(digests()[0].label).not.toMatch(/cancelled|failed|running/);
  expect(document.querySelector('[data-step-digest]')!.className).not.toContain('text-err-ink');
  const { text } = digests()[0];
  await tick(5_000);
  expect(digests()[0].text).toBe(text);
});

/** What moves on the screen: running rows, spinners and the times of the digests. */
const moving = () => ({
  digests: runningDigests().length,
  spinners: document.querySelectorAll('svg.animate-spin, [aria-label="Running"]').length,
});

// Reported: a step whose end was lost showed as running for as long as its read failed.
it.each(['no turn', 'another turn'])('holds the steps still when the gateway runs %s', async (runs) => {
  const failsLate = (delay: number) => new Promise((_, reject) => {
    setTimeout(() => reject(new GatewayError(503, 'Busy')), delay);
  });
  const activity: ActivityProjection = {
    state: 'running', counts: { running: 1, succeeded: 0, failed: 0, cancelled: 0 },
    rows: [{ id: 'r1', sequence: 1, operation: 'bash', presenter: 'shell', signal: 'generic', state: 'running',
      summary: 'git status', resources: [], evidence: [], fallback: { headline: 'Run', object: 'git status' } }],
  };
  const work = turnStep(tid, 1, { assistant_prose: 'Some work.',
    blocks: [{ ...running('slow()'), activity }, { ...running('silent()'), index: 1 }] });
  const { hub } = openTurn([work], { turnStatus: () => failsLate(20_000), readTurnSteps: () => failsLate(20_000) },
    { turn_id: tid, iteration: 1, progress: 'running-block', busy_ms: 30_000 });
  await tick(65_000);
  fireEvent.click(document.querySelector('[data-step-digest]')!);
  await tick();
  expect(moving().digests).toBe(1);
  expect(moving().spinners).toBeGreaterThan(1);
  expect(digests()[0].text).toMatch(/2m 10s/);

  act(() => hub.emit(attached('s1', { reset: false, seq: 20, turn: runs === 'no turn' ? null
    : attachedTurn('t-next', [turnStep('t-next', 1, { assistant_prose: 'Next work.' })], { request: 'Next request' }) })));
  const own = () => document.querySelector(`[data-turn-id="${tid}"]`)!;
  const [first] = digests();
  // The read hangs, then fails, then runs out of retries.
  for (const wait of [0, 5_000, 20_000, 10 * 60_000]) {
    await tick(wait);
    expect(own().querySelectorAll('svg.animate-spin, [aria-label="Running"]')).toHaveLength(0);
    expect(own().querySelector('[data-step-digest]')!.getAttribute('aria-label')).not.toMatch(/running|done|cancelled|failed/i);
    expect(own().textContent).not.toMatch(/running|cancelled|interrupted|failed/i);
    expect(digests()[0].text).toBe(first.text);
    expect(first.text).toMatch(/2m 10s/);
    expect(!!document.querySelector('[data-live-phase]')).toBe(runs === 'another turn');
  }
  expect(screen.getByText('Some work.')).toBeInTheDocument();

  // The gateway says that the turn runs after all.
  act(() => hub.emit(attached('s1', { reset: false, seq: 21, turn: attachedTurn(tid, [work], { request: 'Do the work' }) })));
  await tick();
  expect(moving().digests).toBe(1);
  const again = digests()[0].text;
  await tick(5_000);
  expect(digests()[0].text).not.toBe(again);
  expect(document.querySelector('[data-live-phase]')).not.toBeNull();
});

it('claims no end for a turn whose end it did not read', async () => {
  const settleTurn = vi.fn();
  const { hub } = openTurn([turnStep(tid, 1, { assistant_prose: 'Some work.' })],
    { turnStatus: () => new Promise(() => {}), settleTurn });
  await tick();
  act(() => hub.emit(attached('s1', { reset: false, seq: 20, turn: null })));
  await tick(5_000);
  const row = document.querySelector<HTMLElement>(`[data-turn-id="${tid}"]:not([data-live])`)!;
  expect(row).toHaveTextContent('Some work.');
  const answer = row.querySelector('article[data-search-side="reply"]');
  expect(answer).toHaveTextContent('Some work.');
  expect(answer?.textContent).not.toMatch(/unknown|completed|done|no response/i);
  // The footer belongs to a finished answer.
  expect(row.querySelector('footer, [data-message-actions] [aria-label="Fork from this turn"]')).toBeNull();
  // Only a turn with an end goes to the stored copy.
  expect(settleTurn).not.toHaveBeenCalled();
});

it('attaches again once when the turn read contradicts the attach', async () => {
  const work = note(1, 'Some work.', 'slow()');
  const turnStatus = vi.fn(async () => ({ status: 'running' }));
  const refreshSession = vi.fn();
  const hub = Object.assign(subscriptionHub(), { refreshSession });
  renderSessionScreen({
    session: sessionFixture({ live: true, status: 'running', current_turn_id: tid, running_request: 'Do the work' }),
    attachSteps: [work], client: { turnStatus, readTurnSteps: () => new Promise(() => {}) }, subscriptions: hub,
  });
  await tick();
  const attach = (seq: number, turn: ReturnType<typeof attachedTurn> | null) =>
    act(() => hub.emit(attached('s1', { reset: false, seq, turn })));
  attach(20, null);
  await tick();
  expect(refreshSession.mock.calls).toEqual([['s1', { resume: true }]]);
  // The same answer again starts no loop.
  attach(21, null);
  await tick(10 * 60_000);
  expect(refreshSession).toHaveBeenCalledOnce();
  expect(runningDigests()).toHaveLength(0);

  attach(22, attachedTurn(tid, [work], { request: 'Do the work' }));
  await tick();
  expect(runningDigests()).toHaveLength(1);
  expect(screen.getAllByText('Some work.')).toHaveLength(1);
  expect(screen.getByRole('button', { name: 'Stop response' })).toBeInTheDocument();
  // A new loss gets its own attach.
  attach(23, null);
  await tick();
  expect(refreshSession).toHaveBeenCalledTimes(2);
});

// The frames and the stored steps of the contract, live and after a reload.
const contractEnds = [
  ['cancel keeps the calls that never ran', 'Cancelled by user.', /1 cancelled · 2 not run/],
  ['a fatal result keeps the calls that never ran', null, /1 failed · 2 not run/],
  ['a gateway stop ends the turn', GATEWAY_STOP, /1 interrupted · 2 not run/],
] as const;
it.each(contractEnds.flatMap((end) => [[...end, 'live'], [...end, 'reload']] as const))(
  'follows the contract: %s, %s %s %s', async (name, phase, counts, source) => {
    const found = stepFixture.cases.find((entry) => entry.name === name)!;
    const log = found.log as unknown as EventOf<'step.updated' | 'turn.completed'>[];
    const stored = found.stored as unknown as Step[];
    const id = log[0]!.turn_id;
    const { status, error } = log.at(-1) as unknown as { status: TranscriptTurn['status']; error?: string };
    const row = turnRow({ turn_id: id, request: 'Run the tests.', status, content: [], steps: stored, revisions: stepRevisions(stored) });
    if (source === 'reload') {
      renderSessionScreen({ client: { transcript: async () => [row] } });
    } else {
      const hub = subscriptionHub();
      renderSessionScreen({ subscriptions: hub, client: {
        readTurnSteps: async () => ({ turn_id: id, revisions: stepRevisions(stored), steps: stored }),
      } });
      await tick();
      for (const event of log) {
        act(() => hub.emit(event));
        await tick();
      }
    }
    await tick(3_000);
    if (phase) expect(screen.getAllByText(phase).length).toBeGreaterThan(0);
    else expect(screen.queryByText(GATEWAY_STOP) ?? screen.queryByText('Cancelled by user.')).toBeNull();
    // The reason of a gateway stop is no error of the model.
    if (status === 'interrupted') expect(screen.queryByText(error!)).toBeNull();
    expect(digests()).toHaveLength(1);
    expect(digests()[0].label).toMatch(counts);
    fireEvent.click(document.querySelector('[data-step-digest]')!);
    await tick();
    const output = screen.queryByRole('tab', { name: 'Code' });
    if (output) fireEvent.click(output);
    expect([...document.querySelectorAll('[data-execution-code]')].filter((node) => /\(not run\)/.test(node.textContent ?? '')))
      .toHaveLength(2);
    expect(document.querySelectorAll('svg.animate-spin')).toHaveLength(0);
    expect(screen.queryByRole('button', { name: 'Stop response' })).toBeNull();
  },
);

// The output limit cut the reply: its calls never ran, and the model sends them again.
it('shows a cut reply as calls that did not run, and the turn goes on', async () => {
  const cut = turnStep(tid, 1, { status: 'failed', revision: 2,
    error: { type: 'provider/failure', message: 'The reply hit the output token limit and was cut.' },
    blocks: [0, 1].map((index) => ({ index, id: `${tid}:1:${index}`, status: 'cancelled' as const,
      code: `cut_${index}()`, tool_call_id: `call-${index}`, error: 'This call was not run.' })) });
  const { hub } = openTurn([turnStep(tid)]);
  await tick();
  act(() => hub.emit(stepUpdated(tid, cut, { seq: 5 })));
  await tick();
  expect(digests()).toHaveLength(1);
  expect(digests()[0].label).toMatch(/: 2 not run$/);
  expect(document.querySelector('[data-step-digest]')!.className).not.toContain('text-err-ink');
  expect(document.querySelectorAll('[data-digest-row] svg.animate-spin')).toHaveLength(0);
  expect(screen.getByRole('button', { name: 'Stop response' })).toBeInTheDocument();

  act(() => hub.emit(stepUpdated(tid, note(2, 'Smaller calls.', 'again()'), { previous: stepRevisions([cut])[0], seq: 6 })));
  await tick(2_000);
  expect(screen.getByText('Smaller calls.')).toBeInTheDocument();
  expect(runningDigests()).toHaveLength(1);
  expect(digests()[0].label).toMatch(/: 2 not run$/);
});

it('removes the partial reply when the provider layer asks again', async () => {
  const hub = Object.assign(subscriptionHub(), {
    subscribeConnection: (set: (connected: boolean) => void) => { set(true); return () => {}; },
  });
  renderSessionScreen({ session: sessionFixture({ live: true, status: 'running', current_turn_id: tid }),
    attachSteps: [turnStep(tid)], subscriptions: hub });
  await tick();
  act(() => {
    hub.emit(stepText(tid, 1, 'A partial thought.', { field: 'thinking', seq: 5 }));
    hub.emit(stepText(tid, 2, 'A partial reply.', { seq: 6 }));
    hub.emit(blockUpdated(tid, 3, running('partial()'), { seq: 7 }));
  });
  await tick();
  expect(screen.getByText('A partial reply.')).toBeInTheDocument();
  expect(digests()).toHaveLength(1);

  act(() => {
    hub.emit(stepUpdated(tid, turnStep(tid, 1, { revision: 5, thinking: '', assistant_prose: '' }), { seq: 8 }));
    hub.emit(sseEvent('turn.progress', { session_id: 's1', turn_id: tid, seq: 9, iteration: 1, progress: 'provider-retry',
      reason: 'stream-truncated', model: 'model', attempt: 1, max_retries: 3, delay_ms: 1_000,
      error: { type: 'llm.routing/provider-retry', message: 'The stream ended.' } }));
  });
  await tick();
  expect(document.body.textContent).not.toMatch(/partial/i);
  expect(digests()).toHaveLength(0);
  expect(screen.getAllByText(/is retrying/).length).toBeGreaterThan(0);

  act(() => hub.emit(stepText(tid, 5, 'The whole reply.', { seq: 10 })));
  await tick();
  expect(screen.getByText('The whole reply.')).toBeInTheDocument();
  expect(document.body.textContent).not.toMatch(/partial/i);
});
