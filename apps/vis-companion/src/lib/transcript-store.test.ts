import { describe, expect, it } from 'vitest';
import fixture from '../../../../contract/fixtures/transcript-steps.json';
import {
  emptyTranscript,
  reduceTranscript,
  staleSteps,
  transcriptSteps,
  type TranscriptState,
} from './transcript-store';
import type { Step, StepBlock, StepRevision } from './wire.generated';
import type { EventOf, SseEvent } from './types';
import { sseEvent } from '../test-events';

type Case = {
  name: string;
  log: EventOf<'step.updated' | 'step.text' | 'block.updated'>[];
  states: Step[][];
  stored: Step[];
  restart?: number;
};
/** The positions of a turn that need a read. */
const stalePositions = (state: TranscriptState, turnId: string) =>
  staleSteps(state, turnId).map((step) => step.position);
const cases = fixture.cases as unknown as Case[];
const revisions = (steps: Step[]): StepRevision[] =>
  steps.map(({ id, position, revision, status }) => ({ id, position, revision, status }));

function client({ log, states, stored }: Case) {
  const turnId = log[0]!.turn_id;
  let state: TranscriptState = emptyTranscript;
  /** The gateway answers for the log up to `at`; -1 is before the first event. */
  const served = (at: number) => (at >= log.length - 1 ? stored : (states[at] ?? []));
  const api = {
    event: (at: number) => {
      state = reduceTranscript(state, { type: 'event', event: log[at]! });
    },
    attach: (at: number) => {
      const steps = served(at);
      state = reduceTranscript(state, {
        type: 'attach',
        turnId,
        steps: revisions(steps),
        openStep: steps.find((step) => step.status === 'running'),
      });
    },
    begin: (at: number) => {
      const positions = stalePositions(state, turnId);
      const since = state.seq;
      const steps = served(at);
      return () => {
        state = reduceTranscript(state, {
          type: 'read',
          turnId,
          since,
          revisions: revisions(steps),
          steps: steps.filter((step) => positions.includes(step.position)),
        });
      };
    },
    read: (at: number) => {
      if (stalePositions(state, turnId).length) api.begin(at)();
      expect(stalePositions(state, turnId)).toEqual([]);
    },
    steps: () => transcriptSteps(state, turnId),
  };
  return api;
}

describe.each(cases)('$name', (current) => {
  const { log, states, stored, restart } = current;
  const last = log.length - 1;

  it('follows every live event', () => {
    const held = client(current);
    log.forEach((_, at) => {
      if (at === restart) held.attach(at);
      held.event(at);
      held.read(at);
      expect(held.steps()).toEqual(states[at]);
    });
    expect(held.steps()).toEqual(stored);
  });

  it('reads what each lost event carried', () => {
    for (let lost = 1; lost < last; lost += 1) {
      const held = client(current);
      log.forEach((_, at) => {
        if (at === restart) held.attach(at);
        if (at !== lost) held.event(at);
      });
      held.read(last);
      expect(held.steps(), `lost ${lost}`).toEqual(stored);
    }
  });

  it('holds the stored steps after every gap and attach', () => {
    for (let seen = 0; seen <= last; seen += 1) {
      for (let back = Math.max(seen, restart ?? 0); back < last; back += 1) {
        const held = client(current);
        for (let at = 0; at <= seen; at += 1) {
          if (at === restart) held.attach(at);
          held.event(at);
        }
        held.attach(back);
        held.read(back);
        expect(held.steps(), `saw ${seen}, attached ${back}`).toEqual(states[back]);
        for (let at = back + 1; at <= last; at += 1) {
          held.event(at);
          held.read(at);
        }
        expect(held.steps(), `saw ${seen}, attached ${back}`).toEqual(stored);
      }
    }
  });

  it('keeps newer events when a slow read arrives late', () => {
    for (let from = 0; from < last; from += 1) {
      const held = client(current);
      held.attach(from);
      const late = held.begin(from);
      for (let at = from + 1; at <= last; at += 1) {
        if (at === restart) held.attach(at);
        held.event(at);
      }
      late();
      held.read(last);
      expect(held.steps(), `read from ${from}`).toEqual(stored);
    }
  });
});

it('shows no running state for a step whose end was missed', () => {
  const current = cases[0]!;
  const turnId = current.log[0]!.turn_id;
  const [open, next] = current.stored;
  let state = reduceTranscript(emptyTranscript, {
    type: 'attach',
    turnId,
    steps: revisions([{ ...open!, status: 'running', revision: 1 }]),
    openStep: { ...open!, status: 'running', revision: 1 },
  });
  state = reduceTranscript(state, {
    type: 'event',
    event: sseEvent('step.updated', {
      turn_id: turnId,
      step: { ...next!, status: 'running' },
      previous: revisions([open!])[0],
    }),
  });
  expect(transcriptSteps(state, turnId).map((step) => step.status)).toEqual(['done', 'running']);
  expect(stalePositions(state, turnId)).toEqual([1]);
});

describe('one step in the store', () => {
  const turnId = 't';
  const block = (index: number, status: StepBlock['status'], rest: Partial<StepBlock> = {}): StepBlock =>
    ({ id: `t:1:${index}`, index, status, ...rest });
  const step = (revision: number, rest: Partial<Step> = {}): Step =>
    ({ id: 't:1', position: 1, revision, status: 'running', blocks: [], ...rest });
  const send = (state: TranscriptState, type: string, rest: Record<string, unknown>) =>
    reduceTranscript(state, { type: 'event', event: { type, turn_id: turnId, ...rest } as SseEvent });
  const whole = (state: TranscriptState, held: Step) => send(state, 'step.updated', { step: held });
  const text = (state: TranscriptState, base_revision: number, offset: number, value: string, field = 'thinking') =>
    send(state, 'step.text', { step_id: 't:1', base_revision, revision: base_revision + 1, field, offset, text: value });
  const shown = (state: TranscriptState) => transcriptSteps(state, turnId)[0]!;
  const row = (id: string, state = 'running') => ({
    id, sequence: 1, operation: 'bash', presenter: 'shell', signal: 'external', state, summary: id,
    resources: [], evidence: [],
  });
  const activity = (rows: ReturnType<typeof row>[]) =>
    ({ state: 'running', counts: { running: rows.length, succeeded: 0, failed: 0, cancelled: 0 }, rows }) as unknown as
      NonNullable<StepBlock['activity']>;

  // Regression td-a972c8: the Companion kept streamed reasoning that the engine removed.
  it('takes the reasoning of the closed step, also when the engine removed it', () => {
    const streamed = text(whole(emptyTranscript, step(1)), 1, 0, 'I should inspect the parser');
    expect(shown(streamed).thinking).toBe('I should inspect the parser');
    expect(shown(whole(streamed, step(3, { status: 'done', thinking: '**Planning**' }))).thinking).toBe('**Planning**');
    expect(shown(whole(streamed, step(3, { status: 'done' })))).not.toHaveProperty('thinking');
  });

  it('puts live text at its offset, once, and lets it get shorter', () => {
    let state = text(whole(emptyTranscript, step(1)), 1, 0, 'Read ');
    state = text(state, 2, 5, 'the file.');
    expect(shown(state).thinking).toBe('Read the file.');
    expect(text(state, 2, 5, 'the file.')).toBe(state);
    expect(shown(text(state, 3, 0, 'x')).thinking).toBe('x');
    // Prose is another field of the same step.
    expect(shown(text(state, 3, 0, 'Done.', 'assistant_prose'))).toMatchObject({
      thinking: 'Read the file.', assistant_prose: 'Done.',
    });
  });

  it('asks for a read after a text gap and never paints the wrong text', () => {
    const state = text(whole(emptyTranscript, step(1, { thinking: 'Read ' })), 2, 14, ' Then edit.');
    expect(shown(state).thinking).toBe('Read ');
    expect(stalePositions(state, turnId)).toEqual([1]);
  });

  it('puts a delivered message on the step that took it, once', () => {
    const user_input = [{ queued_turn_id: 'q-1', request: 'Also check the tests' }];
    const state = whole(whole(emptyTranscript, step(1, { thinking: 'plan' })), step(2, { thinking: 'plan', user_input }));
    expect(shown(state)).toMatchObject({ thinking: 'plan', user_input });
    expect(whole(state, step(2, { thinking: 'plan', user_input }))).toBe(state);
  });

  it.each([
    { id: 'conversation', type: 'conversation', phase: 'progress', text: 'I am checking.' },
    { id: 'visual', type: 'visual', markdown: '```mermaid\ngraph TD; A-->B;\n```' },
    { id: 'silence', type: 'silence', reason: 'user_requested' },
  ])('keeps a typed $type record of a step apart from its reasoning', (record) => {
    const presentation_content = [record] as Step['presentation_content'];
    const state = whole(emptyTranscript, step(1, { presentation_content }));
    expect(shown(state).presentation_content).toEqual([record]);
    expect(shown(text(state, 1, 0, 'plan'))).toMatchObject({ presentation_content, thinking: 'plan' });
    expect(whole(state, step(1, { presentation_content }))).toBe(state);
  });

  it('never makes a block or a step for an event of a step that it does not hold', () => {
    const state = send(emptyTranscript, 'block.updated', {
      step_id: 't:1', base_revision: 3, revision: 4, block: block(0, 'running'),
    });
    expect(transcriptSteps(state, turnId)).toEqual([]);
    expect(stalePositions(state, turnId)).toEqual([1]);
  });

  it('never reopens a settled call, and takes a new running call beside it', () => {
    const settled = whole(emptyTranscript, step(4, { blocks: [block(0, 'done', { activity: activity([row('a', 'succeeded')]) })] }));
    const old = send(settled, 'block.updated', { step_id: 't:1', base_revision: 2, revision: 3,
      block: block(0, 'running', { activity: activity([row('a')]) }) });
    expect(old).toBe(settled);
    const next = send(settled, 'block.updated', { step_id: 't:1', base_revision: 4, revision: 5, block: block(1, 'running') });
    expect(shown(next).blocks.map((held) => held.status)).toEqual(['done', 'running']);
    expect(shown(next).blocks[0]).toBe(shown(settled).blocks[0]);
  });

  it('takes the run of a step from its live events', () => {
    const run = { head: 1, kind: 'steps' };
    const opened = whole(emptyTranscript, step(1));
    const called = send(opened, 'block.updated', { step_id: 't:1', base_revision: 1, revision: 2, block: block(0, 'running'), run });
    expect(shown(called).run).toEqual(run);
    // An event without a run says nothing about it.
    const settled = send(called, 'block.updated', { step_id: 't:1', base_revision: 2, revision: 3, block: block(0, 'done') });
    expect(shown(settled).run).toEqual(run);
    const other = { head: 2, kind: 'steps' };
    const spoken = send(settled, 'step.text', {
      step_id: 't:1', base_revision: 3, revision: 4, field: 'thinking', offset: 0, text: 'Hm.', run: other,
    });
    expect(shown(spoken).run).toEqual(other);
  });

  it('merges changed Activity rows, keeps the other row objects and reads a missing row', () => {
    const held = whole(emptyTranscript, step(1, { blocks: [block(0, 'running', { activity: activity([row('a'), row('b')]) })] }));
    const changed = (ids: string[]) => send(held, 'block.updated', { step_id: 't:1', base_revision: 1, revision: 2, row_ids: ids,
      block: block(0, 'running', { activity: activity([row('b', 'succeeded')]) }) });
    const merged = shown(changed(['a', 'b'])).blocks[0]!.activity!;
    expect(merged.rows.map((one) => [one.id, one.state])).toEqual([['a', 'running'], ['b', 'succeeded']]);
    expect(merged.rows[0]).toBe(shown(held).blocks[0]!.activity!.rows[0]);
    expect(stalePositions(changed(['a', 'lost', 'b']), turnId)).toEqual([1]);
    expect(shown(changed(['a', 'lost', 'b'])).blocks).toBe(shown(held).blocks);
  });

  it('drops a step that attach does not list, and reads one whose revision went back', () => {
    const second = { ...step(9), id: 't:2', position: 2 };
    let state = whole(whole(emptyTranscript, step(8)), second);
    state = reduceTranscript(state, { type: 'attach', turnId, steps: revisions([step(5, { status: 'interrupted' })]) });
    expect(transcriptSteps(state, turnId).map((held) => [held.id, held.status])).toEqual([['t:1', 'interrupted']]);
    expect(stalePositions(state, turnId)).toEqual([1]);
    const stored = step(5, { status: 'interrupted' });
    state = reduceTranscript(state, { type: 'read', turnId, since: state.seq, revisions: revisions([stored]), steps: [stored] });
    expect(transcriptSteps(state, turnId)).toEqual([stored]);
    expect(stalePositions(state, turnId)).toEqual([]);
  });

  it('keeps the object of each step that did not change', () => {
    const [first, second, third] = [1, 2, 3].map((position) =>
      ({ ...step(1, { status: 'done' }), id: `t:${position}`, position }));
    let state = whole(whole(emptyTranscript, first!), second!);
    // Step 2 has news that is not read yet; its painted copy must not change with each event.
    state = reduceTranscript(state, { type: 'attach', turnId, steps: revisions([first!, { ...second!, status: 'failed' }]) });
    const before = transcriptSteps(state, turnId);
    state = whole(state, { ...third!, status: 'running' });
    state = reduceTranscript(state, { type: 'read', turnId, since: state.seq, revisions: [], steps: [structuredClone(first!)] });
    const after = transcriptSteps(state, turnId);
    expect(after[0]).toBe(before[0]);
    expect(after[1]).toBe(before[1]);
  });

  it('keeps the open step object when attach sends the same one', () => {
    const state = whole(emptyTranscript, step(2, { thinking: 'plan' }));
    const again = reduceTranscript(state, { type: 'attach', turnId, steps: revisions([step(2)]), openStep: step(2, { thinking: 'plan' }) });
    expect(shown(again)).toBe(shown(state));
  });

  it('holds the open work of a turn still while the gateway does not run it', () => {
    const open = step(1, { blocks: [{ id: 'b', index: 0, status: 'running', started_at: 1_000 }] });
    const at = (state: TranscriptState, id: string | null) =>
      reduceTranscript(state, { type: 'attach', turnId: id, steps: id === turnId ? revisions([open]) : [] }, 6_500);
    const still = { status: 'unknown', blocks: [{ status: 'unknown', duration_ms: 5_000 }] };
    const live = whole(emptyTranscript, open);
    for (const running of [null, 'other']) {
      const stopped = at(live, running);
      expect(shown(stopped)).toMatchObject(still);
      // A later attach does not move the time, and a read that still says running changes nothing.
      const read = reduceTranscript(at(stopped, null), { type: 'read', turnId, since: stopped.seq, revisions: revisions([open]), steps: [open] }, 9_000);
      expect(shown(read)).toMatchObject(still);
      expect(shown(at(read, turnId))).toEqual(open);
      expect(shown(whole(read, { ...open, revision: 9 }))?.status).toBe('running');
    }
    // An end whose event had no steps, or did not fit the stream.
    for (const event of [sseEvent('turn.completed'), sseEvent('event.elided', { event_type: 'turn.failed' })]) {
      const ended = reduceTranscript(live, { type: 'event', event: { ...event, turn_id: turnId } as SseEvent }, 6_500);
      expect(shown(ended)).toMatchObject(still);
    }
    // A row that arrives after the attach.
    const late = reduceTranscript(at(emptyTranscript, null), { type: 'read', turnId, since: 0, revisions: revisions([open]), steps: [open] });
    expect(shown(late)?.blocks[0]).toEqual({ ...open.blocks[0], status: 'unknown' });
  });
});
