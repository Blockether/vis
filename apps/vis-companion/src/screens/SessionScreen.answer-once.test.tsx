// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { act, screen, waitFor } from '@testing-library/react';

import {
  renderSessionScreen, sessionFixture, stepText, stepUpdated, subscriptionHub, turnEnded, turnRow, turnStep,
} from './session-screen-harness';
import type { SseEvent, HeldTurn } from '../lib/types';
import { skipWaits } from '../test-clock';

const linger = (ms: number) => new Promise((done) => setTimeout(done, ms));

/** How many times the reader can see `text` on the screen right now. */
function painted(text: string): number {
  return (document.body.textContent ?? '').split(text).length - 1;
}

// Regression, issue #145: the streamed prose, terminal frame and stored row
// can carry the same answer. The transcript must show it once.
describe('an answer that arrives more than once', () => {
  const ANSWER = 'The final answer, in prose, with no code form.';
  const first = turnStep('gw-1', 1, { status: 'done', thinking: 'weighing it up' });
  const last = turnStep('gw-1', 2, { status: 'done', revision: 3, assistant_prose: ANSWER });
  const bubble = {
    id: 'gw-1',
    request: 'explain the failure',
    startedAt: Date.now(),
    status: 'running' as const,
  };
  // The row the engine persists for that same turn, carrying the answer again.
  const settledRow = turnRow({
    turn_id: 'gw-1',
    request: 'explain the failure',
    created_at: Date.now(),
    content: [{ id: 'b1', type: 'prose', markdown: ANSWER }],
    steps: [first, last],
  });

  function mount() {
    const events = subscriptionHub();
    let persisted: (typeof settledRow)[] = [];
    renderSessionScreen({
      session: sessionFixture({
        live: true,
        status: 'running',
        current_turn_id: 'gw-1',
        running_request: 'explain the failure',
      }),
      attachSteps: [first],
      client: {
        cachedRunningTurn: () => ({ turn: bubble, seq: 5 }),
        cachedTranscript: () => [],
        transcript: () => Promise.resolve(persisted),
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });
    return {
      emit: (event: SseEvent) => {
        act(() => events.emit(event));
      },
      /** The last step streams the answer as its prose, then closes. */
      stream: () => {
        act(() => {
          events.emit(stepUpdated('gw-1', turnStep('gw-1', 2), { seq: 10 }));
          events.emit(stepText('gw-1', 1, ANSWER, { position: 2, seq: 11 }));
        });
      },
      land: () => {
        persisted = [settledRow];
      },
    };
  }

  it('paints it once while it streams, at the terminal frame and as the stored row', async () => {
    skipWaits();
    const { emit, stream, land } = mount();
    expect(await screen.findByText('explain the failure')).toBeInTheDocument();
    stream();
    expect(await screen.findByText(ANSWER)).toBeInTheDocument();
    expect(painted(ANSWER)).toBe(1);
    land();
    // The terminal frame ships the SAME Markdown under a fresh block id.
    emit(stepUpdated('gw-1', last, { seq: 12 }));
    emit(turnEnded('gw-1', [first, last], {
      seq: 13, content: [{ id: 'block_b879da55', type: 'prose', markdown: ANSWER }],
    }));
    expect(painted(ANSWER)).toBe(1);

    // Long enough for the settle poll to have read the transcript and swapped the
    // running-turn bubble for the persisted row.
    await linger(600);
    expect(painted(ANSWER)).toBe(1);
  });
});

// Regression, issue #145 in its other carrier: the model narrates its answer and
// then passes the SAME text to `done(...)`, so the persisted row holds it twice —
// once as the step's `assistant_prose` (`prose-beyond-code` only strips prose
// that restates the CODE) and once as the turn's answer block. The trace and the
// answer band would then paint one answer twice, at two different widths.
describe('an answer its own trace repeats', () => {
  const ANSWER = 'The change is in state.rs and the suite is green.';
  const narratedRow = turnRow({
    turn_id: 'engine-row-2',
    request: 'summarize the fix',
    created_at: Date.now(),
    content: [{ id: 'b2', type: 'prose', markdown: ANSWER }],
    steps: [turnStep('engine-row-2', 1, {
      status: 'done', thinking: 'weighing it up', assistant_prose: ANSWER, blocks: [{ code: 'done("...")' }],
    })],
  });

  it('paints it once', async () => {
    renderSessionScreen({
      client: {
        cachedTranscript: () => [narratedRow],
        transcript: () => Promise.resolve([narratedRow]),
      },
    });
    expect(await screen.findByText('summarize the fix')).toBeInTheDocument();
    await linger(50);
    expect(painted(ANSWER)).toBe(1);
  });
});

// Regression, issue #145: a stored row with no content blocks has the answer only as the
// prose of its last step.
describe('the answer of a stored row and the prose of its steps', () => {
  const ANSWER = 'The suite is green and the pin is unchanged.';

  function mountRow(row: HeldTurn) {
    renderSessionScreen({
      client: {
        cachedTranscript: () => [row],
        transcript: () => Promise.resolve([row]),
      },
    });
  }

  const stored = (tid: string, prose: string, content: HeldTurn['content']) => turnRow({
    turn_id: tid,
    request: 'did anything else move',
    created_at: Date.now(),
    content,
    steps: [turnStep(tid, 1, { status: 'done', thinking: 'weighing it up', assistant_prose: prose })],
  });

  it('paints it once when the row has no content', async () => {
    mountRow(stored('engine-row-3', ANSWER, []));
    expect(await screen.findByText('did anything else move')).toBeInTheDocument();
    await linger(50);
    expect(painted(ANSWER)).toBe(1);
  });

  it('keeps commentary that only resembles the answer', async () => {
    const commentary = 'The suite is green, and the pin is unchanged.';
    mountRow(stored('engine-row-4', commentary, [{ id: 'b4', type: 'prose', markdown: ANSWER }]));
    expect(await screen.findByText('did anything else move')).toBeInTheDocument();
    await linger(50);
    expect(painted(commentary)).toBe(1);
    expect(painted(ANSWER)).toBe(1);
  });
});

// Regression: hands-free records must survive replay and terminal reconciliation once.
describe('typed hands-free answer delivery', () => {
  it('keeps conversation and visual records through replay, completion and persistence', async () => {
    const events = subscriptionHub();
    const content = [
      { id: 'presentation-c', type: 'conversation' as const, phase: 'answer' as const, text: 'The typed result is ready.' },
      { id: 'presentation-v', type: 'visual' as const, markdown: '**Visual verification**' },
    ];
    const step = turnStep('typed-turn', 1, { status: 'done', revision: 2, presentation_content: content });
    const row = turnRow({ turn_id: 'typed-turn', request: 'show a typed result', content, steps: [step] });
    let persisted: HeldTurn[] = [];
    let persistedRead = false;
    renderSessionScreen({
      session: sessionFixture({ live: true, status: 'running', current_turn_id: 'typed-turn', running_request: row.request! }),
      client: {
        cachedRunningTurn: () => ({ turn: {
          id: row.turn_id, request: row.request,
          startedAt: Date.now(), status: 'running' as const,
        }, seq: 5 }),
        cachedTranscript: () => [],
        transcript: () => {
          persistedRead ||= persisted.length > 0;
          return Promise.resolve(persisted);
        },
      },
      subscriptions: { subscribeSession: events.subscribeSession },
    });
    await screen.findByText(row.request!);
    let seq = 6;
    const emit = (frame: SseEvent) => act(() => events.emit({ ...frame, seq: seq++ }));
    emit(stepUpdated(row.turn_id, turnStep(row.turn_id, 1, { presentation_content: content })));
    expect(await screen.findByText(content[0].text!)).toBeInTheDocument();
    expect(await screen.findByText('Visual verification')).toBeInTheDocument();
    emit(stepUpdated(row.turn_id, turnStep(row.turn_id, 1, { presentation_content: content })));
    emit(stepUpdated(row.turn_id, step));
    await linger(200);
    expect(painted(content[0].text!)).toBe(1);
    expect(painted('Visual verification')).toBe(1);
    emit(turnEnded(row.turn_id, [step], { content }));
    await linger(50);
    expect(painted(content[0].text!)).toBe(1);
    persisted = [row];
    emit({ type: 'transcript.updated', turn_id: row.turn_id });
    await waitFor(() => expect(persistedRead).toBe(true));
    expect(painted(content[0].text!)).toBe(1);
    expect(painted('Visual verification')).toBe(1);
    expect(document.body.textContent).not.toContain('presentation-c');
  });
});
