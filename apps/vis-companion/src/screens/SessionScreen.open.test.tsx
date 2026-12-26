// @vitest-environment jsdom
// Regression, user report (paraphrased: I click a session, the click is taken, but sometimes the
// session does not load): its turns waited for the live stream, and then the page of a new session
// stood there without a word.
import { act, fireEvent, screen } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';

import { attached } from '../lib/session-attached-fixture';
import { writeParked } from '../lib/parked';
import type { SseEvent } from '../lib/types';
import { sessionAgent } from '../test-wire';
import { renderSessionScreen, sessionFixture, turnRow, turnStep } from './session-screen-harness';

const LOADING_MS = 13_000;
const session = sessionFixture({ turn_count: 1 });
const turns = [turnRow({ turn_id: 't1', request: 'first question',
  steps: [turnStep('t1', 1, { status: 'done', assistant_prose: 'first answer' })] })];
const opened = { session, transcript: turns, attach: { epoch: 'epoch-1', cursor: 4 }, liveViews: [], inputViews: [],
  model: { model: null, default: null } };

/** A session whose live stream never answers. */
const silent = (openSession: (...args: never[]) => Promise<unknown>, more: object = {}) => renderSessionScreen({
  session, client: { cachedTranscript: () => null, openSession, ...more }, subscriptions: { subscribeOpenSession: () => () => {} },
});

describe('a session that opens without its live stream', () => {
  it('shows its turns', async () => {
    silent(async () => opened);
    expect(await screen.findByText('first question')).toBeInTheDocument();
  });

  it('says why it does not load, and shows the turns when a later try brings them', async () => {
    let fail!: (cause: Error, tries: number) => void;
    let answer!: (value: typeof opened) => void;
    silent((_sid: string, _signal: AbortSignal, onFailure: typeof fail) => {
      fail = onFailure;
      return new Promise((resolve) => { answer = resolve; });
    });
    act(() => fail(new Error('gateway did not answer'), 0));
    expect(screen.queryByText('gateway did not answer')).not.toBeInTheDocument();
    act(() => fail(new Error('gateway did not answer'), 2));
    expect(screen.getByText('gateway did not answer')).toBeInTheDocument();
    await act(async () => answer(opened));
    expect(await screen.findByText('first question')).toBeInTheDocument();
    expect(screen.queryByText('gateway did not answer')).not.toBeInTheDocument();
  });

  it('never looks like a new session', async () => {
    vi.useFakeTimers();
    try {
      silent(() => new Promise(() => {}));
      await act(() => vi.advanceTimersByTimeAsync(LOADING_MS));
      expect(screen.queryByText(/What's next/)).not.toBeInTheDocument();
      expect(screen.getByRole('status', { name: 'Loading recent turns' })).toBeInTheDocument();
    } finally {
      vi.useRealTimers();
    }
  });

  // A press on the row or a poll of the list can read the turns while the read of the click is lost.
  it('never looks like a new session when another read brought its turns', async () => {
    vi.useFakeTimers();
    try {
      let held: typeof turns | null = null;
      silent(() => new Promise(() => {}), { cachedTranscript: () => held, holdsTranscript: () => !!held });
      held = turns;
      await act(() => vi.advanceTimersByTimeAsync(LOADING_MS));
      expect(screen.queryByText(/What's next/)).not.toBeInTheDocument();
      expect(screen.getByRole('status', { name: 'Loading recent turns' })).toBeInTheDocument();
    } finally {
      vi.useRealTimers();
    }
  });

  it('keeps the loading label of a subagent too', async () => {
    vi.useFakeTimers();
    try {
      const child = sessionFixture({ turn_count: 1, agent: sessionAgent({ role: 'subagent', parent_id: 'lead', leader_id: 'lead' }) });
      renderSessionScreen({ session: child, client: { cachedTranscript: () => null },
        subscriptions: { subscribeOpenSession: () => () => {} } });
      await act(() => vi.advanceTimersByTimeAsync(LOADING_MS));
      expect(screen.getByRole('status', { name: 'Loading recent turns' })).toBeInTheDocument();
    } finally {
      vi.useRealTimers();
    }
  });

  // An empty list from the time before its first turn, and a fork, which the app opens as just made.
  it.each([
    ['its cached list is empty', () => silent(async () => opened, { cachedTranscript: () => [] })],
    ['it is a fork', () => renderSessionScreen({ session, fresh: true, client: { cachedTranscript: () => null, openSession: async () => opened },
      subscriptions: { subscribeOpenSession: () => () => {} } })],
  ])('reads a session that has turns when %s', async (_name, open) => {
    open();
    expect(screen.queryByText(/Describe a change/)).not.toBeInTheDocument();
    expect(await screen.findByText('first question')).toBeInTheDocument();
  });

  it('shows the reason over a place that it was about to restore', async () => {
    const base = 'https://place.example.com';
    writeParked(JSON.stringify(['transcript', base, 's1']), { id: 't1', index: 0, offset: 0 });
    let refuse!: (cause: Error) => void;
    silent(() => new Promise((_, reject) => { refuse = reject; }), { base });
    expect(screen.getByRole('status', { name: 'Loading recent turns' })).toBeInTheDocument();
    await act(async () => refuse(new Error('Session not found')));
    expect(screen.getByText('Session not found')).toBeInTheDocument();
    expect(screen.queryByRole('status', { name: 'Loading recent turns' })).not.toBeInTheDocument();
  });

  // The stored turns showed for a moment, and then the sheet came back for the live turn.
  it('gives a live turn a second to come before it shows the stored turns', async () => {
    vi.useFakeTimers();
    try {
      silent(async () => ({ ...opened, session: { ...session, current_turn_id: 't2' } }));
      await act(() => vi.advanceTimersByTimeAsync(900));
      expect(screen.queryByText('first question')).not.toBeInTheDocument();
      await act(() => vi.advanceTimersByTimeAsync(200));
      expect(screen.getByText('first question')).toBeInTheDocument();
    } finally {
      vi.useRealTimers();
    }
  });

  it('shows the stored turns of a live session when the read of its attach is lost', async () => {
    let deliver!: (event: SseEvent) => void;
    let answer!: (value: object) => void;
    renderSessionScreen({
      session,
      client: { cachedTranscript: () => null, openSession: () => new Promise((resolve) => { answer = resolve; }),
        sessionOpen: () => new Promise(() => {}) },
      subscriptions: { subscribeOpenSession: (_sid: string, listener: typeof deliver) => { deliver = listener; return () => {}; } },
    });
    await act(async () => deliver(attached('s1', { seq: 9 })));
    await act(async () => answer({ ...opened, session: { ...session, current_turn_id: 't2' } }));
    expect(screen.getByText('first question')).toBeInTheDocument();
  });

  // The answer to the click came back over older turns and over an unarchive.
  it('keeps what the reader did when a late attach takes the same answer', async () => {
    let deliver!: (event: SseEvent) => void;
    let held: typeof turns | null = null;
    const archived = { ...opened, session: { ...session, archived_at: 20 } };
    renderSessionScreen({
      session: archived.session,
      client: {
        cachedTranscript: () => held, openSession: async () => archived, sessionOpen: async () => archived,
        setSessionArchived: async () => ({ ...session, archived_at: null }),
      },
      subscriptions: { subscribeOpenSession: (_sid: string, listener: typeof deliver) => { deliver = listener; return () => {}; } },
    });
    expect(await screen.findByText('first question')).toBeInTheDocument();
    held = [turnRow({ turn_id: 't0', request: 'older question', steps: [turnStep('t0', 1, { status: 'done' })] }), ...turns];
    await act(async () => { fireEvent.click(screen.getByRole('button', { name: 'Unarchive' })); });
    await act(async () => deliver(attached('s1', { seq: 4 })));
    expect(screen.getByText('older question')).toBeInTheDocument();
    expect(screen.queryByRole('button', { name: 'Unarchive' })).not.toBeInTheDocument();
  });

  it('reads nothing early when the turns are in the cache', () => {
    const openSession = vi.fn(async () => opened);
    silent(openSession, { cachedTranscript: () => turns });
    expect(screen.getByText('first question')).toBeInTheDocument();
    expect(openSession).not.toHaveBeenCalled();
  });
});
