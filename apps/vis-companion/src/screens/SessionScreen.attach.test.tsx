// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { Profiler } from 'react';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import { attached } from '../lib/attach-test-fixture';
import type { AttachTranscript, TurnSteps } from '../lib/wire.generated';
import fixture from '../../../../contract/fixtures/attach-stream.json';
import { SessionScreen } from './SessionScreen';
import { stepRevisions } from '../dev/story-steps';
import {
  attachedTurn, renderSessionScreen, stepUpdated, subscriptionHub, turnRow, turnStep,
} from './session-screen-harness';

let hub: SessionSubscriptionHub | undefined;
afterEach(() => { cleanup(); hub?.dispose(); vi.unstubAllGlobals(); });

// Regression, session 78b0c0b5-f5ba-453f-97ee-af0a85f72d25: show the open step first.
it('paints the open step 3 on the first attach commit while the other reads wait', async () => {
  const cold = fixture.attaches.find((entry) => entry.name === 'cold running')!.attached;
  const tid = cold.turn!.turn_id;
  const steps = [1, 2, 3].map((position) => turnStep(tid, position, {
    status: position === 3 ? 'running' : 'done', assistant_prose: `Prose of step ${position}`,
    blocks: [{ status: position === 3 ? 'running' : 'done', code: 'work()' }],
  }));
  const snapshot = { ...cold, turn: { ...cold.turn, ...attachedTurn(tid, steps, cold.turn!.start as AttachTranscript['start'], {
    progress: { turn_id: tid, progress: 'running-block', iteration: 3 },
  }) } };
  const sid = snapshot.session_id;
  const streamId = 'test-stream';
  let body!: ReadableStreamDefaultController<Uint8Array>;
  const sent = (event: object) => body.enqueue(new TextEncoder().encode(`data: ${JSON.stringify(event)}\n\n`));
  const abort = vi.fn();
  const controls: unknown[] = [];
  const getStreams: URL[] = [];
  const pending = new Promise<Response>(() => {});
  const fetch = vi.fn((input: string, init?: RequestInit): Promise<Response> => {
    const url = new URL(input);
    if (url.pathname === '/v1/attach' && (!init?.method || init.method === 'GET')) {
      getStreams.push(url);
      init?.signal?.addEventListener('abort', abort);
      const stream = new ReadableStream<Uint8Array>({ start(controller) { body = controller; } });
      return Promise.resolve({ ok: true, status: 200, body: stream } as unknown as Response);
    }
    if (init?.method === 'POST' && url.pathname === `/v1/attach/${streamId}`) {
      const control = JSON.parse(String(init.body));
      controls.push(control);
      return Promise.resolve(Response.json({ attached: control.attach, detached: [], missing: [] }));
    }
    return pending;
  });
  vi.stubGlobal('fetch', fetch);
  const client = new GatewayClient({ url: 'https://paint-on-attach.example.com' });
  const subscriptions = hub = new SessionSubscriptionHub(client);
  const target = document.createElement('div');
  document.body.appendChild(target);
  let record = false;
  const commits: string[] = [];
  render(<Profiler id="session" onRender={() => { if (record) commits.push(target.textContent ?? ''); }}>
    <SessionScreen client={client} subscriptions={subscriptions} sid={sid} onBack={() => {}} onOpenSession={() => {}} />
  </Profiler>, { container: target });
  await act(async () => sent({ type: 'stream.ready', stream_id: streamId, epoch: snapshot.epoch, max_sessions: 32 }));
  await waitFor(() => expect(controls).toEqual([{ attach: [{ session_id: sid, attach_id: 1 }], detach: [] }]));

  await act(async () => {
    record = true;
    sent({ ...snapshot, attach_id: 1, server_time_ms: Date.now() });
  });
  expect(commits[0]).toMatch(/is running .*code \(iter 3\)/i);
  expect(commits[0]).toContain('Prose of step 3');
  expect(commits[0]).not.toMatch(/Vis sent your message/);
  expect(getStreams.map((url) => url.search)).toEqual(['?fleet=true&app_patches=elided&app_opens=summary']);
  expect(controls).toHaveLength(1);
  const removedRoute = ['/events', 'since'].join('-');
  expect(fetch.mock.calls.some(([url]) => url.includes(removedRoute))).toBe(false);
  expect(abort).not.toHaveBeenCalled();
});


// The gateway cuts a long start at attach. The turn itself has the whole request.
it('paints a cut start, reads the full request once and keeps it', async () => {
  const sample = fixture.compactions.find((entry) => entry.name === 'long request keeps a bounded start')!;
  const state = sample.state as AttachTranscript;
  const start = sample.log[0];
  if (!('request' in start) || typeof start.request !== 'string') throw new Error('Expected the original request');
  const request = start.request;
  expect(state.start.request).not.toBe(request);
  let deliver!: () => void;
  const turnStatus = vi.fn(() => new Promise((resolve) => {
    deliver = () => resolve({ status: 'running', request });
  }));
  const subscriptions = subscriptionHub();
  renderSessionScreen({ client: { turnStatus }, subscriptions: { ...subscriptions,
    subscribeConnection: (set: (connected: boolean) => void) => { set(true); return () => {}; },
  } });
  const turn = { ...state, is_start_truncated: true as const, progress: { turn_id: state.turn_id, iteration: 3, progress: 'running-block' } };
  await act(async () => subscriptions.emit(attached('s1', { turn })));
  expect(screen.getAllByText(/Vis is running code \(iter 3\)/).length).toBeGreaterThan(0);
  expect(screen.queryByText(/Vis sent your message/)).toBeNull();
  expect(screen.getByText(state.start.request!)).toBeVisible();
  expect(screen.queryByText(request)).toBeNull();
  await act(async () => deliver());
  expect(screen.getByText(request)).toBeVisible();
  // A resume sends the cut start again. It must not cut the request that is on screen.
  await act(async () => subscriptions.emit(attached('s1', { reset: false, turn })));
  expect(screen.getByText(request)).toBeVisible();
  expect(screen.getAllByText(/Vis is running code \(iter 3\)/).length).toBeGreaterThan(0);
  expect(turnStatus).toHaveBeenCalledOnce();
});

it('paints image chips from the attached start before the attachment read finishes', async () => {
  const subscriptions = subscriptionHub();
  const image = { filename: 'shot.png', media_type: 'image/png', reference: '[IMAGE #2]' };
  let finish!: () => void;
  const fetchTurnAttachments = vi.fn(() => new Promise((resolve) => {
    finish = () => resolve([{ ...image, base64: 'iVBORw0KGgo=' }]);
  }));
  const view = renderSessionScreen({ subscriptions, client: { fetchTurnAttachments } });
  act(() => subscriptions.emit(attached('s1', { turn: attachedTurn('picture', [], {
    request: 'Literal [IMAGE #1] then [IMAGE #2]', attachments: [image],
  }) })));
  expect(fetchTurnAttachments).toHaveBeenCalled();
  const message = () => view.container.querySelector('[data-transcript-message]')?.textContent;
  expect(message()).toContain('Literal [IMAGE #1] then Image #2');
  await act(async () => finish());
  expect(screen.getByRole('button', { name: /Image #2/ })).toBeVisible();
});

it('reads every attachment that a cut start leaves out', async () => {
  const tid = 'bounded-files';
  const path = `/v1/sessions/s1/turns/${tid}`;
  const first = { id: 'notes', filename: 'notes.txt', media_type: 'text/plain' };
  const second = { id: 'summary', filename: 'summary.txt', media_type: 'text/plain' };
  const image = { filename: 'diagram.png', media_type: 'image/png' };
  const clip = { id: 'clip', filename: 'clip.mp4', media_type: 'video/mp4' };
  const base64 = 'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+aB9sAAAAASUVORK5CYII=';
  const fetch = vi.fn(async (input: string) => {
    const url = new URL(input);
    if (url.pathname !== `${path}/attachments`) throw new Error(`Unexpected read: ${input}`);
    return Response.json({ attachments: [first, { ...image, base64 }, second,
      url.search ? clip : { ...clip, base64: 'AAAA' }] });
  });
  vi.stubGlobal('fetch', fetch);
  const client = new GatewayClient({ url: 'https://bounded-files.example.com' });
  const subscriptions = subscriptionHub();
  renderSessionScreen({ subscriptions, client: {
    turnStatus: async () => ({ status: 'running', request: 'Full visible request' }),
    fetchTurnAttachments: client.fetchTurnAttachments.bind(client),
  } });
  act(() => subscriptions.emit(attached('s1', { turn: attachedTurn(tid, [], {
    request: 'Short request', attachments: [first, image],
  }, { is_start_truncated: true }) })));
  expect(await screen.findByText('Full visible request')).toBeVisible();
  expect(await screen.findByText(second.filename)).toBeVisible();
  expect(screen.getByText(first.filename)).toBeVisible();
  // A picture the person sent is a chip in the line; it opens the picture in a panel.
  fireEvent.click(screen.getByRole('button', { name: 'Image #1' }));
  expect(await screen.findByRole('img', { name: image.filename })).toHaveAttribute('src', `data:image/png;base64,${base64}`);
  expect(screen.getByText(clip.filename)).toBeVisible();
});

it.each(['cuts the entries', 'cuts all optional keys'])('reads the Council batch when the start %s', async (cut) => {
  const tid = 'bounded-council';
  const entries = [
    { entry_id: 1, thread_id: 13, content: 'First full Council message', note: 'First note' },
    { entry_id: 2, thread_id: 13, content: 'Second full Council message', note: 'Second note' },
  ];
  const batch = { ...entries[0], note: 'Council batch note', entries };
  const subscriptions = subscriptionHub();
  let deliver!: () => void;
  const turnStatus = () => new Promise((resolve) => {
    deliver = () => resolve({ status: 'running', request: 'Full request', request_kind: 'council', council: batch });
  });
  renderSessionScreen({ subscriptions, client: { turnStatus } });
  const fallback = fixture.compactions.find((entry) => entry.name === 'seed fallback keeps the full identity and times')!.state as AttachTranscript;
  const seed = { ...fallback.start, turn_id: tid };
  const start = cut === 'cuts the entries' ? { ...seed, request: 'Short request', request_kind: 'council' as const,
    council: { ...entries[0], note: 'Cut batch note', content: 'Cut message' } as never } : seed;
  act(() => subscriptions.emit(attached('s1', { turn: attachedTurn(tid, [], start, { is_start_truncated: true }) })));
  if (cut === 'cuts the entries') expect(screen.getAllByRole('button', { name: /Council/ }).length).toBeGreaterThan(0);
  await act(async () => deliver());
  fireEvent.click(await screen.findByRole('button', { name: /Council/ }));
  await waitFor(() => expect(screen.queryByText('Cut message')).toBeNull());
  for (const entry of entries) {
    expect(await screen.findByText(entry.content)).toBeVisible();
  }
});

describe('the earlier steps of an attached turn', () => {
  const tid = 'long-turn';
  const first = turnStep(tid, 1, { status: 'done', assistant_prose: 'Earlier progress' });
  const second = turnStep(tid, 2, { assistant_prose: 'Current progress' });
  const answer: TurnSteps = { turn_id: tid, revisions: stepRevisions([first, second]), steps: [first] };

  it('keeps a slow read alive as the attached turn advances', async () => {
    const subscriptions = subscriptionHub();
    let finish!: () => void;
    const readTurnSteps = vi.fn((_sid: string, _tid: string, _positions: number[]) =>
      new Promise<TurnSteps>((resolve) => { finish = () => resolve(answer); }));
    renderSessionScreen({ subscriptions, client: { readTurnSteps } });
    await act(async () => subscriptions.emit(attached('s1', { seq: 4, turn: attachedTurn(tid, [first, second]) })));
    expect(readTurnSteps.mock.calls.map(([, turn, positions]) => [turn, positions])).toEqual([[tid, [1]]]);
    await act(async () => {
      subscriptions.emit(stepUpdated(tid, { ...second, revision: 2, status: 'done' }, { seq: 5 }));
      subscriptions.emit(stepUpdated(tid, turnStep(tid, 3, { assistant_prose: 'Next progress' }), { seq: 6 }));
    });
    expect(readTurnSteps).toHaveBeenCalledTimes(1);
    await act(async () => finish());
    expect(await screen.findByText('Earlier progress')).toBeVisible();
    expect(await screen.findByText('Next progress')).toBeVisible();
    expect(readTurnSteps).toHaveBeenCalledTimes(1);
  });

  it('retries a failed read without another event', async () => {
    vi.useFakeTimers();
    try {
      const subscriptions = subscriptionHub();
      const readTurnSteps = vi.fn(async () => answer).mockRejectedValueOnce(new Error('Offline'));
      renderSessionScreen({ subscriptions, client: { readTurnSteps } });
      await act(async () => subscriptions.emit(attached('s1', { seq: 4, turn: attachedTurn(tid, [first, second]) })));
      expect(readTurnSteps).toHaveBeenCalledTimes(1);
      await act(async () => vi.advanceTimersByTimeAsync(1_000));
      expect(screen.getByText('Earlier progress')).toBeVisible();
      expect(readTurnSteps).toHaveBeenCalledTimes(2);
    } finally {
      cleanup();
      vi.useRealTimers();
    }
  });

  it('reads an open step that the attach leaves out', async () => {
    const subscriptions = subscriptionHub();
    const large = turnStep(tid, 1, { revision: 7, assistant_prose: 'The full large step' });
    const readTurnSteps = vi.fn(async (_sid: string, _tid: string, _positions: number[]) => ({ turn_id: tid, revisions: stepRevisions([large]), steps: [large] }));
    renderSessionScreen({ subscriptions, client: { readTurnSteps } });
    await act(async () => subscriptions.emit(attached('s1', { seq: 4,
      turn: attachedTurn(tid, [large], {}, { open_step: undefined }) })));
    expect(await screen.findByText('The full large step')).toBeVisible();
    expect(readTurnSteps.mock.calls.map(([, turn, positions]) => [turn, positions])).toEqual([[tid, [1]]]);
  });

  it('reads a step whose event was elided', async () => {
    const subscriptions = subscriptionHub();
    const large = turnStep(tid, 1, { revision: 7, assistant_prose: 'The full large step' });
    const readTurnSteps = vi.fn(async (_sid: string, _tid: string, _positions: number[]) => ({ turn_id: tid, revisions: stepRevisions([large]), steps: [large] }));
    renderSessionScreen({ subscriptions, client: { readTurnSteps } });
    await act(async () => subscriptions.emit(attached('s1', { seq: 4, turn: attachedTurn(tid, [turnStep(tid, 1)]) })));
    expect(readTurnSteps).not.toHaveBeenCalled();
    await act(async () => subscriptions.emit({ type: 'event.elided', session_id: 's1', turn_id: tid, step_id: `${tid}:1`,
      event_type: 'step.updated', reason: 'frame_size', seq: 5 }));
    expect(await screen.findByText('The full large step')).toBeVisible();
    expect(readTurnSteps).toHaveBeenCalledOnce();
  });
});

it('reveals a split digest with its head, without delaying the live step', async () => {
  const subscriptions = subscriptionHub();
  const tid = 'split-digest';
  const steps = Array.from({ length: 40 }, (_, i) => turnStep(tid, i + 1, {
    status: 'done', run: { head: 1, kind: 'steps' },
    assistant_prose: i === 0 ? 'Full note' : undefined, blocks: [{ op: 'bash', stdout: 'ok' }],
  }));
  const live = turnStep(tid, 41, { assistant_prose: 'Current note' });
  let finish!: () => void;
  const readTurnSteps = vi.fn((_sid: string, _tid: string, positions: number[]) => new Promise((resolve) => {
    finish = () => resolve({ turn_id: tid, revisions: stepRevisions([...steps, live]),
      steps: steps.filter((step) => positions.includes(step.position)) });
  }));
  const { container } = renderSessionScreen({ subscriptions, client: {
    readTurnSteps,
    transcript: async () => [turnRow({ turn_id: tid, status: 'running', steps: steps.slice(-8), revisions: stepRevisions(steps) })],
  } });
  await act(async () => subscriptions.emit(attached('s1', { turn: attachedTurn(tid, [...steps, live]) })));
  expect(screen.getByText('Current note')).toBeVisible();
  expect(container.querySelector('[data-step-digest]')).toBeNull();
  await act(async () => finish());
  expect(await screen.findByText('Full note')).toBeVisible();
  expect(container.querySelectorAll('[data-step-digest]')).toHaveLength(1);
  expect(screen.getByText('Current note')).toBeVisible();
  expect(readTurnSteps).toHaveBeenCalledTimes(1);
});
