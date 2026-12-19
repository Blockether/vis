// @vitest-environment jsdom
import { ReadableStream } from 'node:stream/web';
import { TextEncoder } from 'node:util';
import { Profiler } from 'react';
import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import { SessionSubscriptionHub } from '../lib/subscriptions';
import { attached } from '../lib/attach-test-fixture';
import type { AttachedTurn } from '../lib/types';
import fixture from '../../../../contract/fixtures/attach-stream.json';
import { SessionScreen } from './SessionScreen';
import { renderSessionScreen, subscriptionHub } from './session-screen-harness';

let hub: SessionSubscriptionHub | undefined;
afterEach(() => { cleanup(); hub?.dispose(); vi.unstubAllGlobals(); });

// Regression, session 78b0c0b5-f5ba-453f-97ee-af0a85f72d25: show the open step first.
it('paints step 3 on the first attach commit while the other reads wait', async () => {
  const snapshot = fixture.attaches.find((entry) => entry.name === 'cold running')!.attached;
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
  expect(commits[0]).not.toMatch(/Vis sent your message/);
  expect(getStreams.map((url) => url.search)).toEqual(['?fleet=true&app_patches=elided&app_opens=summary']);
  expect(controls).toHaveLength(1);
  const removedRoute = ['/events', 'since'].join('-');
  expect(fetch.mock.calls.some(([url]) => url.includes(removedRoute))).toBe(false);
  expect(abort).not.toHaveBeenCalled();
});


it('paints a bounded start and reads the full request from the turn row', async () => {
  const sample = fixture.compactions.find((entry) => entry.name === 'long request keeps a bounded start')!;
  const state = sample.state as AttachedTurn;
  const start = sample.log[0];
  if (!('request' in start) || typeof start.request !== 'string') throw new Error('Expected the original request');
  const request = start.request;
  let deliver!: (row: { status: string; request: string }) => void;
  const turnStatus = vi.fn(() => new Promise<{ status: string; request: string }>((resolve) => { deliver = resolve; }));
  const subscriptions = subscriptionHub();
  renderSessionScreen({ client: { turnStatus }, subscriptions: { ...subscriptions,
    subscribeConnection: (set: (connected: boolean) => void) => { set(true); return () => {}; },
  } });
  const iteration = 3;
  act(() => subscriptions.emit(attached('s1', { turn: { ...state, iteration, frames: [
    ...state.frames,
    { type: 'turn.progress', turn_id: state.turn_id, iteration, progress: 'running-block' },
  ] } })));
  expect(screen.getAllByText(/Vis is running code \(iter 3\)/).length).toBeGreaterThan(0);
  expect(screen.queryByText(/Vis sent your message/)).toBeNull();
  expect(screen.queryByText(request)).toBeNull();
  expect(turnStatus).toHaveBeenCalledExactlyOnceWith('s1', state.turn_id, expect.any(AbortSignal));
  await act(async () => deliver({ status: 'streaming', request }));
  expect(screen.getByText(request)).toBeVisible();
  expect(screen.getAllByText(/Vis is running code \(iter 3\)/).length).toBeGreaterThan(0);
});

it('paints image chips from the attached start before the attachment read finishes', async () => {
  const subscriptions = subscriptionHub();
  const image = { filename: 'shot.png', media_type: 'image/png', reference: '[IMAGE #2]' };
  let finish!: () => void;
  const fetchTurnAttachments = vi.fn(() => new Promise((resolve) => {
    finish = () => resolve([{ ...image, base64: 'iVBORw0KGgo=' }]);
  }));
  const view = renderSessionScreen({ subscriptions, client: { fetchTurnAttachments } });
  const start = { type: 'turn.started', session_id: 's1', turn_id: 'picture',
    request: 'Literal [IMAGE #1] then [IMAGE #2]', attachments: [image] };
  act(() => subscriptions.emit(attached('s1', { turn: {
    turn_id: start.turn_id, iteration: 0, is_truncated: false, frames: [start],
  } })));
  expect(fetchTurnAttachments).toHaveBeenCalled();
  const message = () => view.container.querySelector('[data-transcript-message]')?.textContent;
  expect(message()).toContain('Literal [IMAGE #1] then Image #2');
  await act(async () => finish());
  expect(screen.getByRole('button', { name: /Image #2/ })).toBeVisible();
});

it('reads every attachment after a cut start replaces the same running turn', async () => {
  const tid = 'bounded-files';
  const path = `/v1/sessions/s1/turns/${tid}`;
  const first = { id: 'notes', filename: 'notes.txt', media_type: 'text/plain' };
  const second = { id: 'summary', filename: 'summary.txt', media_type: 'text/plain' };
  const image = { filename: 'diagram.png', media_type: 'image/png' };
  const clip = { filename: 'clip.mp4', media_type: 'video/mp4' };
  const base64 = 'iVBORw0KGgoAAAANSUhEUgAAAAEAAAABCAQAAAC1HAwCAAAAC0lEQVR42mP8/x8AAwMCAO+aB9sAAAAASUVORK5CYII=';
  let cut = false;
  const fetch = vi.fn(async (input: string) => {
    const url = new URL(input);
    if (url.pathname === path) return Response.json({ status: 'streaming', request: 'Internal text', display_request: 'Full visible request' });
    if (url.pathname !== `${path}/attachments`) throw new Error(`Unexpected read: ${input}`);
    if (!cut) return Response.json({ attachments: [first] });
    return Response.json({ attachments: [first, { ...image, base64 }, second,
      url.search ? clip : { ...clip, base64: 'AAAA' }] });
  });
  vi.stubGlobal('fetch', fetch);
  const client = new GatewayClient({ url: 'https://bounded-files.example.com' });
  const subscriptions = subscriptionHub();
  renderSessionScreen({ subscriptions, client: {
    turnStatus: client.turnStatus.bind(client), fetchTurnAttachments: client.fetchTurnAttachments.bind(client),
  } });
  const start = { type: 'turn.started', session_id: 's1', turn_id: tid, request: 'Short request' };
  act(() => subscriptions.emit(attached('s1', { turn: { turn_id: tid, iteration: 0, is_truncated: false, frames: [start] } })));
  expect(await screen.findByText(first.filename)).toBeVisible();
  expect(screen.queryByText(second.filename)).toBeNull();

  cut = true;
  act(() => subscriptions.emit(attached('s1', { attach_id: 2, turn: { turn_id: tid, iteration: 0, is_truncated: true, frames: [
    { ...start, attachments: [first, image] },
  ] } })));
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
  const path = `/v1/sessions/s1/turns/${tid}`;
  const fetch = vi.fn(async (input: string) => {
    if (new URL(input).pathname !== path) throw new Error(`Unexpected read: ${input}`);
    return Response.json({ status: 'streaming', request: 'Full request', request_kind: 'council', council: batch });
  });
  vi.stubGlobal('fetch', fetch);
  const client = new GatewayClient({ url: 'https://bounded-council.example.com' });
  const subscriptions = subscriptionHub();
  renderSessionScreen({ subscriptions, client: { turnStatus: client.turnStatus.bind(client) } });
  const fallback = fixture.compactions.find((entry) => entry.name === 'seed fallback keeps the full identity and times')!.state as AttachedTurn;
  const seed = { ...fallback.frames[0], session_id: 's1', turn_id: tid };
  const start = cut === 'cuts the entries' ? { ...seed, request: 'Short request', request_kind: 'council' as const,
    council: { ...entries[0], note: 'Cut batch note', content: 'Cut message' } } : seed;
  act(() => subscriptions.emit(attached('s1', { turn: { ...fallback, turn_id: tid, frames: [start] } })));
  fireEvent.click(await screen.findByRole('button', { name: /Council/ }));
  await waitFor(() => expect(screen.queryByText('Cut message')).toBeNull());
  for (const entry of entries) {
    expect(await screen.findByText(entry.content)).toBeVisible();
  }
});

it('keeps a slow history read alive as the attached turn advances', async () => {
  const subscriptions = subscriptionHub();
  let finish!: () => void;
  const turnTrace = vi.fn((_sid: string, _tid: string, _signal: AbortSignal) => new Promise((resolve) => {
    finish = () => resolve([{ position: 1, assistant_prose: 'Earlier progress' }]);
  }));
  renderSessionScreen({ subscriptions, client: { turnTrace } });
  const tid = 'long-turn';
  await act(async () => subscriptions.emit(attached('s1', { seq: 4, turn: {
    turn_id: tid, iteration: 2, is_truncated: false, frames: [
      { type: 'turn.started', turn_id: tid, request: 'Keep working' },
    ],
  } })));
  expect(turnTrace).toHaveBeenCalledTimes(1);
  await act(async () => subscriptions.emit({ type: 'iteration.completed', turn_id: tid, iteration: 2, seq: 5 }));
  expect(turnTrace.mock.calls[0][2].aborted).toBe(false);
  expect(turnTrace).toHaveBeenCalledTimes(1);
  await act(async () => finish());
  expect(await screen.findByText('Earlier progress')).toBeVisible();
});

it('retries a failed history read on the next completion', async () => {
  const subscriptions = subscriptionHub();
  const turnTrace = vi.fn(async () => [{ position: 1, assistant_prose: 'Recovered progress' }])
    .mockRejectedValueOnce(new Error('Offline'));
  renderSessionScreen({ subscriptions, client: { turnTrace } });
  const tid = 'retry-turn';
  await act(async () => subscriptions.emit(attached('s1', { seq: 4, turn: {
    turn_id: tid, iteration: 2, is_truncated: false, frames: [
      { type: 'turn.started', turn_id: tid, request: 'Keep working' },
    ],
  } })));
  expect(turnTrace).toHaveBeenCalledTimes(1);
  await act(async () => subscriptions.emit({ type: 'iteration.completed', turn_id: tid, iteration: 2, seq: 5 }));
  expect(await screen.findByText('Recovered progress')).toBeVisible();
  expect(turnTrace).toHaveBeenCalledTimes(2);
});

it('reveals a split digest with its head, without delaying the live step', async () => {
  const subscriptions = subscriptionHub();
  const tid = 'split-digest';
  const steps = Array.from({ length: 40 }, (_, i) => ({
    position: i + 1, id: `step-${i}`, run: { head: 1, kind: 'steps' },
    assistant_prose: i === 0 ? 'Full note' : undefined, forms: [{ op: 'bash', stdout: 'ok' }],
  }));
  let finish!: () => void;
  const turnTrace = vi.fn(() => new Promise((resolve) => { finish = () => resolve(steps); }));
  const { container } = renderSessionScreen({ subscriptions, client: {
    turnTrace,
    transcript: async () => [{ turn_id: tid, status: 'running', iterations: steps.slice(-8),
      iterations_offset: 32, iterations_total: 40 }],
  } });
  await act(async () => subscriptions.emit(attached('s1', { turn: {
    turn_id: tid, iteration: 41, is_truncated: false, frames: [
      { type: 'turn.started', turn_id: tid, request: 'Keep working' },
      { type: 'iteration.completed', turn_id: tid, iteration: 41, assistant_prose: 'Current note' },
    ],
  } })));
  expect(screen.getByText('Current note')).toBeVisible();
  expect(container.querySelector('[data-step-digest]')).toBeNull();
  await act(async () => finish());
  expect(screen.getByText('Full note')).toBeVisible();
  expect(container.querySelectorAll('[data-step-digest]')).toHaveLength(1);
  expect(screen.getByText('Current note')).toBeVisible();
  expect(turnTrace).toHaveBeenCalledTimes(1);
});

it('shows a partial step and reads it from the trace after it ends', async () => {
  const subscriptions = subscriptionHub();
  const turnTrace = vi.fn(async () => [{ position: 1, assistant_prose: 'The full stored step' }]);
  renderSessionScreen({ subscriptions, client: { turnTrace } });
  const tid = 'partial-turn';
  act(() => subscriptions.emit(attached('s1', { seq: 4, turn: {
    turn_id: tid, iteration: 1, is_truncated: true, frames: [
      { type: 'turn.started', turn_id: tid, request: 'Open the step' },
      { type: 'event.elided', turn_id: tid, event_type: 'content.block.delta', reason: 'frame_size' },
    ],
  } })));
  expect(await screen.findByText('Step data is incomplete.')).toBeVisible();
  expect(turnTrace).not.toHaveBeenCalled();
  await act(async () => subscriptions.emit({ type: 'iteration.completed', turn_id: tid, iteration: 1, seq: 5 }));
  expect(await screen.findByText('The full stored step')).toBeVisible();
  expect(screen.queryByText('Step data is incomplete.')).toBeNull();
  expect(turnTrace).toHaveBeenCalledExactlyOnceWith('s1', tid, expect.any(AbortSignal), undefined, true);
});
