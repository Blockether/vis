// @vitest-environment jsdom
// @vitest-environment-options {"url":"https://gateway.invalid/"}

import { act, cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import { mockGateway } from '@/test-gateway';
import { PIN, READER, ROLE } from '@/lib/identity-transport';
import { SpaceDictation } from './SpaceDictation';

const credential = `Vis-Identity ${'ab'.repeat(32)}.${'ef'.repeat(64)}`;
const input = () => ({ getChannelData: () => new Float32Array(4096).fill(0.1) });

function deferred<T>() {
  let resolve!: (value: T) => void;
  const promise = new Promise<T>(complete => { resolve = complete; });
  return { promise, resolve };
}

function microphone() {
  const track = Object.assign(new EventTarget(), { label: 'MacBook Microphone', stop: vi.fn() });
  const stream = { getTracks: () => [track] };
  const getUserMedia = vi.fn(async () => stream);
  const processor = {
    connect() {}, disconnect() {},
    onaudioprocess: null as null | ((event: { inputBuffer: ReturnType<typeof input> }) => void),
  };
  class BrowserAudio {
    state = 'running';
    sampleRate = 16000;
    async resume() {}
    async close() { this.state = 'closed'; }
    createMediaStreamSource() { return { connect() {}, disconnect() {} }; }
    createAnalyser() { return { disconnect() {} }; }
    createScriptProcessor() { return processor; }
  }
  vi.stubGlobal('AudioContext', BrowserAudio);
  Object.defineProperty(navigator, 'mediaDevices', { configurable: true, value: { getUserMedia } });
  return { track, stream, getUserMedia, speak: () => processor.onaudioprocess?.({ inputBuffer: input() }) };
}

function gateway() {
  const server = mockGateway({
    identitySigner: new Response(new Uint8Array([0, 97, 115, 109, 1, 0, 0, 0])),
    deleteVoiceJob: { is_forgotten: true },
  });
  const fetchGateway = globalThis.fetch;
  const standaloneVoice = ['', 'v1', 'voice'].join('/');
  const upload = vi.fn<(init: RequestInit) => Promise<Response>>().mockImplementation(async () =>
    Response.json({ id: 'vj_space', is_done: true, phase: 'done', text: ' Test words. ' }, { status: 202 }),
  );
  vi.stubGlobal('fetch', (input: string, init?: RequestInit) => {
    const url = new URL(input, location.origin);
    if (url.pathname === standaloneVoice && init?.method === 'POST') {
      expect(url.origin).toBe(location.origin);
      return upload(init);
    }
    return fetchGateway(input, init);
  });
  return { upload, server };
}

beforeEach(() => {
  localStorage.setItem(PIN, 'cd'.repeat(32));
  localStorage.setItem(READER, 'ef'.repeat(32));
  localStorage.setItem(ROLE, 'owner');
  // Another tab supplies a current login without enrollment keys.
  vi.stubGlobal('BroadcastChannel', class {
    onmessage?: (event: { data: unknown }) => void;
    postMessage(data: object) {
      if ('dead' in data) queueMicrotask(() => this.onmessage?.({ data: { bearer: credential, since: Date.now(), generation: 0 } }));
    }
  });
});

afterEach(() => {
  cleanup();
  Reflect.deleteProperty(navigator, 'mediaDevices');
  vi.unstubAllGlobals();
  localStorage.clear();
});

const dictate = () => fireEvent.click(screen.getByRole('button', { name: 'Dictate' }));
const finish = () => screen.findByRole('button', { name: 'Finish dictation' });

it('uploads to the authenticated standalone endpoint and inserts text without submitting', async () => {
  const mic = microphone();
  const { upload, server } = gateway();
  const onText = vi.fn();
  const staleText = vi.fn();
  const onBusy = vi.fn();
  const onSubmit = vi.fn();
  const form = (insert: (text: string) => void) =>
    <form onSubmit={onSubmit}><SpaceDictation disabled={false} onText={insert} onBusy={onBusy} /></form>;
  const view = render(form(staleText));
  dictate();
  const stop = await finish();
  view.rerender(form(onText));
  mic.speak();
  fireEvent.click(stop);
  for (let frame = 0; frame < 5; frame += 1) mic.speak();
  await waitFor(() => expect(onText).toHaveBeenCalledWith('Test words.'));
  expect(staleText).not.toHaveBeenCalled();
  expect(upload).toHaveBeenCalledOnce();
  const uploaded = upload.mock.calls[0]?.[0];
  expect(new Headers(uploaded?.headers).get('authorization')).toBe(credential);
  expect(new Headers(uploaded?.headers).get('content-type')).toBe('audio/wav');
  expect(uploaded?.body).toBeInstanceOf(Blob);
  expect(mic.track.stop).toHaveBeenCalledOnce();
  expect(server.to('deleteVoiceJob')).toHaveLength(1);
  expect(onBusy.mock.calls).toEqual([[true], [false]]);
  expect(onSubmit).not.toHaveBeenCalled();
  view.unmount();
});

it('returns a microphone that arrives after disabling and never sends its audio', async () => {
  const mic = microphone();
  const { upload } = gateway();
  const opening = deferred<typeof mic.stream>();
  mic.getUserMedia.mockReturnValueOnce(opening.promise);
  const onBusy = vi.fn();
  const onText = vi.fn();
  const view = render(<SpaceDictation disabled={false} onText={onText} onBusy={onBusy} />);
  dictate();
  view.rerender(<SpaceDictation disabled onText={onText} onBusy={onBusy} />);
  expect(onBusy.mock.calls).toEqual([[true], [false]]);
  await act(async () => opening.resolve(mic.stream));
  expect(mic.track.stop).toHaveBeenCalledOnce();
  expect(upload).not.toHaveBeenCalled();
  expect(onText).not.toHaveBeenCalled();
});

it('aborts an upload on unmount and discards a late text result', async () => {
  const mic = microphone();
  const { upload } = gateway();
  const pending = deferred<Response>();
  upload.mockReturnValueOnce(pending.promise);
  const onText = vi.fn();
  const onBusy = vi.fn();
  const view = render(<SpaceDictation disabled={false} onText={onText} onBusy={onBusy} />);
  dictate();
  await finish();
  mic.speak();
  await act(async () => mic.track.dispatchEvent(new Event('ended')));
  await waitFor(() => expect(upload).toHaveBeenCalledOnce());
  view.unmount();
  expect(upload.mock.calls[0]?.[0].signal?.aborted).toBe(true);
  await act(async () => pending.resolve(Response.json({ id: 'vj_late', phase: 'done', is_done: true, text: 'Wrong draft' })));
  expect(onText).not.toHaveBeenCalled();
  expect(onBusy.mock.calls).toEqual([[true], [false]]);
});

function localSpeech(availability: string) {
  const start = vi.fn();
  const stop = vi.fn();
  const abort = vi.fn();
  const instances: BrowserSpeech[] = [];
  class BrowserSpeech {
    static available = vi.fn(async () => availability);
    processLocally = false;
    onstart: (() => void) | null = null;
    onend: (() => void) | null = null;
    onresult: ((event: { results: { isFinal: boolean; 0: { transcript: string } }[] }) => void) | null = null;
    start = () => { start(this.processLocally); this.onstart?.(); };
    stop = () => { stop(); this.onend?.(); };
    abort = abort;
    constructor() { instances.push(this); }
  }
  vi.stubGlobal('SpeechRecognition', BrowserSpeech);
  localStorage.setItem(ROLE, 'member');
  return { start, stop, abort, available: BrowserSpeech.available, current: () => instances.at(-1) };
}

it('never offers cloud dictation when a member has no ready local pack', async () => {
  const local = localSpeech('downloadable');
  render(<SpaceDictation disabled={false} onText={vi.fn()} onBusy={vi.fn()} />);
  await waitFor(() => expect(local.available).toHaveBeenCalledWith({ langs: [navigator.language], processLocally: true }));
  expect(screen.queryByRole('button', { name: 'Dictate' })).toBeNull();
  expect(local.start).not.toHaveBeenCalled();
});

it('dictates a member draft locally without contacting the gateway', async () => {
  const { upload, server } = gateway();
  const local = localSpeech('available');
  const onText = vi.fn();
  const onBusy = vi.fn();
  render(<SpaceDictation disabled={false} onText={onText} onBusy={onBusy} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Dictate' }));
  expect(local.start).toHaveBeenCalledWith(true);
  await act(async () => local.current()?.onresult?.({ results: [
    { isFinal: true, 0: { transcript: 'One phrase. ' } },
    { isFinal: false, 0: { transcript: 'Transient result' } },
  ] }));
  expect(onText).not.toHaveBeenCalled();
  fireEvent.click(await finish());
  expect(local.stop).toHaveBeenCalledOnce();
  expect(onText.mock.calls).toEqual([['One phrase.']]);
  expect(onBusy.mock.calls).toEqual([[true], [false]]);
  expect(upload).not.toHaveBeenCalled();
  expect(server.calls).toHaveLength(0);
});

it('ignores member recognition events queued before cancellation', async () => {
  const local = localSpeech('available');
  const onBusy = vi.fn();
  const oldText = vi.fn();
  const newText = vi.fn();
  const view = render(<SpaceDictation disabled={false} onText={oldText} onBusy={onBusy} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Dictate' }));
  await finish();
  const lateResult = local.current()?.onresult;
  const lateEnd = local.current()?.onend;
  view.rerender(<SpaceDictation disabled onText={newText} onBusy={onBusy} />);
  await act(async () => {
    lateResult?.({ results: [{ isFinal: true, 0: { transcript: 'Stale' } }] });
    lateEnd?.();
  });
  expect(local.abort).toHaveBeenCalledOnce();
  expect(oldText).not.toHaveBeenCalled();
  expect(newText).not.toHaveBeenCalled();
  expect(onBusy.mock.calls).toEqual([[true], [false]]);
});
