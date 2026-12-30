// @vitest-environment jsdom
// The desktop app is signed with the hardened runtime: a build without the microphone entitlement
// is refused by macOS, and WebKit reports it as "The request is not allowed by the user agent".
// A refused microphone has to say where the permission can be changed.
import { afterEach, beforeEach, expect, it, onTestFinished, vi } from 'vitest';

import { phone } from '../test-phone';
import { DictationSocket } from './dictation-socket';
import { insecurePageMessage, startWavRecording } from './voice';

vi.mock('@capacitor/core');

const getUserMedia = vi.fn();
const desktopHost = window as unknown as { __TAURI__?: unknown };

beforeEach(() => {
  getUserMedia.mockReset();
  Object.defineProperty(navigator, 'mediaDevices', {
    configurable: true,
    value: { getUserMedia },
  });
  delete desktopHost.__TAURI__;
  Object.defineProperty(window, 'isSecureContext', { configurable: true, value: true });
});

afterEach(() => {
  vi.unstubAllGlobals();
  delete (navigator as Navigator & { audioSession?: unknown }).audioSession;
  phone.platform = 'web';
  phone.plugins = {};
});

const denied = () =>
  new DOMException('The request is not allowed by the user agent.', 'NotAllowedError');

it('sends a denied desktop microphone to the macOS privacy settings', async () => {
  desktopHost.__TAURI__ = { core: { invoke: vi.fn() } };
  getUserMedia.mockRejectedValue(denied());

  await expect(startWavRecording()).rejects.toThrow(
    'Microphone permission denied. Allow Vis in System Settings, under Privacy & Security.',
  );
});

it('asks for site permission in a browser instead', async () => {
  getUserMedia.mockRejectedValue(denied());

  await expect(startWavRecording()).rejects.toThrow(
    'Microphone permission denied. Allow microphone access for this site and try again.',
  );
});

// The site prompt was accepted, but macOS or Windows privacy settings block the browser.
it('names the system settings when the site already has microphone access', async () => {
  const query = vi.fn().mockResolvedValue({ state: 'granted' });
  Object.defineProperty(navigator, 'permissions', { configurable: true, value: { query } });
  getUserMedia.mockRejectedValue(denied());
  try {
    await expect(startWavRecording()).rejects.toThrow('the microphone did not start');
  } finally {
    Object.defineProperty(navigator, 'permissions', { configurable: true, value: undefined });
  }

  getUserMedia.mockRejectedValue(new DOMException('Permission denied by system', 'NotAllowedError'));
  await expect(startWavRecording()).rejects.toThrow('the microphone did not start');
});

// Safari on AirPods: the grant succeeds, voice processing fails, and the page sees NotAllowedError.
it('retries a refused capture without voice processing', async () => {
  getUserMedia
    .mockRejectedValueOnce(denied())
    .mockRejectedValueOnce(new DOMException('No device', 'NotFoundError'));
  await expect(startWavRecording()).rejects.toThrow('No microphone is available on this device');
  expect(getUserMedia).toHaveBeenNthCalledWith(2, { audio: true });
});

it('names a missing microphone and keeps every other failure as it is', async () => {
  getUserMedia.mockRejectedValue(new DOMException('No device', 'NotFoundError'));
  await expect(startWavRecording()).rejects.toThrow('No microphone is available on this device');

  getUserMedia.mockRejectedValue(new Error('capture stopped'));
  await expect(startWavRecording()).rejects.toThrow('capture stopped');
});

// A browser on Windows that opens the WSL address of the gateway (http://172.x.x.x) gets an
// insecure page: Chrome then hides navigator.mediaDevices. Listing the origin in the Chrome flag,
// or HTTPS, makes the page secure.
it('names the Chrome flag for the page origin when the page is not a secure context', async () => {
  Object.defineProperty(navigator, 'mediaDevices', { configurable: true, value: undefined });
  Object.defineProperty(window, 'isSecureContext', { configurable: true, value: false });

  await expect(startWavRecording()).rejects.toThrow('Microphone recording needs a secure page');
  expect(insecurePageMessage(new URL('http://172.20.1.2:7890/sessions/a'))).toBe(
    'Microphone recording needs a secure page (HTTPS). In Chrome, add http://172.20.1.2:7890 in ' +
      'chrome://flags/#unsafely-treat-insecure-origin-as-secure, then relaunch Chrome.',
  );
});

// Regression, user report: after a dictation ended on iOS, the app kept the microphone indicator
// whenever it left the foreground. WebKit deactivates the audio session only when capture stops,
// and it skips that while the page still declares `play-and-record`
// (MediaSessionManagerInterface::maybeDeactivateAudioSession). A live AudioContext also keeps the
// session. The session type must return to `auto` and the context must close BEFORE the track stops.
function fakeAudio({ resumes = true, sampleRate = 16000, label = '' } = {}) {
  const events: string[] = [];
  const audioSession = {
    current: 'auto',
    get type() {
      return this.current;
    },
    set type(value: string) {
      this.current = value;
      events.push(`session:${value}`);
    },
  };
  Object.defineProperty(navigator, 'audioSession', { configurable: true, value: audioSession });
  const track = {
    label,
    addEventListener: vi.fn(),
    stop: () => events.push('track:stop'),
  };
  getUserMedia.mockResolvedValue({ getTracks: () => [track] });
  const speakers = {};
  const wired: unknown[] = [];
  const node = () => ({ connect: vi.fn((to: unknown) => void wired.push(to)), disconnect: vi.fn() });
  const processor = { ...node(), onaudioprocess: null as ((event: unknown) => void) | null };
  const sink = node();
  class FakeAudioContext {
    sampleRate = sampleRate;
    state = 'suspended';
    destination = speakers;
    onstatechange: (() => void) | null = null;
    createMediaStreamSource = node;
    createScriptProcessor = () => processor;
    createAnalyser = () => sink;
    async resume() {
      if (resumes) this.state = 'running';
    }
    async close() {
      this.state = 'closed';
      events.push('context:close');
    }
  }
  vi.stubGlobal('AudioContext', FakeAudioContext);
  const speak = () =>
    processor.onaudioprocess?.({ inputBuffer: { getChannelData: () => new Float32Array(64).fill(0.5) } });
  return { events, speak, wired, speakers, processor, sink };
}

function dictationAudio() {
  const { processor } = fakeAudio();
  return (seconds: number, level = 0.2) => processor.onaudioprocess?.({
    inputBuffer: { getChannelData: () => new Float32Array(seconds * 16000).fill(level) },
  });
}

it('keeps recording beyond fifteen minutes when segments are acknowledged', async () => {
  const feed = dictationAudio();
  const onInterrupted = vi.fn();
  const onSegment = vi.fn(async () => {});
  const recording = await startWavRecording({ onSegment, onInterrupted });
  for (let n = 0; n < 46; n++) {
    feed(20);
    await new Promise((resolve) => setTimeout(resolve, 0));
  }
  expect(onSegment.mock.calls.length).toBeGreaterThan(44);
  expect(onInterrupted).not.toHaveBeenCalled();
  expect(recording.isCapturing()).toBe(true);
  await recording.cancel();
});

it('ends a phrase in its pause and returns every later sample on stop', async () => {
  const feed = dictationAudio();
  const onPreview = vi.fn(async (_wav: Blob) => {});
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onPreview, onSegment });
  feed(15);
  feed(0.3, 0);
  feed(3);
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledTimes(2));
  feed(3);
  const tail = recording.stop();
  feed(0.5);
  const rest = await tail;
  const bytes = onSegment.mock.calls[0][0].size - 44;
  // The pause runs from frame 750 to 765 of 20 ms; the cut is its centre.
  expect(bytes).toBe(757 * 640);
  expect(bytes + rest.size - 44).toBe(22.4 * 32000);
});

it('retries the same unconfirmed segment after a temporary outage', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {}).mockRejectedValueOnce(new Error('offline'));
  const recording = await startWavRecording({ onSegment });
  feed(21);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(5);
  await vi.waitFor(() => expect(onSegment).toHaveBeenCalledTimes(2));
  const bytes = onSegment.mock.calls[0][0].size - 44;
  expect(onSegment.mock.calls[1][0].size).toBe(44 + bytes);
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 27.1 * 32000 - bytes);
});

it('keeps the in-flight reading and drains more than one device buffer on stop', async () => {
  const feed = dictationAudio();
  let done!: () => void;
  const onPreview = vi.fn((_wav: Blob, _signal: AbortSignal) => new Promise<void>((resolve) => { done = resolve; }));
  const recording = await startWavRecording({ onSegment: async () => {}, onPreview });
  feed(1);
  const tail = recording.stop();
  feed(0.25);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(0.25);
  done();
  expect((await tail).size).toBe(44 + 2.1 * 32000);
  expect(onPreview.mock.calls[0][1].aborted).toBe(false);
  expect(onPreview).toHaveBeenCalledTimes(1);
});

it('skips superseded previews but not their audio when recognition falls behind', async () => {
  const feed = dictationAudio();
  let done!: () => void;
  const onPreview = vi.fn((_wav: Blob) => new Promise<void>((resolve) => { done = resolve; }));
  const recording = await startWavRecording({ onSegment: async () => {}, onPreview });
  feed(1);
  for (let i = 0; i < 8; i++) feed(0.75);
  expect(onPreview).toHaveBeenCalledTimes(1);
  done();
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledTimes(2));
  expect(onPreview.mock.calls.map(([wav]) => wav.size)).toEqual([44 + 32000, 44 + 7 * 32000]);
  const tail = recording.stop();
  feed(0.5);
  done();
  expect((await tail).size).toBe(44 + 8.1 * 32000);
  expect(onPreview).toHaveBeenCalledTimes(2);
});

it('starts previewing by one second and catches up without waiting for another frame', async () => {
  const feed = dictationAudio();
  let done!: () => void;
  const onPreview = vi.fn((_wav: Blob) => new Promise<void>((resolve) => { done = resolve; }));
  const recording = await startWavRecording({ onSegment: async () => {}, onPreview });
  feed(1);
  expect(onPreview).toHaveBeenCalledTimes(1);
  feed(2);
  expect(onPreview).toHaveBeenCalledTimes(1);
  done();
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledTimes(2));
  expect(onPreview.mock.calls[1][0].size).toBe(44 + 3 * 32000);
  feed(0.5);
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 4.6 * 32000);
  done();
});

it('previews speech across pauses but returns the whole utterance for final decoding', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async () => {});
  const onPreview = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onPreview });
  feed(0.75);
  feed(0.125, 0);
  expect(onPreview).not.toHaveBeenCalled();
  feed(2.625);
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledTimes(1));
  expect(onSegment).not.toHaveBeenCalled();
  expect(onPreview.mock.calls[0][0].size).toBe(44 + 3.5 * 32000);
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 4.6 * 32000);
});

it('previews the whole unfinished phrase without losing samples', async () => {
  const feed = dictationAudio();
  const onPreview = vi.fn(async (_wav: Blob, _signal: AbortSignal) => {});
  const recording = await startWavRecording({ onSegment: async () => {}, onPreview });
  feed(3);
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledTimes(1));
  await Promise.resolve();
  feed(5);
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledTimes(2));
  expect(onPreview.mock.calls[1][0].size).toBe(44 + 8 * 32000);
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 9.1 * 32000);
});

it('bounds uninterrupted speech and keeps failed audio for the outbox', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn().mockRejectedValue(new Error('offline'));
  const recording = await startWavRecording({ onSegment });
  for (let n = 0; n < 24; n++) feed(1);
  await vi.waitFor(() => expect(onSegment).toHaveBeenCalledTimes(1));
  expect(onSegment.mock.calls[0][0].size).toBeLessThanOrEqual(44 + 20 * 32000);
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 25.1 * 32000);
});

it('does not send silent sections or retransmit a completed phrase on stop', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async () => {});
  const onPreview = vi.fn(async () => {});
  const recording = await startWavRecording({ onSegment, onPreview });
  feed(4, 0);
  expect(onPreview).not.toHaveBeenCalled();
  feed(12);
  feed(5, 0);
  const tail = recording.stop();
  feed(0.5, 0);
  expect((await tail).size).toBe(0);
  expect(onSegment).toHaveBeenCalledTimes(1);
});

it('saves outstanding audio while a phrase is in flight and never overtakes it', async () => {
  const feed = dictationAudio();
  let acknowledge!: () => void;
  const onSegment = vi.fn(() => new Promise<void>((resolve) => { acknowledge = resolve; }));
  const onPending = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onPending });
  feed(15);
  feed(0.3, 0);
  feed(6);
  expect(onSegment).toHaveBeenCalledTimes(1);
  const tail = recording.stop();
  feed(1);
  await vi.waitFor(() => expect(onPending).toHaveBeenCalledTimes(1));
  expect(onPending.mock.calls[0][0].size).toBe(44 + 22.3 * 32000);
  acknowledge();
  expect((await tail).size).toBe(44 + 7.76 * 32000);
});

// Words still spoken while the finger reaches the mic were cut off: stop waited 150 ms.
it('keeps the words spoken just after the finish tap', async () => {
  const feed = dictationAudio();
  const recording = await startWavRecording({ onSegment: async () => {} });
  feed(2);
  const tail = recording.stop();
  feed(0.5);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(0.5);
  expect((await tail).size).toBe(44 + 3.6 * 32000);
});

it('keeps the words after the tap in a recording that is sent as one file', async () => {
  const feed = dictationAudio();
  const recording = await startWavRecording();
  feed(2);
  const tail = recording.stop();
  feed(0.5);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(0.5);
  expect((await tail).size).toBe(44 + 3 * 32000);
});

// The microphone opens before the press. Only the last second before it belongs to the dictation.
it('keeps one second before the start and nothing older', async () => {
  const feed = dictationAudio();
  const onStream = vi.fn((_pcm: Int16Array, _offset: number) => true);
  let resolve = () => {};
  const start = new Promise<void>((done) => { resolve = done; });
  const recording = await startWavRecording({ start, onStream, onSegment: async () => {} });
  for (let i = 0; i < 12; i++) feed(0.25, 0.1);
  expect(onStream).not.toHaveBeenCalled();
  resolve();
  await start;
  feed(0.5, 0.3);
  const samples = onStream.mock.calls.flatMap(([pcm]) => [...pcm]);
  expect(samples).toHaveLength(1.5 * 16000);
  expect(samples[0]).toBe(Math.trunc(0.1 * 0x7fff));
  expect(onStream.mock.calls[0][1]).toBe(0);
  await recording.cancel();
});

// Every dictation waited the full tail after the tap, also when the last word was long over.
// The microphone gives 2048 samples every 43 ms at 48 kHz, as the worklet does. The tap comes at 0 ms.
async function tapStop(level: (ms: number) => number, label = 'MacBook Pro Microphone (Built-in)') {
  vi.useFakeTimers();
  onTestFinished(() => { vi.useRealTimers(); });
  const { processor } = fakeAudio({ sampleRate: 48000, label });
  const recording = await startWavRecording({ onSegment: async () => {} });
  const frameMs = 2048 / 48;
  const framesBefore = 60;
  let frame = -framesBefore;
  const feed = () => {
    const start = frame++ * frameMs;
    processor.onaudioprocess?.({
      inputBuffer: { getChannelData: () => Float32Array.from({ length: 2048 }, (_, i) => level(start + i / 48)) },
    });
  };
  while (frame < 0) feed();
  let wav: Blob | undefined;
  void recording.stop().then((blob) => { wav = blob; });
  while (!wav) {
    await vi.advanceTimersByTimeAsync(frameMs);
    feed();
    await vi.advanceTimersByTimeAsync(0);
  }
  const samples = new Int16Array(await wav.arrayBuffer(), 44).slice(framesBefore * 2048 / 3);
  return {
    waited: Math.round(frame * frameMs),
    /** Speech after the tap that is in the recording. */
    keptMs: Math.round(samples.filter((sample) => Math.abs(sample) > 1000).length / 16),
  };
}

const ROOM = 0.001;
const FULL_TAIL = 1024;
const pauseFrom = (start: number) => (ms: number) => (ms < start ? 0.2 : ROOM);

it('ends a dictation soon after the tap when the last word was already over', async () => {
  expect((await tapStop(pauseFrom(-450))).waited).toBe(213);
});

it('waits after the tap only until the pause is clear', async () => {
  expect((await tapStop(pauseFrom(-150))).waited).toBe(256);
});

it('waits for the end of a word that still sounds at the tap', async () => {
  expect(await tapStop(pauseFrom(200))).toEqual({ waited: 640, keptMs: 200 });
});

it('keeps a word that reaches the page just after the tap', async () => {
  const word = (ms: number) => (ms < -600 || (ms > 150 && ms < 450) ? 0.2 : ROOM);
  expect(await tapStop(word)).toEqual({ waited: 853, keptMs: 300 });
});

it.each([
  'AirPods Pro',
  'AirPods Pro (Bluetooth)',
  'MacBook AirPods',
  'Headset (WH-1000XM4 Hands-Free AG Audio) (Bluetooth)',
  'External Microphone (Built-in)',
  'iPhone Microphone',
  'Default',
  '',
])('keeps the whole tail for the microphone "%s"', async (label) => {
  expect((await tapStop(pauseFrom(-1000), label)).waited).toBe(FULL_TAIL);
});

it.each(['Mikrofon (MacBook Pro)', 'Default - Microphone Array (Realtek(R) Audio)'])(
  'knows the built-in microphone "%s"',
  async (label) => {
    expect((await tapStop(pauseFrom(-1000), label)).waited).toBe(213);
  },
);

it.each(['ios', 'android'] as const)('keeps the whole tail in the %s app', async (platform) => {
  phone.platform = platform;
  phone.plugins.AudioRoute = {
    startBluetoothMicrophone: async () => ({ connected: false }),
    stopBluetoothMicrophone: async () => {},
  };
  expect((await tapStop(pauseFrom(-1000))).waited).toBe(FULL_TAIL);
});

it('does not take a word in steady noise for a pause', async () => {
  const noise = 0.04;
  const words = (ms: number) => noise + (Math.floor(ms / 300) % 2 ? 0.1 : 0);
  expect((await tapStop(words)).waited).toBe(FULL_TAIL);
  expect((await tapStop((ms) => (ms < -1000 ? 0.2 : noise))).waited).toBe(FULL_TAIL);
});

it('hears a word from a quiet microphone', async () => {
  expect((await tapStop((ms) => (ms < 300 ? 0.003 : 0.0002))).waited).toBe(725);
});

// A door slam or a loud first sentence makes the last soft word look quiet.
it('does not take a soft word after a loud noise for a pause', async () => {
  const soft = (ms: number) => (ms < -1000 ? 0.7 : ms < 300 ? 0.04 : ROOM);
  expect(await tapStop(soft)).toEqual({ waited: 725, keptMs: 300 });
});

it('ends a final take in silence so the recogniser keeps its last word', async () => {
  const feed = dictationAudio();
  const recording = await startWavRecording({ onSegment: async () => {} });
  feed(2);
  const tail = recording.stop();
  feed(0.5);
  const samples = new Int16Array(await (await tail).arrayBuffer(), 44);
  expect(samples.length).toBe(3.1 * 16000);
  expect(samples[2.5 * 16000 - 1]).not.toBe(0);
  expect(samples.subarray(2.5 * 16000).every((sample) => sample === 0)).toBe(true);
});

it('keeps the last microphone buffer delivered just after the finish tap', async () => {
  const { speak } = fakeAudio();
  const recording = await startWavRecording();
  speak();
  const wav = recording.stop();
  speak();
  expect((await wav).size).toBe(44 + 2 * 64 * 2);
});

it('releases the iOS audio session before the microphone stops when a dictation ends', async () => {
  const { events, speak } = fakeAudio();
  const recording = await startWavRecording();
  speak();
  events.length = 0;

  await recording.stop();

  expect(events).toEqual(['session:auto', 'context:close', 'track:stop']);
});

it('releases the iOS audio session the same way when the microphone cannot start', async () => {
  const { events } = fakeAudio({ resumes: false });

  await expect(startWavRecording()).rejects.toThrow('Microphone could not start');

  expect(events).toEqual(['session:play-and-record', 'session:auto', 'context:close', 'track:stop']);
});

// Regression, user report: a dictation put a player card named "localhost" on the iOS lock screen.
// WebKit makes an AudioContext eligible for Now Playing when a node is connected to its
// destination and the page declares `play-and-record` (AudioContext::isNowPlayingEligible). The
// card title is then the page's domain. The recorder must drain into a node that is not the
// destination.
it('keeps a dictation out of the iOS Now Playing card', async () => {
  const { wired, speakers, processor, sink } = fakeAudio();

  await startWavRecording();

  expect(wired).not.toContain(speakers);
  expect(processor.connect).toHaveBeenCalledWith(sink);
});

// A preview every 0.75 s forced the 20 s cut after the newest preview: mid-word, and the
// whole phrase was re-sent on every preview.
it('ends a long phrase in its pause even after a newer preview', async () => {
  const feed = dictationAudio();
  const onPreview = vi.fn(async (_wav: Blob) => {});
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onPreview, onSegment });
  feed(12);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(0.4, 0);
  feed(6);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(2);
  await vi.waitFor(() => expect(onSegment).toHaveBeenCalledTimes(1));
  const samples = new Int16Array(await onSegment.mock.calls[0][0].arrayBuffer(), 44);
  expect(samples.length).toBeGreaterThan(12 * 16000);
  expect(samples.length).toBeLessThan(12.4 * 16000);
  expect(samples[samples.length - 1]).toBe(0);
  await recording.cancel();
});

it('front-loads previews and backs off as the phrase grows', async () => {
  const feed = dictationAudio();
  const onPreview = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment: async () => {}, onPreview });
  for (let i = 0; i < 16; i++) {
    feed(0.25);
    await new Promise((resolve) => setTimeout(resolve, 0));
  }
  expect(onPreview.mock.calls.map(([wav]) => (wav.size - 44) / 32000)).toEqual([1, 2, 4]);
  await recording.cancel();
});

it('drains queued microphone frames before closing a worklet recording', async () => {
  fakeAudio();
  const addModule = vi.fn(async () => {});
  Object.assign(AudioContext.prototype, { audioWorklet: { addModule } });
  const port = {
    onmessage: null as ((event: { data: Float32Array | null }) => void) | null,
    postMessage: (message: string) => {
      if (message !== 'stop') return;
      port.onmessage?.({ data: new Float32Array(400).fill(0.1) });
      port.onmessage?.({ data: null });
    },
    close: vi.fn(),
  };
  vi.stubGlobal('AudioWorkletNode', class {
    port = port;
    disconnect() {}
  });
  const recording = await startWavRecording({ onSegment: async () => {} });
  expect(addModule).toHaveBeenCalledOnce();
  port.onmessage?.({ data: new Float32Array(16000).fill(0.2) });
  const done = recording.stop();
  port.onmessage?.({ data: new Float32Array(8000).fill(0.3) });
  expect((await done).size).toBe(44 + 2 * (16000 + 8000 + 400 + 9600));
  expect(port.close).toHaveBeenCalledOnce();
});

// The audio before the capture node connects is lost. A slow link must not add its download to that.
it('loads the capture module while the microphone still opens', async () => {
  fakeAudio();
  let open = (_: unknown) => {};
  const stream = await getUserMedia();
  getUserMedia.mockReturnValue(new Promise((resolve) => { open = resolve; }));
  const load = vi.fn(async () => new Response(''));
  vi.stubGlobal('fetch', load);
  Object.assign(AudioContext.prototype, { audioWorklet: { addModule: async () => {} } });
  vi.stubGlobal('AudioWorkletNode', class {
    port = { onmessage: null, postMessage: () => {}, close: () => {} };
    disconnect() {}
  });
  const pending = startWavRecording({ onSegment: async () => {} });
  await vi.waitFor(() => expect(load).toHaveBeenCalledWith(expect.stringContaining('dictation-worklet')));
  open(stream);
  await (await pending).cancel();
});

it('streams every microphone frame at once and never waits for a reply', async () => {
  const feed = dictationAudio();
  const sent: number[][] = [];
  let ready = false;
  const recording = await startWavRecording({
    onSegment: async () => {},
    onStream: (pcm, offset) => {
      if (ready) sent.push([offset, pcm.length]);
      return ready;
    },
  });
  feed(0.04);
  ready = true;
  feed(0.04);
  feed(0.04);
  feed(0.04);
  // The refused frame comes again with the next one.
  expect(sent).toEqual([[0, 1280], [1280, 640], [1920, 640]]);
  const tail = recording.stop();
  feed(0.5);
  await tail;
});

it('keeps streaming after a pause without sending the start of the next phrase twice', async () => {
  const feed = dictationAudio();
  let end = 0;
  let streamed = 0;
  let cut = 0;
  const recording = await startWavRecording({
    onSegment: async (wav) => { cut = (wav.size - 44) / 2; },
    onStream: (pcm, offset) => {
      expect(offset).toBe(end);
      end += pcm.length;
      streamed += pcm.length;
      return true;
    },
  });
  feed(6.9);
  feed(0.32, 0);
  feed(1.25);
  await vi.waitFor(() => expect(cut).toBeGreaterThan(0));
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(0.1);
  expect(streamed).toBe(16000 * 8.57);
  const tail = recording.stop();
  feed(0.5);
  await tail;
});

// The recorder and the socket counted from different phrases while a final was on its way.
// The socket then refused the audio, and the preview stopped for the rest of the dictation.
it('streams on while the gateway still reads the final of the last phrase', async () => {
  const feed = dictationAudio();
  let received = 0;
  const cuts: number[] = [];
  const wire = {
    readyState: 1,
    close: vi.fn(),
    onmessage: (_: MessageEvent) => {},
    send(value: string | Int16Array) {
      if (typeof value === 'string') cuts.push(JSON.parse(value).sample_offset);
      else received += value.length;
    },
  };
  const socket = new DictationSocket(async () => wire as unknown as WebSocket, () => {});
  const recording = await startWavRecording({
    onSegment: async (wav) => { await Promise.resolve(); await socket.finish(wav); },
    onStream: (pcm, offset) => { socket.push(pcm, offset); return true; },
  });
  const speak = (seconds: number, level?: number) => {
    for (let n = 0; n < seconds * 10; n++) feed(0.1, level);
  };
  speak(7);
  speak(0.4, 0);
  speak(1.5);
  await vi.waitFor(() => expect(cuts).toHaveLength(1));
  const before = received;
  speak(2);
  expect(received - before).toBe(2 * 16000);
  wire.onmessage(new MessageEvent('message', {
    data: JSON.stringify({ sample_offset: cuts[0], phrase: 0, final: true, text: 'Raz', speech_detected: true }),
  }));
  await new Promise((resolve) => setTimeout(resolve, 0));
  speak(1);
  // Every sample left once, in order.
  expect(received).toBe(Math.round(11.9 * 16000));
  await recording.cancel();
});

it('keeps a short tail with its phrase until the next sentence is established', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: () => true });
  // A pause this early does not end the phrase: short phrases read badly.
  feed(2.9);
  feed(0.32, 0);
  feed(3.68);
  feed(0.32, 0);
  expect(onSegment).not.toHaveBeenCalled();
  feed(1.25);
  expect(onSegment).toHaveBeenCalledOnce();
  const tail = recording.stop();
  feed(0.5);
  const sent = onSegment.mock.calls[0][0].size - 44;
  expect(sent + (await tail).size - 44).toBe(32000 * 9.57);
});

// Reported: after the last sentence of a dictation the words stayed gray until Stop. A phrase
// ended only when the speaker went on after the pause.
it.each([['a stream', true], ['WAV uploads', false]])('ends a phrase when the speaker stays quiet, with %s', async (_, streams) => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: streams ? () => true : undefined });
  const speak = async (seconds: number, level?: number) => {
    for (let n = 0; n < seconds * 10; n++) feed(0.1, level);
    await new Promise((resolve) => setTimeout(resolve, 0));
  };
  await speak(2);
  await speak(1.4, 0);
  expect(onSegment).not.toHaveBeenCalled();
  await speak(0.2, 0);
  expect(onSegment).toHaveBeenCalledOnce();
  // Silence alone is not a phrase.
  await speak(8, 0);
  expect(onSegment).toHaveBeenCalledOnce();
  await speak(1);
  await speak(1.6, 0);
  expect(onSegment).toHaveBeenCalledTimes(2);
  await recording.cancel();
});

// Each second of silence lowers the mean of the audio. The noise of the room must not count as speech then.
it('ends a short phrase after a long silence in a room with noise', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: () => true });
  const noise = 0.0063;
  for (let n = 0; n < 60; n++) feed(0.1, noise);
  feed(0.5);
  for (let n = 0; n < 14; n++) feed(0.1, noise);
  expect(onSegment).not.toHaveBeenCalled();
  for (let n = 0; n < 2; n++) feed(0.1, noise);
  expect(onSegment).toHaveBeenCalledOnce();
  await recording.cancel();
});

// The gateway reads a finished phrase before its cut arrives, so the cut cannot depend on the size of the frames.
it('cuts at one place in the silence after a phrase', async () => {
  const offsets: number[] = [];
  for (const frame of [0.02, 0.09, 0.17]) {
    const feed = dictationAudio();
    const onSegment = vi.fn(async (wav: Blob) => { offsets.push((wav.size - 44) / 2); });
    const recording = await startWavRecording({ onSegment, onStream: () => true });
    feed(2);
    for (let fed = 0; fed < 1.7; fed += frame) feed(frame, 0);
    await recording.cancel();
  }
  // 100 steps of speech, then 37 of the first 75 quiet ones.
  expect(offsets).toEqual([137 * 320, 137 * 320, 137 * 320]);
});

it('does not end a phrase while the speaker goes on softly', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: () => true });
  feed(2);
  // Soft words 18 dB below the first ones, with short gaps.
  for (let n = 0; n < 10; n++) {
    feed(0.06, 0.025);
    feed(0.14, 0.0005);
  }
  expect(onSegment).not.toHaveBeenCalled();
  await recording.cancel();
});

it('does not end a phrase after a click', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: () => true });
  feed(1, 0);
  feed(0.06);
  for (let n = 0; n < 30; n++) feed(0.1, 0);
  // Noise that only a very quiet microphone hears.
  feed(0.5, 0.002);
  for (let n = 0; n < 30; n++) feed(0.1, 0);
  expect(onSegment).not.toHaveBeenCalled();
  await recording.cancel();
});

it('does not take soft speech after a knock for the noise of the room', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: () => true });
  feed(1, 0);
  feed(0.1, 0.6);
  feed(0.3, 0);
  for (let n = 0; n < 15; n++) {
    feed(0.16, 0.03);
    feed(0.04, 0.003);
  }
  expect(onSegment).not.toHaveBeenCalled();
  await recording.cancel();
});

it('tells a phrase that ends in silence from one that goes on', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob, _signal: AbortSignal, _isDone?: boolean) => {});
  const recording = await startWavRecording({ onSegment, onStream: () => true });
  feed(7);
  feed(0.4, 0);
  feed(1.2);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(1.6, 0);
  expect(onSegment.mock.calls.map(([, , isDone]) => isDone)).toEqual([false, true]);
  await recording.cancel();
});

it('does not count the silence before a phrase as a part of it', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: () => true });
  feed(5.5, 0);
  feed(1.5);
  feed(0.4, 0);
  feed(2);
  expect(onSegment).not.toHaveBeenCalled();
  await recording.cancel();
});

it('keeps the complete WAV when the streaming connection fails', async () => {
  const feed = dictationAudio();
  const onPreview = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({
    onSegment: async () => {}, onPreview,
    onStream: () => { throw new Error('offline'); },
  });
  feed(0.5);
  feed(0.75);
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledOnce());
  expect(onPreview.mock.calls[0][0].size).toBe(44 + 32000 * 1.25);
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 32000 * 2.35);
});

it('waits for stored microphone samples even when the context is running', async () => {
  const { processor } = fakeAudio();
  const ready = vi.fn();
  const pending = startWavRecording({ waitForInput: true }).then(recording => {
    ready();
    return recording;
  });
  await vi.waitFor(() => expect(processor.onaudioprocess).toBeTruthy());
  const feed = (level: number) => processor.onaudioprocess?.({
    inputBuffer: { getChannelData: () => new Float32Array(1600).fill(level) },
  });
  expect(ready).not.toHaveBeenCalled();
  feed(0);
  const recording = await pending;
  feed(0.5);
  expect((await recording.stop()).size).toBe(44 + 6400);
});

it('releases the microphone if a running context never delivers PCM', async () => {
  vi.useFakeTimers();
  try {
    const { events } = fakeAudio();
    const pending = startWavRecording({ waitForInput: true });
    await Promise.all([
      expect(pending).rejects.toThrow('Microphone could not start'),
      vi.advanceTimersByTimeAsync(3100),
    ]);
    expect(events).toContain('track:stop');
  } finally {
    vi.useRealTimers();
  }
});
