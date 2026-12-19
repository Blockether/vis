// @vitest-environment jsdom
// The desktop app is signed with the hardened runtime: a build without the microphone entitlement
// is refused by macOS, and WebKit reports it as "The request is not allowed by the user agent".
// A refused microphone has to say where the permission can be changed.
import { afterEach, beforeEach, expect, it, vi } from 'vitest';

import { insecurePageMessage, startWavRecording } from './voice';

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
function fakeAudio({ resumes = true } = {}) {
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
    sampleRate = 16000;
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
  feed(0.5);
  await vi.waitFor(() => expect(onPending).toHaveBeenCalledTimes(1));
  expect(onPending.mock.calls[0][0].size).toBe(44 + 21.8 * 32000);
  acknowledge();
  expect((await tail).size).toBe(44 + 7.26 * 32000);
});

// Words still spoken while the finger reaches the mic were cut off: stop waited 150 ms.
it('keeps the words spoken just after the finish tap', async () => {
  const feed = dictationAudio();
  const recording = await startWavRecording({ onSegment: async () => {} });
  feed(2);
  const tail = recording.stop();
  feed(0.25);
  await new Promise((resolve) => setTimeout(resolve, 0));
  feed(0.25);
  expect((await tail).size).toBe(44 + 3.1 * 32000);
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

it('streams each microphone sample once while a slow preview is pending', async () => {
  const feed = dictationAudio();
  const offsets: number[] = [];
  let release!: () => void;
  const gate = new Promise<void>((resolve) => { release = resolve; });
  const recording = await startWavRecording({
    onSegment: async () => {},
    onStream: async (pcm, offset) => {
      offsets.push(offset, pcm.length);
      await gate;
    },
  });
  feed(0.32);
  feed(0.32);
  feed(0.32);
  expect(offsets).toEqual([0, 5120]);
  release();
  await vi.waitFor(() => expect(offsets).toEqual([0, 5120, 5120, 10240]));
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 2 * (15360 + 8000 + 9600));
});

it('settles a streaming phrase at its pause before previewing the next sentence', async () => {
  const feed = dictationAudio();
  const onSegment = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({ onSegment, onStream: async () => {} });
  feed(2.9);
  feed(0.32, 0);
  expect(onSegment).toHaveBeenCalledOnce();
  feed(1.25);
  const tail = recording.stop();
  feed(0.5);
  const sent = onSegment.mock.calls[0][0].size - 44;
  expect(sent + (await tail).size - 44).toBe(32000 * 5.57);
});

it('keeps the complete WAV when the streaming connection fails', async () => {
  const feed = dictationAudio();
  const onPreview = vi.fn(async (_wav: Blob) => {});
  const recording = await startWavRecording({
    onSegment: async () => {}, onPreview,
    onStream: async () => { throw new Error('offline'); },
  });
  feed(0.5);
  feed(0.75);
  await vi.waitFor(() => expect(onPreview).toHaveBeenCalledOnce());
  expect(onPreview.mock.calls[0][0].size).toBe(44 + 32000 * 1.25);
  const tail = recording.stop();
  feed(0.5);
  expect((await tail).size).toBe(44 + 32000 * 2.35);
});

it('rechecks a shortened final once without changing the PCM or duplicating the preview', async () => {
  const { completeReading } = await import('./voice');
  const feed = dictationAudio();
  const recording = await startWavRecording({ onSegment: async () => {} });
  feed(2.5);
  const done = recording.stop();
  feed(0.5);
  const wav = await done;
  const retry = vi.fn(async (_wav: Blob) => 'Dobra zrobić, co nie, tak że da się z.');
  const reading = { streamed: true, bytes: wav.size - 3200, words: 'Dobro zrobić, co nie, tak' };
  const text = await completeReading(wav, 'Dobra sobi.', reading, retry);
  expect(text).toBe('Dobra zrobić, co nie, tak że da się z.');
  const padded = await retry.mock.calls[0][0].arrayBuffer();
  expect(padded.slice(44 + 16000)).toEqual((await wav.arrayBuffer()).slice(44));
  expect(await completeReading(wav, text, reading, retry)).toBe(text);
  expect(await completeReading(wav, 'Tak.', { ...reading, bytes: wav.size + 2 }, retry)).toBe('Tak.');
  expect(retry).toHaveBeenCalledOnce();
});

it('retries a two-word final when a four-word preview covered the same audio', async () => {
  const { completeReading } = await import('./voice');
  const wav = new Blob([new Uint8Array(44 + 3 * 32000)]);
  const retry = vi.fn(async () => 'Dobra sobić, co nie, tak że da się z tym');
  const reading = { streamed: true, bytes: 44 + 2.9 * 32000, words: 'Dobro zrobić, co nie,' };
  expect(await completeReading(wav, 'Dobra sobi.', reading, retry)).toContain('co nie, tak');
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
    const failure = expect(pending).rejects.toThrow('Microphone could not start');
    await vi.advanceTimersByTimeAsync(3100);
    await failure;
    expect(events).toContain('track:stop');
  } finally {
    vi.useRealTimers();
  }
});
