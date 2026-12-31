import { afterEach, describe, expect, it, vi } from 'vitest';
import { LiveVoiceSession, cancellableVoiceTurn } from './live-voice';
import type { LiveVoiceGateway, LiveVoiceView } from './live-voice';
import type { LiveVoiceAudio, LiveVoiceControl } from './live-voice-audio';
import { decodeVoiceFrame, encodeVoiceFrame, LIVE_VOICE_LIMITS as L } from './live-voice-protocol';
import type { VoiceState } from './wire.generated';
import { voiceCapabilities } from '../test-live-voice';

const vid = '00000000-0000-4000-8000-000000000001';
const tid = '00000000-0000-4000-8000-000000000002';
const state: VoiceState = {
  voice_session_id: vid,
  capture_generation: 1,
  output_epoch: 1,
  capture: 'live',
  utterance: 'idle',
  agent: 'idle',
  output: 'idle',
};
const sessions: LiveVoiceSession[] = [];
afterEach(async () => {
  for (const session of sessions.splice(0)) await session.stop();
  vi.useRealTimers();
});
function playbackFrame(frame: number): Int16Array {
  return Int16Array.from({ length: L.frame_samples }, (_, index) => {
    const t = frame * L.frame_samples + index;
    return Math.round(6500 * Math.sin(t * 0.073 + 2 * Math.sin(t * 0.0031)) +
      3000 * Math.sin(t * 0.117 + Math.sin(t * 0.0013)));
  });
}
function rms(samples: Int16Array): number {
  return Math.sqrt(samples.reduce((sum, v) => sum + (v / 32768) ** 2, 0) / samples.length);
}
function harness(muted = false) {
  vi.useFakeTimers();
  let capture: ((samples: Int16Array) => void) | null = null;
  const progress: ((count: number) => void)[] = [];
  const audio: LiveVoiceAudio = {
    prepare: vi.fn(async () => undefined),
    capture: vi.fn(async (callback) => {
      capture = callback;
    }),
    stopCapture: vi.fn(() => {
      capture = null;
    }),
    play: vi.fn((_samples, callback) => {
      progress.push(callback);
    }),
    stopOutput: vi.fn(),
    close: vi.fn(),
  };
  const gateway: LiveVoiceGateway = {
    liveVoiceCapabilities: vi.fn(async () => voiceCapabilities()),
    startLiveVoice: vi.fn<LiveVoiceGateway['startLiveVoice']>(async (_sid, clientId, isMuted) => ({
      voice_session_id: vid,
      client_id: clientId,
      media_path: '/v1/sessions/s/voice/live/v/media',
      ticket: 'one-use',
      state: { ...state, capture: isMuted ? 'muted' : 'live' },
      limits: L,
      capabilities: voiceCapabilities(),
    })),
    liveVoiceSnapshot: vi.fn(async () => ({
      state,
      receipts: [
        {
          voice_session_id: vid,
          utterance_id: 1,
          idempotency_key: 'v:1',
          text: 'Hello',
          revision: 1,
          turn_id: tid,
          status: 'running' as const,
        },
      ],
    })),
    endLiveVoice: vi.fn(async () => undefined),
    liveVoiceMediaUrl: vi.fn((path) => `wss://gateway.example.com${path}`),
  };
  const sent: (string | ArrayBuffer)[] = [];
  const socket = {
    readyState: 1,
    bufferedAmount: 0,
    binaryType: 'arraybuffer',
    onopen: null,
    onmessage: null as ((event: { data: unknown }) => void) | null,
    onclose: null as (() => void) | null,
    onerror: null as (() => void) | null,
    send: vi.fn((data: string | ArrayBuffer) => sent.push(data)),
    close: vi.fn(),
  };
  const factory = vi.fn(() => socket as unknown as WebSocket);
  const views: LiveVoiceView[] = [];
  const session = new LiveVoiceSession({
    gateway,
    sid: 's',
    audio,
    muted,
    socketFactory: factory,
    changed: (view) => views.push(view),
  });
  sessions.push(session);
  const emit = (event: object) => socket.onmessage?.({ data: JSON.stringify(event) });
  const ready = () =>
    emit({
      type: 'session.ready',
      state: { ...state, capture: muted ? 'muted' : 'live' },
      capabilities: {},
      limits: {},
    });
  const frames = (count: number, value: number) => {
    for (let i = 0; i < count; i++) capture?.(new Int16Array(480).fill(value));
  };
  const controls = () =>
    sent
      .filter((item): item is string => typeof item === 'string')
      .map((text) => JSON.parse(text) as Record<string, unknown>);
  const output = (epoch = 1, frame = 0, segment = 1, samples: Int16Array = new Int16Array(480)) =>
    socket.onmessage?.({
      data: encodeVoiceFrame({
        generation: epoch,
        streamId: segment,
        sampleOffset: frame * 480,
        samples,
      }),
    });
  const commit = (epoch = 1, segment = 1, turn = tid) => {
    emit({
      type: 'utterance.admitted',
      utterance_id: 1,
      turn_id: turn,
      idempotency_key: 'v:1',
      status: 'running',
    });
    emit({
      type: 'speech.committed',
      output_epoch: epoch,
      segment_id: segment,
      turn_id: turn,
      text: 'Hello',
      source: 'final',
    });
  };
  return {
    session,
    gateway,
    audio,
    socket,
    factory,
    views,
    emit,
    ready,
    frames,
    input: (samples: Int16Array) => capture?.(samples),
    /** Microphone frames sent to the gateway, or their headers. */
    streamed: ((headers?: boolean) =>
      sent
        .filter((item): item is ArrayBuffer => item instanceof ArrayBuffer)
        .map((data) => decodeVoiceFrame(data))
        .map((frame) => (headers ? [frame.generation, frame.streamId, frame.sampleOffset] : frame.samples))) as {
      (headers: true): number[][];
      (headers?: false): Int16Array[];
    },
    /** The gateway found speech in the stream. */
    heard: (id: number) => emit({ type: 'utterance.started', utterance_id: id }),
    controls,
    output,
    commit,
    progress,
    sent,
  };
}

const cueFrames = 280 / L.frame_ms;
describe('hands-free live session', () => {
  it('plays Felt on admission and first audio only, without speech receipts', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    const samples = () => vi.mocked(h.audio.play).mock.calls.map(([pcm]) => pcm);
    expect(samples()).toHaveLength(cueFrames);
    h.output();
    h.output();
    h.commit(1, 2);
    h.output(1, 0, 2);
    expect(samples()).toHaveLength(2 * cueFrames + 2);
    for (const [index, hz] of [147, 196].entries()) {
      const frames = samples().slice(index * cueFrames, (index + 1) * cueFrames);
      const pcm = frames.flatMap((frame) => Array.from(frame));
      expect(Math.max(...pcm.map(Math.abs))).toBe(2300);
      const cycles = pcm.filter((s, i) => s > 0 && pcm[i - 1] <= 0).length;
      expect(Math.abs(cycles - hz * 0.28)).toBeLessThan(2);
    }
    for (const played of h.progress.slice(0, 2 * cueFrames)) played(L.frame_samples);
    expect(h.controls().filter((event) => event.type === 'playback.receipt')).toEqual([]);
  });

  it('drops queued speech when interrupted during Felt', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    const limit = L.output_credit_ms / L.frame_ms;
    for (let frame = 0; frame < limit; frame++) h.output(1, frame);
    h.session.interrupt();
    for (const played of h.progress.slice()) played(L.frame_samples);
    expect(h.progress).toHaveLength(limit);
    expect(h.controls().filter((event) => event.type === 'playback.receipt')).toEqual([]);
  });

  it('keeps the output muted when the gateway has no speech engine', async () => {
    const h = harness();
    const opened = await h.gateway.startLiveVoice('s', 'c', false);
    const { engines } = voiceCapabilities();
    vi.mocked(h.gateway.startLiveVoice).mockResolvedValue({
      ...opened,
      capabilities: voiceCapabilities({
        engines: { ...engines, tts: { ...engines.tts, available: false } },
      }),
    });
    await h.session.start();
    h.ready();
    h.session.setOutputMuted(false);
    expect(h.views.at(-1)).toMatchObject({ phase: 'live', speaks: false, outputMuted: true });
    expect(h.audio.capture).toHaveBeenCalled();
    expect(h.controls().filter((event) => event.type === 'output.mute')).toEqual([]);
  });

  it('keeps Felt silent with muted output', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.session.setOutputMuted(true);
    h.commit();
    expect(h.audio.play).not.toHaveBeenCalled();
  });

  it('fits a full speech burst behind Felt without exceeding device credit', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    const limit = L.output_credit_ms / L.frame_ms;
    for (let frame = 0; frame < limit; frame++) h.output(1, frame);
    expect(h.progress).toHaveLength(limit);
    for (const played of h.progress.slice(0, 2 * cueFrames)) played(L.frame_samples);
    expect(h.progress).toHaveLength(limit + 2 * cueFrames);
    expect(h.controls().filter((event) => event.type === 'playback.receipt')).toEqual([]);
  });

  it('never flashes preparation on a fast connection', async () => {
    const h = harness();
    await h.session.start();
    expect(h.session.current().message).toBeNull();
    h.ready();
    await vi.advanceTimersByTimeAsync(2000);
    expect(h.session.current().message).toBeNull();
  });

  it('shows preparation only after 1.5 seconds and clears it on ready', async () => {
    const h = harness();
    await h.session.start();
    expect(h.session.current()).toMatchObject({ phase: 'starting' });
    await vi.advanceTimersByTimeAsync(1499);
    expect(h.session.current().message).toBeNull();
    await vi.advanceTimersByTimeAsync(1);
    expect(h.session.current().message).toMatch(/Preparing the local speech model/);
    h.ready();
    expect(h.session.current()).toMatchObject({ phase: 'live', message: null });
  });

  it('keeps native output playing through repeated muted states', async () => {
    const h = harness(true);
    Object.assign(h.audio, { captureRestartsOutput: true });
    await h.session.start();
    h.ready();
    h.commit();
    h.output();
    const stops = vi.mocked(h.audio.stopOutput).mock.calls.length;
    h.emit({
      type: 'session.state',
      state: { ...state, capture: 'muted', output: 'playing' },
    });
    expect(h.audio.stopOutput).toHaveBeenCalledTimes(stops);
    expect(h.controls().filter((event) => event.type === 'output.interrupt')).toEqual([]);
    h.progress.at(-1)!(480);
    expect(h.controls().at(-1)).toMatchObject({ type: 'playback.receipt', played: 480 });
    expect(h.audio.capture).not.toHaveBeenCalled();
  });

  it('invalidates native output before mute releases the microphone', async () => {
    const h = harness();
    Object.assign(h.audio, { captureRestartsOutput: true });
    await h.session.start();
    h.ready();
    h.commit();
    h.output();
    h.session.setMuted(true);
    expect(h.controls().slice(-2)).toEqual([
      { type: 'output.interrupt', output_epoch: 1, reason: 'stop_speech' },
      { type: 'capture.mute', muted: true },
    ]);
    const outputStop = vi.mocked(h.audio.stopOutput).mock.invocationCallOrder.at(-1)!;
    const captureStop = vi.mocked(h.audio.stopCapture).mock.invocationCallOrder.at(-1)!;
    expect(outputStop).toBeLessThan(captureStop);
    const receipts = h.controls().filter((event) => event.type === 'playback.receipt');
    h.progress.at(-1)!(480);
    expect(h.controls().filter((event) => event.type === 'playback.receipt')).toEqual(receipts);
  });

  it('invalidates native output when an acknowledged unmute restarts capture', async () => {
    const h = harness(true);
    Object.assign(h.audio, { captureRestartsOutput: true });
    await h.session.start();
    h.ready();
    h.commit();
    h.output();
    h.session.setMuted(false);
    expect(h.audio.capture).not.toHaveBeenCalled();
    expect(h.controls().filter((event) => event.type === 'output.interrupt')).toEqual([]);
    h.emit({ type: 'session.state', state: { ...state, capture_generation: 2 } });
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    expect(h.controls().at(-1)).toEqual({
      type: 'output.interrupt', output_epoch: 1, reason: 'stop_speech',
    });
    const outputStop = vi.mocked(h.audio.stopOutput).mock.invocationCallOrder.at(-1)!;
    const captureStart = vi.mocked(h.audio.capture).mock.invocationCallOrder.at(-1)!;
    expect(outputStop).toBeLessThan(captureStart);
  });

  it('invalidates native output before overflow releases the microphone', async () => {
    const h = harness();
    Object.assign(h.audio, { captureRestartsOutput: true });
    await h.session.start();
    h.ready();
    h.commit();
    h.output();
    h.emit({
      type: 'error', code: 'input_overflow', message: 'Input paused.', fatal: false,
    });
    expect(h.views.at(-1)?.muted).toBe(true);
    expect(h.controls().at(-1)).toEqual({
      type: 'output.interrupt', output_epoch: 1, reason: 'stop_speech',
    });
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    const outputStop = vi.mocked(h.audio.stopOutput).mock.invocationCallOrder.at(-1)!;
    const captureStop = vi.mocked(h.audio.stopCapture).mock.invocationCallOrder.at(-1)!;
    expect(outputStop).toBeLessThan(captureStop);
  });

  it('keeps input overflow muted until explicit unmute without stopping output', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    h.output();
    const stops = vi.mocked(h.audio.stopOutput).mock.calls.length;
    h.emit({
      type: 'error',
      code: 'input_overflow',
      message: 'Input paused. Unmute to retry.',
      fatal: false,
    });
    h.emit({
      type: 'session.state',
      state: {
        ...state,
        capture: 'muted',
        capture_generation: 2,
        utterance: 'rejected',
      },
    });
    expect(h.views.at(-1)?.muted).toBe(true);
    expect(h.views.at(-1)?.phase).toBe('live');
    expect(h.controls().filter((e) => e.type === 'capture.mute')).toEqual([]);
    expect(h.audio.stopOutput).toHaveBeenCalledTimes(stops);
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    expect(h.views.at(-1)?.message).toBe('Input paused. Unmute to retry.');
    h.session.setMuted(false);
    expect(h.views.at(-1)?.message).toBeNull();
    expect(h.controls().at(-1)).toEqual({ type: 'capture.mute', muted: false });
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    h.emit({
      type: 'session.state',
      state: { ...state, capture_generation: 3 },
    });
    expect(h.audio.capture).toHaveBeenCalledTimes(2);
  });

  it('resolves only explicitly rejected utterances without replaying them', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    for (let id = 1; id <= 3; id++) h.heard(id);
    h.emit({
      type: 'utterance.rejected',
      utterance_id: 2,
      reason: 'input_overflow',
    });
    expect(h.views.at(-1)?.message).toContain('not admitted');
    expect(h.views.at(-1)?.phase).toBe('live');
    const sent = h.sent.length;
    await h.session.stop();
    expect(h.views.at(-1)?.reconciled).toBe(false);
    expect(h.sent).toHaveLength(sent + 1);
  });
  it('clears uncertainty after rejection while retaining an admitted task', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    for (let id = 1; id <= 2; id++) h.heard(id);
    h.emit({
      type: 'utterance.rejected',
      utterance_id: 2,
      reason: 'input_overflow',
    });
    await h.session.stop();
    expect(h.views.at(-1)?.reconciled).toBe(true);
    expect(h.views.at(-1)?.receipts).toHaveLength(1);
  });
  it('clears an old notice when a later request is admitted', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.emit({ type: 'error', code: 'admission_rejected', message: 'Not admitted.', fatal: false });
    expect(h.views.at(-1)?.message).toBe('Not admitted.');
    h.emit({
      type: 'utterance.admitted',
      utterance_id: 1,
      turn_id: tid,
      idempotency_key: 'v:1',
      status: 'running',
    });
    expect(h.views.at(-1)?.message).toBeNull();
  });
  it('ends without a warning after speech that held no words', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    for (let id = 1; id <= 2; id++) h.heard(id);
    h.emit({ type: 'utterance.rejected', utterance_id: 2, reason: 'no_speech' });
    expect(h.views.at(-1)?.message).toBeNull();
    await h.session.stop();
    expect(h.views.at(-1)).toMatchObject({ phase: 'closed', reconciled: true, message: null });
  });
  it('asks again when the speech provider fails, and keeps the session', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.heard(1);
    h.emit({ type: 'utterance.rejected', utterance_id: 1, reason: 'transcription_failed' });
    expect(h.views.at(-1)?.message).toBe('The speech provider did not answer. Say that again.');
    expect(h.views.at(-1)?.phase).not.toBe('closed');
  });
  it('keeps a missing ended utterance uncertain when only an older receipt survives', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    for (let id = 1; id <= 2; id++) h.heard(id);
    const sent = h.sent.length;
    await h.session.stop();
    expect(h.views.at(-1)?.reconciled).toBe(false);
    expect(h.views.at(-1)?.receipts).toHaveLength(1);
    expect(h.sent).toHaveLength(sent + 1);
  });
  it.each(['stop speaking', 'end voice mode'])(
    'does not require admission for confirmed spoken control %s',
    async (text) => {
      const h = harness();
      await h.session.start();
      h.ready();
      h.heard(1);
      h.emit({
        type: 'transcript',
        utterance_id: 1,
        revision: 1,
        text,
        final: true,
      });
      vi.mocked(h.gateway.liveVoiceSnapshot).mockResolvedValue({
        state,
        receipts: [],
      });
      await h.session.stop();
      expect(h.views.at(-1)?.reconciled).toBe(true);
      expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
    },
  );
  it('does not treat partial control text or an uncorrelated outcome as reconciliation', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.heard(1);
    h.emit({
      type: 'transcript',
      utterance_id: 1,
      revision: 1,
      text: 'end voice mode',
      final: false,
    });
    h.emit({
      type: 'task.cancellation',
      status: 'requested',
      message: 'Cancellation was requested.',
    });
    vi.mocked(h.gateway.liveVoiceSnapshot).mockResolvedValue({
      state,
      receipts: [],
    });
    await h.session.stop();
    expect(h.views.at(-1)?.reconciled).toBe(false);
  });
  it('keeps a confirmed admission resolved when a recovered snapshot omits it', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.heard(1);
    h.emit({
      type: 'utterance.admitted',
      utterance_id: 1,
      turn_id: tid,
      idempotency_key: 'v:1',
      status: 'running',
    });
    vi.mocked(h.gateway.liveVoiceSnapshot).mockResolvedValue({
      state,
      receipts: [],
    });
    await h.session.stop();
    expect(h.views.at(-1)?.reconciled).toBe(true);
  });
  it('rejects a recovered receipt from a different voice session', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.heard(1);
    const snapshot = await h.gateway.liveVoiceSnapshot('s', vid);
    vi.mocked(h.gateway.liveVoiceSnapshot).mockResolvedValue({
      state,
      receipts: snapshot.receipts.map((receipt) => ({
        ...receipt,
        voice_session_id: 'other',
      })),
    });
    await h.session.stop();
    expect(h.views.at(-1)?.reconciled).toBe(false);
  });
  it('does not expect admission for capture that never ended', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.frames(6, 3000);
    vi.mocked(h.gateway.liveVoiceSnapshot).mockResolvedValue({
      state,
      receipts: [],
    });
    await h.session.stop();
    expect(h.views.at(-1)?.reconciled).toBe(true);
  });
  it('displays a cancellation outcome without acting or retrying', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    const before = h.sent.length;
    h.emit({
      type: 'task.cancellation',
      status: 'requested',
      message: 'Use task controls to choose a task.',
      turn_id: tid,
    });
    expect(h.views.at(-1)).toMatchObject({
      message: 'Use task controls to choose a task.',
      turnId: null,
      phase: 'live',
    });
    expect(h.sent).toHaveLength(before);
    expect(h.gateway.startLiveVoice).toHaveBeenCalledTimes(1);
  });
  it('keeps pending input independent of capture and output without answering forms', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    const before = h.sent.length;
    h.emit({
      type: 'session.state',
      state: { ...state, agent: 'waiting_for_input', output: 'playing' },
    });
    expect(h.views.at(-1)?.state).toMatchObject({
      capture: 'live',
      agent: 'waiting_for_input',
      output: 'playing',
    });
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    expect(h.sent).toHaveLength(before);
    h.emit({
      type: 'task.cancellation',
      status: 'requested',
      message: 'Approval is mentioned in a message.',
    });
    expect(h.views.at(-1)?.state?.agent).toBe('waiting_for_input');
    expect(h.sent).toHaveLength(before);
  });
  it('captures ten automatic turns without reopening the microphone or submitting partial text', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    expect(h.factory).toHaveBeenCalledWith(expect.not.stringContaining('one-use'), [
      'vis-voice.v1',
      'vis-ticket.one-use',
    ]);
    for (let turn = 1; turn <= 10; turn++) {
      h.heard(turn);
      h.frames(12, 3000);
      h.emit({
        type: 'transcript',
        utterance_id: turn,
        revision: 1,
        text: 'provisional',
        final: false,
      });
      h.emit({
        type: 'output.interrupted',
        output_epoch: turn + 1,
        abort: 'acknowledged',
      });
      h.frames(Math.ceil(L.endpoint_silence_ms / L.frame_ms), 0);
      h.emit({
        type: 'session.state',
        state: { ...state, output_epoch: turn + 1, agent: 'running' },
      });
      h.commit(turn + 1, turn, tid.slice(0, -2) + String(turn).padStart(2, '0'));
      h.output(turn + 1, 0, turn);
      h.output(turn + 1, 1, turn);
      h.progress.at(-2)!(480);
      h.progress.at(-1)!(480);
      h.emit({
        type: 'output.finished',
        output_epoch: turn + 1,
        segment_id: turn,
        sample_count: 960,
      });
    }
    expect(h.audio.play).toHaveBeenCalledTimes(10 * (2 * cueFrames + 2));
    expect(h.controls().filter((event) => String(event.type).startsWith('utterance'))).toEqual([]);
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
    expect(h.gateway.startLiveVoice).toHaveBeenCalledTimes(1);
  });
  it('does not admit delayed rendered playback as a new voice request', async () => {
    // Regression: speaker playback was captured as a new request on the phone.
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    const reference: Int16Array[] = [];
    for (let frame = 0; frame < 24; frame++) {
      const samples = playbackFrame(frame);
      reference.push(samples);
      h.output(1, frame, 1, samples);
      h.progress.at(-1)!(samples.length);
      await vi.advanceTimersByTimeAsync(L.frame_ms);
      h.input(frame < 2 ? new Int16Array(L.frame_samples) :
        reference[frame - 2].map((sample) => Math.round(sample * 0.45)));
    }
    expect(h.controls().filter((event) => event.type === 'output.interrupt')).toEqual([]);
    expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
  });
  it.each([1, 8])('keeps input when playback confirmation trails capture by %s frames', async (batch) => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    const callbacks: ((count: number) => void)[] = [];
    for (let frame = 0; frame < 24; frame++) {
      const samples = playbackFrame(frame);
      h.output(1, frame, 1, samples);
      callbacks.push(h.progress.at(-1)!);
      await vi.advanceTimersByTimeAsync(L.frame_ms);
      h.input(samples.map((sample) => Math.round(sample * 0.45)));
      if ((frame + 1) % batch === 0)
        for (const played of callbacks.splice(0)) played(L.frame_samples);
    }
    // Unconfirmed playback is not echo: the gateway gets the input and decides.
    expect(h.streamed().some((frame) => rms(frame) > 0.015)).toBe(true);
    expect(h.controls().some((event) => event.type === 'output.interrupt')).toBe(false);
    expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
  });
  it('keeps quiet human speech over echo for the gateway without cancelling the task', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    for (let frame = 0; frame < 24; frame++) {
      const samples = playbackFrame(frame);
      h.output(1, frame, 1, samples);
      h.progress.at(-1)!(L.frame_samples);
      await vi.advanceTimersByTimeAsync(L.frame_ms);
      h.input(samples.map((sample, index) => {
        const t = frame * L.frame_samples + index;
        const human = frame < 12 ? 0 : 0.016 * 32768 * Math.SQRT2 *
          Math.sin(t * 0.047 + 0.7 * Math.sin(t * 0.001));
        return Math.round(0.45 * sample + human);
      }));
    }
    expect(h.streamed().slice(-6).every((frame) => rms(frame) > 0.01)).toBe(true);
    expect(h.controls().some((event) => event.type === 'output.interrupt')).toBe(false);
    expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
  });
  it('streams the microphone without pauses and restarts the offset with each capture', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.frames(3, 0);
    h.frames(3, 3000);
    h.frames(3, 0);
    expect(h.streamed(true)).toEqual(
      Array.from({ length: 9 }, (_, i) => [1, 0, i * L.frame_samples]),
    );
    h.session.setMuted(true);
    h.session.setMuted(false);
    h.emit({ type: 'session.state', state: { ...state, capture_generation: 2 } });
    h.frames(2, 0);
    expect(h.streamed(true).slice(-2)).toEqual([
      [2, 0, 0],
      [2, 0, L.frame_samples],
    ]);
    expect(h.controls().filter((event) => String(event.type).startsWith('utterance'))).toEqual([]);
  });
  it('stops output when the gateway hears speech over it and rejects stale PCM', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    h.output();
    expect(h.audio.play).toHaveBeenCalledTimes(2 * cueFrames + 1);
    const stops = vi.mocked(h.audio.stopOutput).mock.calls.length;
    h.heard(2);
    h.emit({ type: 'output.interrupted', output_epoch: 2, abort: 'requested' });
    h.emit({ type: 'session.state', state: { ...state, output_epoch: 2, utterance: 'open' } });
    expect(vi.mocked(h.audio.stopOutput).mock.calls.length).toBeGreaterThan(stops);
    expect(h.session.current()).toMatchObject({ transcript: '', final: false });
    h.output();
    expect(h.audio.play).toHaveBeenCalledTimes(2 * cueFrames + 1);
    h.commit(2, 2);
    h.output(2, 0, 2);
    expect(h.audio.play).toHaveBeenCalledTimes(2 * cueFrames + 2);
    expect(h.controls().some((event) => event.type === 'output.interrupt')).toBe(false);
  });
  it('reports only played samples and ignores duplicate frames', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    h.output();
    h.output();
    expect(h.audio.play).toHaveBeenCalledTimes(2 * cueFrames + 1);
    expect(h.controls().filter((event) => event.type === 'playback.receipt')).toEqual([]);
    h.progress.at(-1)!(240);
    expect(h.controls().at(-1)).toEqual({
      type: 'playback.receipt',
      output_epoch: 1,
      segment_id: 1,
      played: 240,
    });
    h.session.interrupt();
    h.progress.at(-1)!(480);
    expect(
      h
        .controls()
        .filter((event) => event.type === 'playback.receipt')
        .at(-1),
    ).toMatchObject({ played: 240 });
  });
  it('fails closed on out-of-order or uncommitted output', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.output();
    expect(h.views.at(-1)?.phase).toBe('error');
    expect(h.audio.play).not.toHaveBeenCalled();
    const other = harness();
    await other.session.start();
    other.ready();
    other.commit();
    other.output(1, 2);
    expect(other.views.at(-1)?.phase).toBe('error');
  });
  it('bounds the unsent socket queue instead of silently replaying audio', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.socket.bufferedAmount = 200_000;
    h.frames(6, 3000);
    expect(h.views.at(-1)?.phase).toBe('error');
    expect(h.audio.close).toHaveBeenCalled();
    expect(h.sent.filter((value) => value instanceof ArrayBuffer)).toHaveLength(0);
  });
  it('does not open the microphone during a muted startup or a stale unmute state', async () => {
    const h = harness(true);
    await h.session.start();
    h.ready();
    expect(h.audio.capture).not.toHaveBeenCalled();
    h.session.setMuted(false);
    h.emit({ type: 'session.state', state });
    expect(h.audio.capture).not.toHaveBeenCalled();
    h.emit({
      type: 'session.state',
      state: { ...state, capture_generation: 2 },
    });
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    h.session.setMuted(true);
    h.frames(6, 3000);
    expect(h.controls().some((event) => event.type === 'utterance.start')).toBe(false);
  });
  it('honors mute during startup and never replays after disconnect', async () => {
    const h = harness();
    await h.session.start();
    h.session.setMuted(true);
    h.ready();
    expect(h.audio.capture).not.toHaveBeenCalled();
    h.socket.onclose?.();
    await Promise.resolve();
    await Promise.resolve();
    expect(h.audio.close).toHaveBeenCalled();
    expect(h.gateway.liveVoiceSnapshot).toHaveBeenCalledWith('s', vid);
    expect(h.views.at(-1)).toMatchObject({
      muted: true,
      reconciled: true,
      receipts: [expect.objectContaining({ turn_id: tid })],
    });
    await vi.advanceTimersByTimeAsync(30_000);
    expect(h.gateway.startLiveVoice).toHaveBeenCalledTimes(1);
  });
  it('keeps cancellation on the running voice task after queued steering', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    const queued = '00000000-0000-4000-8000-000000000003';
    h.emit({
      type: 'utterance.admitted',
      utterance_id: 2,
      turn_id: queued,
      idempotency_key: 'v:2',
      status: 'queued',
    });
    h.emit({ type: 'session.state', state: { ...state, agent: 'running', running_turn_id: tid } });
    expect(cancellableVoiceTurn(h.session.current())).toBe(tid);
    h.session.cancelTask(queued);
    h.session.cancelTask(tid);
    expect(h.controls().filter((event) => event.type === 'task.cancel')).toEqual([
      { type: 'task.cancel', turn_id: tid },
    ]);
  });
  it.each(['queued', 'cancelling', ])(
    'rejects stale cancellation when the agent is %s',
    async (agent) => {
      const h = harness();
      await h.session.start();
      h.ready();
      h.commit();
      h.emit({ type: 'session.state', state: { ...state, agent: 'running', running_turn_id: tid } });
      h.emit({ type: 'session.state', state: { ...state, agent } });
      h.session.cancelTask(tid);
      expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
      expect(cancellableVoiceTurn(h.session.current())).toBeNull();
    },
  );
  it('never targets queued speech steering a text task', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.emit({
      type: 'utterance.admitted',
      utterance_id: 1,
      turn_id: tid,
      idempotency_key: 'v:1',
      status: 'queued',
    });
    expect(cancellableVoiceTurn(h.session.current())).toBeNull();
    h.session.cancelTask(tid);
    expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
    h.emit({ type: 'session.state', state: { ...state, agent: 'running' } });
    expect(cancellableVoiceTurn(h.session.current())).toBeNull();
  });
  it('allows cancellation once the gateway promotes a queued voice task', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.emit({ type: 'session.state', state: { ...state, agent: 'queued' } });
    h.emit({ type: 'session.state', state: { ...state, agent: 'running', running_turn_id: tid } });
    h.session.cancelTask(tid);
    expect(h.controls()).toContainEqual({ type: 'task.cancel', turn_id: tid });
  });
  it('ending mode or stopping speech never cancels work; explicit cancel is ownership guarded', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.commit();
    h.emit({ type: 'session.state', state: { ...state, agent: 'running', running_turn_id: tid } });
    h.session.interrupt();
    h.session.cancelTask('other');
    expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
    h.session.cancelTask(tid);
    expect(h.controls().filter((event) => event.type === 'task.cancel')).toEqual([
      { type: 'task.cancel', turn_id: tid },
    ]);
    await h.session.stop();
    expect(h.controls().filter((event) => event.type === 'task.cancel')).toHaveLength(1);
    expect(h.gateway.endLiveVoice).toHaveBeenCalledWith('s', vid);
  });
  it('obeys controls from outside the app and reports each state for display', async () => {
    const h = harness();
    let control!: (control: LiveVoiceControl) => void;
    const present = vi.fn();
    Object.assign(h.audio, {
      remote: (handler: (control: LiveVoiceControl) => void) => { control = handler; },
      present,
    });
    await h.session.start();
    expect(present).toHaveBeenLastCalledWith(
      { state: 'connecting', muted: false, speaking: false, task: null });
    h.ready();
    h.commit();
    h.emit({ type: 'session.state', state: { ...state, agent: 'running', output: 'playing' } });
    expect(present).toHaveBeenLastCalledWith(
      { state: 'speaking', muted: false, speaking: true, task: 'running' });
    control('stop_speech');
    expect(h.controls().at(-1)).toMatchObject({ type: 'output.interrupt', reason: 'stop_speech' });
    control('mute');
    expect(h.controls().at(-1)).toEqual({ type: 'capture.mute', muted: true });
    expect(h.audio.stopCapture).toHaveBeenCalled();
    expect(present).toHaveBeenLastCalledWith(expect.objectContaining({ state: 'muted', muted: true }));
    control('unmute');
    expect(h.controls().at(-1)).toEqual({ type: 'capture.mute', muted: false });
    h.emit({ type: 'session.state', state: { ...state, agent: 'waiting_for_input' } });
    expect(present).toHaveBeenLastCalledWith(
      { state: 'waiting', muted: false, speaking: false, task: null });
    const shown = present.mock.calls.length;
    control('end');
    await vi.runOnlyPendingTimersAsync();
    expect(h.views.at(-1)).toMatchObject({ phase: 'closed' });
    expect(h.gateway.endLiveVoice).toHaveBeenCalledWith('s', vid);
    expect(h.controls().some((event) => event.type === 'task.cancel')).toBe(false);
    expect(present).toHaveBeenCalledTimes(shown);
  });
  it('lets the gateway end the open utterance at a mute, so that the speech before it counts', async () => {
    const h = harness();
    await h.session.start();
    h.ready();
    h.heard(1);
    h.frames(6, 3000);
    h.session.setMuted(true);
    expect(h.controls().at(-1)).toEqual({ type: 'capture.mute', muted: true });
    expect(h.controls().filter((event) => String(event.type).startsWith('utterance'))).toEqual([]);
  });
  it('does not substitute device speech when local engines are unavailable', async () => {
    const h = harness();
    vi.mocked(h.gateway.liveVoiceCapabilities).mockResolvedValue(
      voiceCapabilities({ available: false, reason: 'Local engines missing.' }),
    );
    await h.session.start();
    expect(h.gateway.startLiveVoice).not.toHaveBeenCalled();
    expect(h.audio.capture).not.toHaveBeenCalled();
    expect(h.views.at(-1)).toMatchObject({
      phase: 'error',
      message: 'Local engines missing.',
    });
  });
  it('keeps loading alive with heartbeat acknowledgements and closes a silent lease', async () => {
    const h = harness();
    await h.session.start();
    for (let i = 0; i < 5; i++) {
      await vi.advanceTimersByTimeAsync(5000);
      h.emit({ type: 'session.state', state });
    }
    expect(h.audio.capture).not.toHaveBeenCalled();
    h.ready();
    expect(h.audio.capture).toHaveBeenCalledTimes(1);
    await vi.advanceTimersByTimeAsync(15000);
    expect(h.audio.close).toHaveBeenCalled();
    expect(h.views.at(-1)?.message).toMatch(/lease expired/);
  });
  it('cleans up an HTTP start that completes after the user ends mode', async () => {
    const h = harness();
    const result = await h.gateway.startLiveVoice('s', 'c', false);
    let resolve!: (value: typeof result) => void;
    vi.mocked(h.gateway.startLiveVoice).mockReturnValue(
      new Promise((done) => {
        resolve = done;
      }),
    );
    const pending = h.session.start();
    await Promise.resolve();
    await Promise.resolve();
    await h.session.stop();
    resolve(result);
    await pending;
    expect(h.factory).not.toHaveBeenCalled();
    expect(h.gateway.endLiveVoice).toHaveBeenCalledWith('s', vid);
  });
});
