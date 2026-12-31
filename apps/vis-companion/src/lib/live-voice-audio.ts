import { Capacitor } from '@capacitor/core';
import { speechOutput } from './speech';
import { microphonePermission } from './voice';
import { NativeLiveVoiceAudio } from './live-voice-native-audio';
import captureWorkletUrl from './live-voice-worklet?worker&url';
import { LIVE_VOICE_LIMITS as L } from './live-voice-protocol';

/** A control from outside the app, such as a lock screen. */
export const LIVE_VOICE_CONTROLS = ['mute', 'unmute', 'stop_speech', 'end'] as const;
export type LiveVoiceControl = (typeof LIVE_VOICE_CONTROLS)[number];
/** What a surface outside the app shows. It holds no transcript and no session name. */
export type LiveVoiceStatus = {
  state: 'connecting' | 'listening' | 'speaking' | 'muted' | 'waiting';
  muted: boolean;
  speaking: boolean;
  task: 'running' | 'queued' | 'cancelling' | null;
};

export interface LiveVoiceAudio {
  readonly captureRestartsOutput?: boolean;
  readonly outputReferenceStartMs?: number;
  /** Receive controls from outside the app. Absent where the platform has none. */
  remote?(onControl: (control: LiveVoiceControl) => void): void;
  /** Show the state outside the app. */
  present?(status: LiveVoiceStatus): void;
  prepare(onFailure: (message: string) => void): Promise<void>;
  capture(onFrame: (samples: Int16Array) => void): Promise<void>;
  stopCapture(): void;
  play(samples: Int16Array, onPlayed: (count: number) => void): void;
  stopOutput(): void;
  close(): void;
}
export function liveVoiceNeedsVerification(): boolean {
  return Capacitor.isNativePlatform();
}

export function createLiveVoiceAudio(allowUnverifiedMobileAudio = false): LiveVoiceAudio {
  return Capacitor.isNativePlatform()
    ? new NativeLiveVoiceAudio(allowUnverifiedMobileAudio)
    : new BrowserLiveVoiceAudio();
}

export function liveVoiceDeviceReason(): string | null {
  if (Capacitor.isNativePlatform()) {
    if (!['ios', 'android'].includes(Capacitor.getPlatform()))
      return 'This native platform does not support hands-free voice.';
    return Capacitor.isPluginAvailable('LiveVoice')
      ? null
      : 'Install an app build with native hands-free audio support.';
  }
  if (
    /Android|iPhone|iPad|iPod/i.test(navigator.userAgent) ||
    (/Mac/.test(navigator.userAgent) && navigator.maxTouchPoints > 1)
  ) {
    return 'Use the iOS or Android app to test mobile hands-free voice.';
  }
  if (
    !globalThis.isSecureContext ||
    !navigator.mediaDevices?.getUserMedia ||
    typeof AudioContext === 'undefined' ||
    typeof AudioWorkletNode === 'undefined'
  ) {
    return 'Hands-free voice needs a secure desktop browser with AudioWorklet support.';
  }
  return null;
}

const LAG_MS = 1000;
const LAG_WINDOW_FRAMES = 100;

/** Delayed frames can catch up. Measure the minimum lag across a whole window. */
export class CaptureClock {
  private start: { wall: number; audio: number; samples: number } | null = null;
  private frames = 0;
  private samples = 0;
  private smallestGap = Infinity;

  frame(count: number, audioTime: number, now = performance.now()) {
    this.samples += count;
    this.start ??= { wall: now, audio: audioTime, samples: this.samples };
    const elapsedMs = now - this.start.wall;
    const deliveredMs = ((this.samples - this.start.samples) * 1000) / L.sample_rate;
    this.smallestGap = Math.min(this.smallestGap, elapsedMs - deliveredMs);
    if (++this.frames % LAG_WINDOW_FRAMES) return null;
    const lag = this.smallestGap;
    this.smallestGap = Infinity;
    if (lag < LAG_MS) return null;
    return {
      lagMs: Math.round(lag),
      audioClockMs: Math.round((audioTime - this.start.audio) * 1000),
      deliveredMs: Math.round(deliveredMs),
      elapsedMs: Math.round(elapsedMs),
    };
  }
}

type PlayingFrame = {
  node: AudioBufferSourceNode;
  start: number;
  count: number;
  reported: number;
  onPlayed: (count: number) => void;
};

/** Local media only. This class has no device TTS or network fallback. */
export class BrowserLiveVoiceAudio implements LiveVoiceAudio {
  private context: AudioContext | null = null;
  /** The microphone has its own context: a short output buffer drops microphone blocks on a busy machine. */
  private captureContext: AudioContext | null = null;
  private contextOriginMs = 0;
  private releaseOutput: (() => void) | null = null;
  private onFailure: ((message: string) => void) | null = null;
  private stream: MediaStream | null = null;
  private source: MediaStreamAudioSourceNode | null = null;
  private captureNode: AudioWorkletNode | null = null;
  private captureRun = 0;
  private playing: PlayingFrame[] = [];
  private nextStart = 0;
  private outputRun = 0;
  private timer: ReturnType<typeof setInterval> | null = null;
  private disposeListeners: (() => void) | null = null;

  async prepare(onFailure: (message: string) => void): Promise<void> {
    if (Capacitor.isNativePlatform()) throw new Error('Use native audio in the mobile app.');
    const reason = liveVoiceDeviceReason();
    if (reason) throw new Error(reason);
    this.releaseOutput = speechOutput.reserveLiveOutput();
    const captureContext = new AudioContext({ latencyHint: 'playback' });
    this.captureContext = captureContext;
    const context = new AudioContext({ latencyHint: 'interactive' });
    this.context = context;
    this.onFailure = onFailure;
    // Resume inside the request. The permission prompt can outlast it.
    const resumed = Promise.all([context.resume(), captureContext.resume()]);
    // Get permission before connecting to the gateway.
    if ((await microphonePermission())?.state !== 'granted') {
      const probe = await navigator.mediaDevices.getUserMedia({ audio: true });
      probe.getTracks().forEach((track) => track.stop());
    }
    if (this.context !== context) throw new Error('Voice start was cancelled.');
    // A visible window can lose focus and unrelated devices can come and go.
    // The active track reports disconnection through its own ended event.
    const hiddenMessage = 'Voice stopped because the page was hidden.';
    if (document.hidden) throw new Error(hiddenMessage);
    const hidden = () => {
      if (document.hidden) onFailure(hiddenMessage);
    };
    const stateChanged = () => {
      if ((context.state !== 'running' || captureContext.state !== 'running') && this.context === context)
        onFailure('Audio was interrupted.');
    };
    document.addEventListener('visibilitychange', hidden);
    this.disposeListeners = () => {
      document.removeEventListener('visibilitychange', hidden);
      context.removeEventListener('statechange', stateChanged);
      captureContext.removeEventListener('statechange', stateChanged);
    };
    await resumed;
    this.contextOriginMs = performance.now() - context.currentTime * 1000;
    await captureContext.audioWorklet.addModule(captureWorkletUrl);
    if (this.context !== context) throw new Error('Voice start was cancelled.');
    if (context.state !== 'running' || captureContext.state !== 'running') throw new Error('The audio context is not running.');
    context.addEventListener('statechange', stateChanged);
    captureContext.addEventListener('statechange', stateChanged);
  }

  async capture(onFrame: (samples: Int16Array) => void): Promise<void> {
    this.stopCapture();
    const run = this.captureRun;
    const context = this.captureContext;
    if (!context) throw new Error('Voice audio is closed.');
    const stream = await navigator.mediaDevices.getUserMedia({
      audio: {
        channelCount: 1,
        echoCancellation: true,
        noiseSuppression: true,
        autoGainControl: true,
      },
    });
    if (run !== this.captureRun || context !== this.captureContext) {
      stream.getTracks().forEach((track) => track.stop());
      return;
    }
    const tracks = stream.getTracks();
    let echoCancellation = false;
    try {
      echoCancellation =
        tracks.length > 0 &&
        tracks.every((track) => track.getSettings?.().echoCancellation === true);
    } catch {
      /* Missing settings are not proof of echo cancellation. */
    }
    if (!echoCancellation) {
      tracks.forEach((track) => track.stop());
      throw new Error(
        'Hands-free voice requires verified echo cancellation. Use dictation or text instead.',
      );
    }
    // A true setting confirms the capability, not acoustic performance.
    this.stream = stream;
    stream.getTracks().forEach((track) =>
      track.addEventListener(
        'ended',
        () => {
          if (this.stream === stream) this.onFailure?.('The microphone disconnected.');
        },
        { once: true },
      ),
    );
    const node = new AudioWorkletNode(context, 'vis-live-voice-capture', {
      numberOfInputs: 1,
      numberOfOutputs: 1,
      outputChannelCount: [1],
    });
    this.captureNode = node;
    node.onprocessorerror = () => {
      if (run !== this.captureRun || this.captureNode !== node) return;
      this.onFailure?.('The microphone processor stopped.');
    };
    // A diagnosis for development only. A release does not measure.
    let clock = import.meta.env.DEV ? new CaptureClock() : null;
    node.port.onmessage = (event: MessageEvent<Int16Array | { error: string }>) => {
      if (run !== this.captureRun || this.captureNode !== node) return;
      if (!(event.data instanceof Int16Array)) {
        this.onFailure?.(event.data.error);
        return;
      }
      node.port.postMessage({ type: 'ack' });
      const count = event.data.length;
      onFrame(event.data);
      const timing = clock?.frame(count, context.currentTime);
      if (!timing || run !== this.captureRun) return;
      clock = null;
      console.debug('Voice capture lag', timing);
    };
    this.source = context.createMediaStreamSource(stream);
    this.source.connect(node);
    node.connect(context.destination);
  }

  stopCapture(): void {
    this.captureRun++;
    if (this.captureNode) {
      this.captureNode.onprocessorerror = null;
      this.captureNode.port.onmessage = null;
      this.captureNode.port.postMessage({ type: 'stop' });
      this.captureNode.port.close();
      this.captureNode.disconnect();
      this.captureNode = null;
    }
    this.source?.disconnect();
    this.source = null;
    const stream = this.stream;
    this.stream = null;
    stream?.getTracks().forEach((track) => track.stop());
  }

  get outputReferenceStartMs(): number | undefined {
    const context = this.context;
    if (!context) return undefined;
    return this.contextOriginMs + 1000 * (
      Math.max(this.nextStart, context.currentTime + 0.12) +
      (context.baseLatency || 0) + (context.outputLatency || 0)
    );
  }

  play(samples: Int16Array, onPlayed: (count: number) => void): void {
    const context = this.context;
    if (!context || context.state !== 'running') throw new Error('Voice output is unavailable.');
    if (
      this.playing.reduce((total, frame) => total + frame.count - frame.reported, samples.length) >
      (L.sample_rate * L.output_credit_ms) / 1000
    )
      throw new Error('Voice output exceeded its credit.');
    const buffer = context.createBuffer(1, samples.length, L.sample_rate);
    const channel = buffer.getChannelData(0);
    for (let i = 0; i < samples.length; i++) channel[i] = samples[i] / 32768;
    const node = context.createBufferSource();
    node.buffer = buffer;
    node.connect(context.destination);
    const start = Math.max(this.nextStart, context.currentTime + 0.12);
    this.nextStart = start + samples.length / L.sample_rate;
    this.playing.push({
      node,
      start,
      count: samples.length,
      reported: 0,
      onPlayed,
    });
    node.start(start);
    if (!this.timer) this.timer = setInterval(() => this.reportPlayed(), 40);
  }

  private reportPlayed(): void {
    const context = this.context;
    const run = this.outputRun;
    if (!context || context.state !== 'running') return;
    // This estimates rendered samples minus latency. It cannot prove that a person heard them.
    const cursor =
      context.currentTime - (context.baseLatency || 0) - (context.outputLatency || 0) - 0.04;
    const remaining: PlayingFrame[] = [];
    for (const frame of this.playing) {
      const count = Math.max(
        0,
        Math.min(frame.count, Math.floor((cursor - frame.start) * L.sample_rate)),
      );
      if (count > frame.reported) {
        frame.reported = count;
        frame.onPlayed(count);
      }
      if (this.context !== context || run !== this.outputRun) return;
      if (count === frame.count) frame.node.disconnect();
      else remaining.push(frame);
    }
    this.playing = remaining;
    if (!remaining.length && this.timer) {
      clearInterval(this.timer);
      this.timer = null;
    }
  }

  stopOutput(): void {
    this.reportPlayed();
    this.outputRun++;
    for (const frame of this.playing) {
      frame.node.stop();
      frame.node.disconnect();
    }
    this.playing = [];
    this.nextStart = 0;
    if (this.timer) clearInterval(this.timer);
    this.timer = null;
  }

  close(): void {
    this.stopCapture();
    this.stopOutput();
    this.disposeListeners?.();
    this.disposeListeners = null;
    const contexts = [this.context, this.captureContext];
    this.context = null;
    this.captureContext = null;
    this.onFailure = null;
    this.releaseOutput?.();
    this.releaseOutput = null;
    for (const context of contexts)
      if (context && context.state !== 'closed') void context.close().catch(() => undefined);
  }
}
