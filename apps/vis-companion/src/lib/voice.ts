import { Capacitor, registerPlugin } from '@capacitor/core';
import { desktopInvoke } from './desktop';
import type { VoiceProgress } from './types';

interface AndroidAudioRoutePlugin {
  startBluetoothMicrophone(): Promise<{ connected: boolean }>;
  stopBluetoothMicrophone(): Promise<void>;
}

const androidAudioRoute = registerPlugin<AndroidAudioRoutePlugin>('AudioRoute');

let androidBluetoothRoute: Promise<boolean> | null = null;

async function claimAndroidBluetoothMicrophone(): Promise<boolean> {
  if (!androidBluetoothRoute) {
    androidBluetoothRoute = androidAudioRoute
      .startBluetoothMicrophone()
      // A resolved call means the plugin owns (or attempted) the communication
      // route and must be paired with stop even when Android could not confirm
      // SCO before its timeout.
      .then(() => true)
      .catch(() => false);
  }
  return androidBluetoothRoute;
}

async function releaseAndroidBluetoothMicrophone(): Promise<void> {
  if (Capacitor.getPlatform() !== 'android') return;
  androidBluetoothRoute = null;
  await androidAudioRoute.stopBluetoothMicrophone().catch(() => undefined);
}

export interface WavRecording {
  stop: () => Promise<Blob>;
  cancel: () => Promise<void>;
  /**
   * Is the microphone STILL feeding this recording? False once the OS suspended
   * the audio context or released the track. Backgrounding no longer ends a
   * dictation on its own (see the audio-session note below), so the app needs a
   * way to ask, on return, whether capture actually survived the trip.
   */
  isCapturing: () => boolean;
}

export interface WavRecordingOptions {
  /** Keep the mic in its starting state until the first PCM frame is buffered. */
  waitForInput?: boolean;
  /**
   * Fired ONCE when the OS really takes the microphone away mid-recording: a
   * call arrives, another app claims the audio session, or the recording hits
   * its cap. Merely leaving the foreground is NOT one of these: the iOS target
   * declares the `audio` background mode (`ios/App/App/Info.plist`) AND every
   * dictation claims a `play-and-record` audio session (see below). Those two
   * TOGETHER are what keeps WKWebView's capture — and the graph that drains it —
   * alive while the app is backgrounded or the screen is locked. Whatever was
   * said up to the interruption is still buffered; the caller decides what to do
   * with it, but it must be told, because nothing else here ever fires again.
   */
  onInterrupted?: (reason: string) => void;
  /**
   * Resolve only after the words are in the draft. Stop returns the remaining audio.
   * `isDone`: the speaker is quiet, so `wav` has all the words up to now.
   */
  onSegment?: (wav: Blob, signal: AbortSignal, isDone?: boolean) => Promise<void>;
  /** A replaceable hypothesis. Never acknowledge or persist these samples. */
  onPreview?: (wav: Blob, signal: AbortSignal) => Promise<void>;
  /**
   * New mono PCM16 samples, as soon as the microphone gives them. Return false to get them again with
   * the next ones. Throw to use `onPreview` instead. The WAV keeps every sample either way.
   * `offset` counts from the start of the recording.
   */
  onStream?: (pcm: Int16Array, offset: number) => boolean;
  onPending?: (wav: Blob) => Promise<void>;
  /**
   * The microphone opens before the speaker asks for a recording. Until this resolves, only the last
   * second stays in memory and no callback gets audio. Then the recording starts with that second.
   */
  start?: Promise<void>;
}

/** The audio before the start that a recording keeps. */
const PRE_ROLL_SECONDS = 1;

// Bound resident audio when offline, not the length of a working dictation.
const MAX_BUFFERED_SECONDS = 900;

// People tap stop while the last word still sounds, and iOS and Bluetooth inputs deliver it
// late. A recording keeps capturing this long after the tap.
const STOP_TAIL_MS = 1000;

// A built-in microphone may end the tail earlier, once this much audio in a row was quiet. No gap
// inside a word is that long.
const STOP_QUIET_MS = 400;

// Sound needs up to about 100 ms to reach the page, and a word can start softly. This much audio
// shows that nobody spoke at the tap.
const STOP_DRAIN_MS = 200;

// A soft last word can be far below a loud start or a burst of noise. Only audio below -50 dBFS ends
// the tail.
const STOP_QUIET_RMS = 104;

// Phones and headsets deliver sound late, so only a known built-in microphone may end the tail early.
// Only the label tells the kind: the web has no field for it, and the sample rate does not show it.
// macOS names the microphone after the Mac, Windows calls the one in a laptop "Microphone Array".
const BUILT_IN_MICROPHONE = /\b(MacBook|iMac|Microphone Array)\b/;
const WIRELESS_MICROPHONE = /bluetooth|airpods|headset|hands-?free/i;

function isBuiltInMicrophone(stream: MediaStream): boolean {
  return Capacitor.getPlatform() === 'web' && stream.getTracks().every(({ label }) =>
    BUILT_IN_MICROPHONE.test(label) && !WIRELESS_MICROPHONE.test(label));
}

// The recogniser drops a word that ends on the last sample. Every final take ends in silence.
const END_SILENCE_SECONDS = 0.6;

// Speech transcription runs at 16 kHz, while the capture device hands us 44.1 or
// 48 kHz. Downsampling AT CAPTURE is what makes a 15-minute dictation affordable
// on a phone: 48 kHz Int16 pins ~5.5 MB per minute (~83 MB at the cap, doubled
// for a moment while the WAV is encoded), 16 kHz pins ~1.9 MB. Nothing is lost —
// the transcription API resamples to 16 kHz regardless.

// The frames are buffered as Int16 — the WAV payload format itself. Holding the
// raw Float32 frames instead doubled the memory a long dictation pins, for a
// conversion that has to happen anyway.
const TARGET_SAMPLE_RATE = 16000;

function encodePcmWav(chunks: Int16Array[], sampleRate: number): Blob {
  const sampleCount = chunks.reduce((total, chunk) => total + chunk.length, 0);
  const buffer = new ArrayBuffer(44 + sampleCount * 2);
  const view = new DataView(buffer);
  const write = (offset: number, value: string) => {
    for (let index = 0; index < value.length; index += 1) {
      view.setUint8(offset + index, value.charCodeAt(index));
    }
  };

  write(0, 'RIFF');
  view.setUint32(4, 36 + sampleCount * 2, true);
  write(8, 'WAVE');
  write(12, 'fmt ');
  view.setUint32(16, 16, true);
  view.setUint16(20, 1, true);
  view.setUint16(22, 1, true);
  view.setUint32(24, sampleRate, true);
  view.setUint32(28, sampleRate * 2, true);
  view.setUint16(32, 2, true);
  view.setUint16(34, 16, true);
  write(36, 'data');
  view.setUint32(40, sampleCount * 2, true);

  let offset = 44;
  for (const chunk of chunks) {
    for (const sample of chunk) {
      view.setInt16(offset, sample, true);
      offset += 2;
    }
  }
  return new Blob([buffer], { type: 'audio/wav' });
}

// A phrase this long ends at its next pause. Its words then stay in the draft, and the
// preview covers only the phrase still being spoken.
const PHRASE_SECONDS = 6;

// After this much quiet the speaker is done. The words of a phrase of any length then stay in the
// draft: nobody knows when the next phrase starts.
const SILENCE_SECONDS = 1.5;

// Less sound than this, in steps of 20 ms, is a click and not a phrase.
const LEAST_VOICED_STEPS = 5;

// The gateway holds at most 30 seconds of one phrase.
const MAX_STREAM_SECONDS = 25;

// The local gateway rejects WAVs shorter than one second.
const FIRST_PREVIEW_SECONDS = 1;

interface Loudness {
  /** Samples in one step of 20 ms. */
  step: number;
  /** Energy of each full step. */
  energy: number[];
  /** A step at or below this energy is quiet: a tenth of the RMS of all the audio. */
  quiet: number;
}

const mean = (energy: number[]) => energy.reduce((total, e) => total + e, 0) / (energy.length || 1);

// Match the pause rule of vis-inference-c.
function loudness(frames: Int16Array[], rate: number): Loudness {
  const step = Math.round(rate / 50);
  const energy: number[] = [];
  let sum = 0;
  let count = 0;
  for (const frame of frames) {
    for (const value of frame) {
      sum += value * value;
      if (++count === step) {
        energy.push(sum);
        sum = 0;
        count = 0;
      }
    }
  }
  return { step, energy, quiet: 0.01 * mean(energy) };
}

// A pause is 300 ms of quiet. Returns the centre of the last pause at least two seconds in, or 0.
// A stream takes the first pause that leaves a whole phrase before it: short phrases read badly.
// The quiet before the first word is not a part of the phrase.
function pauseCut({ step, energy, quiet }: Loudness, streaming: boolean): number {
  const first = streaming ? energy.findIndex((e) => e > quiet) + PHRASE_SECONDS * 50 : 100;
  let cut = 0;
  let voiced = 0;
  let run = 0;
  for (let i = 0; i < energy.length; i++) {
    run = energy[i] <= quiet ? run + 1 : 0;
    const centre = i - Math.floor(run / 2);
    if (run >= 15 && centre >= first) {
      cut = centre * step;
      voiced = 0;
    } else if (cut && !run && ++voiced >= 50 && streaming) {
      return cut;
    }
  }
  return streaming ? 0 : cut;
}

// Returns the centre of the quiet at the end when the speaker is done, or 0.
function silenceCut({ step, energy, quiet: pause }: Loudness, rate: number): number {
  // Silence lowers the mean of all the audio until the noise of the room counts as speech. Steady noise
  // at the end is quiet up to 20 dB below the loud steps. Speech is not steady: it has gaps.
  const loud = mean(energy.filter((e) => e >= 100 * pause));
  const last = energy.slice(-SILENCE_SECONDS * 50);
  const noise = mean(last);
  const isSteady = last.every((e) => 10 * e >= noise);
  const quiet = isSteady ? Math.max(pause, Math.min(0.01 * loud, 4 * noise)) : pause;
  let end = energy.length;
  while (end && energy[end - 1] <= quiet) end--;
  if (energy.length - end < SILENCE_SECONDS * 50) return 0;
  const heard = Math.max(quiet, step * STOP_QUIET_RMS ** 2);
  if (energy.filter((e) => e > heard).length < LEAST_VOICED_STEPS) return 0;
  // The middle of the first 1.5 s, not of all the quiet: how much of it the last frame brought is chance, and the gateway
  // reads the phrase before this cut arrives.
  const cut = (end + Math.floor((SILENCE_SECONDS * 50) / 2)) * step;
  return cut >= FIRST_PREVIEW_SECONDS * rate ? cut : 0;
}

// Does the audio end in a clear pause? Noise less than 20 dB below the RMS never counts as one.
function endsInPause(frames: Int16Array[], samples: number, rate: number): boolean {
  const length = (STOP_QUIET_MS * rate) / 1000;
  if (samples < length) return false;
  const end = loudness(afterSamples(frames, samples - length), rate);
  const loudest = Math.max(...end.energy);
  // This runs for each frame after the tap. Read the whole recording only when its end is quiet.
  return loudest <= end.step * STOP_QUIET_RMS ** 2 && loudest <= loudness(frames, rate).quiet;
}

// Without a pause, match vis-inference-c's batch split: centre the cut on the quietest
// 300 ms in the last 40% of a 20 s window. A shorter window cuts more words in two.
function dictationCut(frames: Int16Array[], rate: number): number {
  const step = Math.round(rate / 50);
  const energy = new Float64Array(1000);
  let sample = 0;
  for (const frame of frames) {
    for (const value of frame) {
      energy[Math.floor(sample / step)] += value * value;
      if (++sample === step * energy.length) break;
    }
    if (sample === step * energy.length) break;
  }
  let best = Infinity;
  let cut = 0;
  let sum = 0;
  for (let i = 0; i < energy.length; i++) {
    sum += energy[i] - (energy[i - 15] ?? 0);
    if (i >= 600 && sum <= best) {
      best = sum;
      cut = (i - 7) * step;
    }
  }
  return cut;
}

// Skip a prefix without copying PCM. The cut may bisect a microphone frame.
function afterSamples(frames: Int16Array[], count: number): Int16Array[] {
  if (count <= 0) return frames;
  let index = 0;
  while (index < frames.length && count >= frames[index].length) {
    count -= frames[index++].length;
  }
  const tail = frames.slice(index);
  if (tail.length) tail[0] = tail[0].subarray(count);
  return tail;
}

// Only a final result consumes samples. Previews never enter the draft or
// outbox and can be dropped when a slow connection falls behind.
class DictationBuffer {
  private readonly controller = new AbortController();
  private frames: Int16Array[] = [];
  private pending?: Promise<void>;
  private preview?: AbortController;
  private paused = false;
  private retryAt = 0;
  private samples = 0;
  private nextPreview = FIRST_PREVIEW_SECONDS;
  private freshAudio = false;
  private readonly rate: number;
  private readonly send: NonNullable<WavRecordingOptions['onSegment']>;
  private readonly show?: WavRecordingOptions['onPreview'];

  /** Samples of `frames` that the stream has. */
  private sent = 0;
  /** Samples before `frames`: their finals are done. */
  private done = 0;
  /** Samples at the start of `frames` whose final is on its way. The stream goes on after them. */
  private cut = 0;
  private stream?: WavRecordingOptions['onStream'];

  constructor(rate: number, send: typeof this.send, show?: typeof this.show, stream?: WavRecordingOptions['onStream']) {
    this.stream = rate === TARGET_SAMPLE_RATE ? stream : undefined;
    this.rate = rate;
    this.send = send;
    this.show = show;
  }

  push(frame: Int16Array) {
    this.frames.push(frame);
    this.freshAudio ||= hasAudio([frame]);
    this.samples += frame.length;
    this.flow();
    this.drain();
  }

  // Never wait for a reply here. Audio that waits is text that comes late.
  private flow() {
    if (!this.stream || this.paused) return;
    const length = Math.min(this.samples, this.cut + MAX_STREAM_SECONDS * this.rate) - this.sent;
    if (length <= 0) return;
    const pcm = new Int16Array(length);
    let written = 0;
    for (const frame of afterSamples(this.frames, this.sent)) {
      const slice = frame.subarray(0, length - written);
      pcm.set(slice, written);
      written += slice.length;
      if (written === length) break;
    }
    try {
      if (this.stream(pcm, this.done + this.sent)) this.sent += length;
    } catch {
      this.stream = undefined;
    }
  }

  get bufferedSamples() {
    return this.samples;
  }

  endsInPause() {
    return endsInPause(this.frames, this.samples, this.rate);
  }

  private drain() {
    if (this.paused || this.pending || this.samples < this.retryAt) return;
    for (;;) {
      // Keep short tails with the preceding sentence. A short pause alone cannot
      // tell us whether the speaker will start a full new phrase.
      let count = 0;
      let isDone = false;
      if (this.samples >= SILENCE_SECONDS * this.rate) {
        const heard = loudness(this.frames, this.rate);
        if (this.samples >= PHRASE_SECONDS * this.rate) count = pauseCut(heard, !!this.stream);
        if (!count) {
          count = silenceCut(heard, this.rate);
          isDone = count > 0;
        }
      }
      if (!count && this.samples > 20 * this.rate) count = dictationCut(this.frames, this.rate);
      if (!count) break;
      let left = count;
      const phrase: Int16Array[] = [];
      for (const frame of this.frames) {
        phrase.push(frame.subarray(0, left));
        left -= frame.length;
        if (left <= 0) break;
      }
      if (hasAudio(phrase) || this.stream) {
        this.cut = count;
        this.pending = this.send(encodePcmWav(phrase, this.rate), this.controller.signal, isDone)
          .then(() => { this.consume(count); })
          .catch(() => {
            // Retry the same prefix after more audio, never in a tight loop.
            this.retryAt = this.samples + 5 * this.rate;
          })
          .finally(() => {
            this.pending = undefined;
            this.cut = 0;
            this.drain();
          });
        return;
      }
      this.consume(count);
    }
    if (this.preview) return;
    if (this.stream) return;
    if (!this.show || this.samples < this.nextPreview * this.rate) return;
    if (!this.freshAudio) return;
    this.freshAudio = false;
    const seconds = this.samples / this.rate;
    this.nextPreview = seconds + (seconds < 2 ? 1 : seconds < 6 ? 2 : 3);
    this.preview = new AbortController();
    void this.show(encodePcmWav(this.frames, this.rate), this.preview.signal)
      .catch(() => { /* The final decode still owns all the audio. */ })
      .finally(() => {
        this.preview = undefined;
        // Coalesce frames received during recognition into one fresh request.
        this.drain();
      });
  }

  private consume(count: number) {
    this.preview?.abort();
    this.sent = Math.max(0, this.sent - count);
    this.done += count;
    this.cut = 0;
    this.nextPreview = FIRST_PREVIEW_SECONDS;
    this.retryAt = 0;
    this.samples -= count;
    this.frames = afterSamples(this.frames, count);
    this.freshAudio = hasAudio(this.frames);
  }

  stopPreview() {
    // Do not schedule more work. The current reading can still rescue a blank final.
    this.paused = true;
  }

  cancel() {
    this.stopPreview();
    this.preview?.abort();
    this.controller.abort();
  }

  async finish(save?: (wav: Blob) => Promise<void>): Promise<Blob> {
    this.stopPreview();
    if (this.pending) {
      await Promise.all([this.pending, save?.(encodePcmWav(this.frames, this.rate))]);
    }
    if (!hasAudio(this.frames)) return new Blob();
    // The local recogniser also needs a full second, even for the last syllable.
    const silence = Math.max(END_SILENCE_SECONDS * this.rate, this.rate - this.samples);
    this.frames.push(new Int16Array(Math.ceil(silence)));
    return encodePcmWav(this.frames, this.rate);
  }
}

function hasAudio(frames: Int16Array[]): boolean {
  return frames.some((frame) => frame.some((sample) => Math.abs(sample) > 3));
}

// WHY A DICTATION USED TO DIE THE MOMENT THE APP LEFT THE FOREGROUND.
//
// `UIBackgroundModes = audio` (ios/App/App/Info.plist) is necessary but NOT
// sufficient. It only stops WebKit from MUTING the capture track (WebKit bug
// 226620: muting happens "in case UIBackgroundModes does not contain audio").
// The Web Audio graph that DRAINS that track is governed separately, and WebKit
// registers WebAudio with `BackgroundProcessPlaybackRestricted`
// (WebCore/platform/audio/ios/MediaSessionManagerIOS.mm). So backgrounding the
// app interrupts the AudioContext: `state` leaves `running`, `onaudioprocess`
// stops firing, and the rest of the sentence is lost while the track is still
// live and the UI still says "Listening…".
//
// The documented escape is in
// AudioContext::shouldOverrideBackgroundPlaybackRestriction
// (WebCore/Modules/webaudio/AudioContext.cpp): the restriction is overridden
// when the DOCUMENT declares an audio session of type `playback` or
// `play-and-record`. That is the Audio Session API — `navigator.audioSession`,
// WebKit-only, iOS 16.4+, which is exactly the platform with the problem. No
// native plugin and no extra Info.plist key can substitute for it: the decision
// is taken inside the web content process, from the document's own session type.
//
// A dictation therefore claims `play-and-record` for its lifetime and hands the
// session back as `auto` when it ends, so ordinary playback is not left on a
// recording route. Where the API is absent (every non-WebKit browser) this is a
// no-op and capture behaves exactly as before.
type AudioSessionType =
  | 'auto'
  | 'playback'
  | 'transient'
  | 'transient-solo'
  | 'ambient'
  | 'play-and-record';

function claimAudioSession(type: AudioSessionType): boolean {
  const session = (navigator as Navigator & { audioSession?: { type: AudioSessionType } })
    .audioSession;
  if (!session) return false;
  try {
    session.type = type;
    return true;
  } catch {
    // A user agent that exposes the object but rejects the value is not a reason
    // to refuse the dictation — it only loses the background guarantee.
    return false;
  }
}

/**
 * Actionable copy for a refused microphone. WebKit reports a blocked capture as "The request is
 * not allowed by the user agent", which says nothing about where the permission lives, and in the
 * desktop app it lives in macOS privacy settings rather than in a prompt the page can raise.
 */
async function microphoneAccessError(cause: unknown): Promise<Error> {
  const { name, message } = (cause ?? {}) as { name?: unknown; message?: unknown };
  if (name === 'NotAllowedError' || name === 'SecurityError') {
    const where = desktopInvoke()
      ? 'Allow Vis in System Settings, under Privacy & Security.'
      : (await siteMicrophoneGranted()) || /system/i.test(String(message))
        ? 'This site is allowed, but the microphone did not start. Allow the browser in the ' +
          'system privacy settings, or choose another input device.'
        : 'Allow microphone access for this site and try again.';
    return new Error(`Microphone permission denied. ${where}`, { cause });
  }
  if (name === 'NotFoundError' || name === 'OverconstrainedError') {
    return new Error('No microphone is available on this device', { cause });
  }
  return cause instanceof Error ? cause : new Error(String(cause));
}

/** The site's microphone grant, or null where the browser cannot tell. */
export async function microphonePermission(): Promise<PermissionStatus | null> {
  try {
    return (await navigator.permissions?.query({ name: 'microphone' as PermissionName })) ?? null;
  } catch {
    return null;
  }
}

let hasOpened = false;

/** The microphone opens without a prompt. The desktop web view reports "prompt" even after a grant. */
export const opensWithoutPrompt = (grant: PermissionStatus | null) =>
  grant?.state === 'granted' || (hasOpened && grant?.state !== 'denied' && !!desktopInvoke());

// A site grant with a refused capture means the OS blocks the browser itself.
async function siteMicrophoneGranted(): Promise<boolean> {
  return (await microphonePermission())?.state === 'granted';
}

/**
 * Actionable copy for a page that is not a secure context. Browsers hide `navigator.mediaDevices`
 * on plain HTTP except for loopback, so a gateway opened by its LAN or WSL address cannot record.
 * Chrome records there once the origin is listed in its insecure-origin flag.
 */
export function insecurePageMessage(page: URL): string {
  return (
    'Microphone recording needs a secure page (HTTPS). In Chrome, add ' +
    `${page.origin} in chrome://flags/#unsafely-treat-insecure-origin-as-secure, then relaunch Chrome.`
  );
}

export async function startWavRecording(options: WavRecordingOptions = {}): Promise<WavRecording> {
  if (window.isSecureContext === false) {
    throw new Error(insecurePageMessage(new URL(window.location.href)));
  }
  if (!navigator.mediaDevices?.getUserMedia) {
    throw new Error('Microphone recording is unavailable on this device');
  }

  // Claimed BEFORE capture starts, inside the tap's own gesture window, so the
  // session type is already in force when the app is backgrounded a second later.
  const heldAudioSession = claimAudioSession('play-and-record');
  const releaseAudioSession = () => {
    if (heldAudioSession) claimAudioSession('auto');
  };

  // A2DP is playback-only. Android WebView does not promote a connected headset
  // to its HFP/SCO microphone for getUserMedia, so establish that native route
  // before WebView chooses an input device.
  const heldAndroidRoute = Capacitor.getPlatform() === 'android' && await claimAndroidBluetoothMicrophone();
  const releaseAndroidRoute = async () => {
    if (heldAndroidRoute) await releaseAndroidBluetoothMicrophone();
  };

  // Audio is lost until the capture node connects. Download its module while the microphone opens:
  // `addModule` then takes it from the cache.
  const captureModule = import.meta.env.MODE !== 'export' && options.onSegment && typeof AudioWorkletNode !== 'undefined'
    ? import('./dictation-worklet?worker&url').then(({ default: url }) => {
        void fetch(url).then((module) => module.arrayBuffer()).catch(() => undefined);
        return url;
      }).catch(() => undefined)
    : undefined;

  let stream: MediaStream;
  try {
    stream = await navigator.mediaDevices
      .getUserMedia({
        audio: {
          channelCount: 1,
          echoCancellation: true,
          noiseSuppression: true,
          autoGainControl: true,
        },
      })
      .catch((cause: unknown) => {
        // Safari grants the prompt, then fails to open voice processing on AirPods
        // that are still switching to their headset mode. It reports that as
        // NotAllowedError. A plain capture opens the same microphone.
        if ((cause as { name?: unknown } | null)?.name !== 'NotAllowedError') throw cause;
        return navigator.mediaDevices.getUserMedia({ audio: true });
      });
  } catch (cause) {
    await releaseAndroidRoute();
    releaseAudioSession();
    throw await microphoneAccessError(cause);
  }
  hasOpened = true;
  const context = new AudioContext({ latencyHint: 'interactive' });
  const source = context.createMediaStreamSource(stream);
  const frameSize = 4096;
  let capture: AudioWorkletNode | undefined;
  const captureUrl = context.audioWorklet && await captureModule;
  if (captureUrl) {
    try {
      await context.audioWorklet.addModule(captureUrl);
      capture = new AudioWorkletNode(context, 'vis-dictation', {
        numberOfOutputs: 0, channelCount: 1, channelCountMode: 'explicit',
      });
    } catch {
      // Older webviews can expose AudioWorklet but reject local modules.
    }
  }
  const processor = capture ?? context.createScriptProcessor(frameSize, 1, 1);
  const sink = context.createAnalyser();
  const chunks: Int16Array[] = [];
  // Ratio is >= 1; a device already at or below 16 kHz passes through untouched.
  const ratio = Math.max(1, context.sampleRate / TARGET_SAMPLE_RATE);
  const outputRate = context.sampleRate / ratio;
  const limitSamples = MAX_BUFFERED_SECONDS * outputRate;
  const dictation = options.onSegment && new DictationBuffer(outputRate, options.onSegment, options.onPreview, options.onStream);
  // Box-filter resampler state, carried ACROSS frames on purpose: a fractional
  // ratio (44100/16000 = 2.756…) never lines up with a 4096-sample frame, so
  // restarting the accumulator per frame would click every 85 ms.
  let acc = 0;
  let accCount = 0;
  let pending = 0;
  let sampleCount = 0;
  let inputReady: (() => void) | undefined;
  let peak = 0;
  let closed = false;
  // Late-bound on purpose: frames start arriving during the `resume()` await
  // below, before `interrupt` exists, and the callback must never reach into a
  // binding that is still in its temporal dead zone.
  let finishFrame: (() => void) | undefined;
  let onLimit: ((reason: string) => void) | null = null;

  const keep = (pcm: Int16Array) => {
    if (dictation) dictation.push(pcm);
    else chunks.push(pcm);
  };
  /** The audio before the start. */
  let early: Int16Array[] | undefined = options.start && [];
  let earlySamples = 0;
  void options.start?.then(() => {
    const frames = early ?? [];
    early = undefined;
    if (!closed) for (const pcm of afterSamples(frames, earlySamples - PRE_ROLL_SECONDS * outputRate)) keep(pcm);
  });

  const receive = (input: Float32Array) => {
    if (closed) return;
    const frame = new Int16Array(Math.ceil(input.length / ratio) + 1);
    let written = 0;
    for (let index = 0; index < input.length; index += 1) {
      const value = Math.max(-1, Math.min(1, input[index]));
      const level = Math.abs(value);
      if (level > peak) peak = level;
      acc += value;
      accCount += 1;
      pending += 1;
      if (pending >= ratio) {
        const mean = acc / accCount;
        frame[written] = mean < 0 ? mean * 0x8000 : mean * 0x7fff;
        written += 1;
        acc = 0;
        accCount = 0;
        pending -= ratio;
      }
    }
    if (!written) return;
    const pcm = frame.subarray(0, written);
    sampleCount += written;
    if (early) {
      early.push(pcm);
      earlySamples += written;
      inputReady?.();
      while (earlySamples - early[0].length >= PRE_ROLL_SECONDS * outputRate) earlySamples -= early.shift()!.length;
      return;
    }
    keep(pcm);
    inputReady?.();
    finishFrame?.();
    if ((dictation?.bufferedSamples ?? sampleCount) >= limitSamples) {
      onLimit?.('Audio buffer full — transcribing what was captured.');
    }
  };
  // The processor runs only while a node pulls it. An analyser with no output is pulled by the
  // context itself, so nothing connects to `context.destination`. A connected destination plus
  // the `play-and-record` session makes WebKit show the dictation as a "localhost" player in
  // Now Playing on the iOS lock screen (AudioContext::isNowPlayingEligible). A context with an
  // unconnected destination also keeps its background override
  // (AudioContext::shouldOverrideBackgroundPlaybackRestriction).
  source.connect(processor);
  let drained: (() => void) | undefined;
  if (capture) {
    const port = capture.port;
    capture.onprocessorerror = () => onLimit?.('Dictation stopped — the microphone processor failed.');
    port.onmessage = ({ data }: MessageEvent<Float32Array | 'overflow' | null>) => {
      if (data === null) return drained?.();
      if (data === 'overflow') return onLimit?.('Dictation stopped — microphone queue full.');
      port.postMessage('ack');
      receive(data);
    };
  } else if ('onaudioprocess' in processor) {
    processor.onaudioprocess = (event) => receive(event.inputBuffer.getChannelData(0));
    processor.connect(sink);
  }

  // ORDER MATTERS ON iOS. WebKit deactivates the audio session when capture stops, but it keeps
  // the session while the page still declares `play-and-record` or a live AudioContext needs it
  // (MediaSessionManagerInterface::maybeDeactivateAudioSession). With the `audio` background
  // mode, that active session kept the iOS microphone indicator on after a dictation ended. So
  // hand the session type back first, close the graph next and stop the track last: the last
  // capture change then finds nothing that holds the session.
  const release = async () => {
    releaseAudioSession();
    source.disconnect();
    capture?.port.close();
    processor.disconnect();
    sink.disconnect();
    await context.close().catch(() => undefined);
    for (const track of stream.getTracks()) track.stop();
    await releaseAndroidRoute();
  };
  await context.resume();
  // A context that stays suspended captures nothing: iOS/WKWebView parks it when
  // resume() lands outside the tap's gesture window, or when another app owns the
  // audio session. Fail loudly here instead of shipping a silent WAV.
  if (context.state !== 'running') {
    await release();
    throw new Error('Microphone could not start — tap the mic again');
  }

  // Interruption is SILENT: the context is suspended, or the track goes muted
  // when another app grabs the mic. No error, no event on the recorder — capture
  // just stops while the UI still says "Listening…". These are the only signals
  // that it happened. With the `audio` background mode AND the `play-and-record`
  // session in place they no longer fire merely because the app left the
  // foreground.
  let interrupted = false;
  const interrupt = (reason: string) => {
    if (interrupted || closed) return;
    interrupted = true;
    inputReady?.();
    options.onInterrupted?.(reason);
  };
  context.onstatechange = () => {
    if (context.state !== 'running') interrupt('Dictation stopped — the microphone was suspended.');
  };
  for (const track of stream.getTracks()) {
    track.addEventListener('ended', () =>
      interrupt('Dictation stopped — the microphone was released.'),
    );
    track.addEventListener('mute', () =>
      interrupt('Dictation stopped — another app took the microphone.'),
    );
  }
  onLimit = interrupt;

  const close = async () => {
    if (closed) return;
    closed = true;
    finishFrame?.();
    if ('onaudioprocess' in processor) processor.onaudioprocess = null;
    context.onstatechange = null;
    await release();
  };

  if (options.waitForInput) {
    if (!sampleCount && !interrupted) {
      await new Promise<void>((resolve) => {
        const timer = setTimeout(resolve, 3000);
        inputReady = () => {
          clearTimeout(timer);
          resolve();
        };
      });
      inputReady = undefined;
    }
    if (!sampleCount || interrupted || context.state !== 'running' ||
        stream.getTracks().some(track => track.muted || track.readyState === 'ended' || track.enabled === false)) {
      dictation?.cancel();
      await close();
      throw new Error('Microphone could not start — tap the mic again');
    }
  }

  return {
    stop: async () => {
      dictation?.stopPreview();
      // The tap can arrive before Web Audio delivers the buffer containing the last word.
      // A stalled microphone must not block transcription or hold the audio session.
      if (!closed && !interrupted && context.state === 'running') {
        await new Promise<void>((resolve) => {
          // A queued callback can predate the tap. Drain the device pipeline too.
          const end = sampleCount + Math.ceil(outputRate * STOP_TAIL_MS / 1000);
          const earliest = isBuiltInMicrophone(stream)
            ? sampleCount + Math.ceil(outputRate * STOP_DRAIN_MS / 1000)
            : end;
          const timeout = setTimeout(resolve, STOP_TAIL_MS + Math.ceil(1000 * frameSize / context.sampleRate) + 50);
          finishFrame = () => {
            const wordIsOver = sampleCount >= earliest && (dictation ? dictation.endsInPause() : endsInPause(chunks, sampleCount, outputRate));
            if (!closed && sampleCount < end && !wordIsOver) return;
            clearTimeout(timeout);
            resolve();
          };
        });
        finishFrame = undefined;
      }
      if (capture && !closed && context.state === 'running') {
        // The acknowledgement follows every queued frame and the partial last frame.
        const port = capture.port;
        await new Promise<void>((resolve) => {
          const timer = setTimeout(resolve, 300);
          drained = () => { clearTimeout(timer); resolve(); };
          port.postMessage('stop');
        });
      }
      await close();
      if (!sampleCount) throw new Error('No audio was recorded');
      // Digital silence means the track was live but muted (another app holds the
      // mic, or the OS denied it after the fact). Transcribing it returns an empty
      // string the composer cannot explain, so name the cause here.
      if (peak < 1e-4)
        throw new Error('Microphone captured only silence — check that nothing else is using it');
      return dictation ? dictation.finish(options.onPending) : encodePcmWav(chunks, outputRate);
    },
    cancel: async () => {
      dictation?.cancel();
      await close();
    },
    isCapturing: () => !closed && !interrupted && context.state === 'running',
  };
}

/**
 * What the composer says while a dictation is in flight.
 *
 * "Transcribing on your machine…" was the only sentence the app had, from the
 * moment the microphone stopped until the words appeared: a slow upload on a
 * train, a voice model still downloading and a wedged engine all looked exactly
 * the same. Each phase now names itself, and the ones that can be measured carry
 * their percentage.
 */
export function voiceProgressLabel(progress: VoiceProgress | null): string {
  if (!progress) return 'Sending recording…';
  const percent = Math.max(0, Math.min(100, Math.round(progress.progress || 0)));
  switch (progress.phase) {
    case 'uploading':
      return `Sending recording · ${percent}%`;
    case 'queued':
      return 'Recording received · waiting for the engine';
    case 'preparing':
      return percent > 0 ? `Preparing voice engine · ${percent}%` : 'Preparing voice engine…';
    case 'transcribing':
      return `Transcribing · ${percent}%`;
    case 'done':
      return 'Transcribing · 100%';
    case 'failed':
      return 'Transcription failed';
    default:
      return 'Transcribing…';
  }
}

/** The percent of the phase that `voiceProgressLabel` names, or null when that phase has none. */
export function voiceProgressPercent(progress: VoiceProgress | null): number | null {
  if (!progress) return null;
  const percent = Math.max(0, Math.min(100, Math.round(progress.progress || 0)));
  switch (progress.phase) {
    case 'uploading':
    case 'transcribing':
      return percent;
    case 'preparing':
      return percent > 0 ? percent : null;
    case 'done':
      return 100;
    default:
      return null;
  }
}
