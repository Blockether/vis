import type { LiveVoiceAudio, LiveVoiceControl, LiveVoiceStatus } from './live-voice-audio';
import { VoicePlayback } from './live-voice-playback';
import { VoiceEchoGuard } from './live-voice-dsp';
import {
  LIVE_VOICE_LIMITS as L,
  decodeVoiceFrame,
  encodeVoiceFrame,
  encodeLiveVoiceControl,
  parseLiveVoiceEvent,
} from './live-voice-protocol';
import type {
  VoiceLiveCapabilities,
  VoiceLiveReceipt,
  VoiceLiveSnapshot,
  VoiceLiveStart,
  VoiceState,
} from './wire.generated';

/** Input quieter than this RMS is not echo worth checking. */
const ECHO_FLOOR = 0.015;
/** The gateway loads the local speech models after the socket opens and before it is ready. */
const PREPARING_DELAY_MS = 1500;
const PREPARING_MESSAGE = 'Preparing the local speech model. The first start can take a few seconds.';

export interface LiveVoiceGateway {
  liveVoiceCapabilities(signal?: AbortSignal): Promise<VoiceLiveCapabilities>;
  startLiveVoice(sid: string, clientId: string, muted: boolean): Promise<VoiceLiveStart>;
  liveVoiceSnapshot(sid: string, vid: string): Promise<VoiceLiveSnapshot>;
  endLiveVoice(sid: string, vid: string): Promise<unknown>;
  liveVoiceMediaUrl(path: string): string;
}
export type LiveVoiceView = {
  phase: 'starting' | 'live' | 'closed' | 'error';
  muted: boolean;
  outputMuted: boolean;
  /** False when the gateway has no speech engine: the answers stay text. */
  speaks: boolean;
  transcript: string;
  final: boolean;
  state: VoiceState | null;
  /** Last admission for desktop notices, not necessarily the running task. */
  turnId: string | null;
  message: string | null;
  reconciled: boolean;
  receipts: VoiceLiveReceipt[];
};
export function cancellableVoiceTurn(view: LiveVoiceView | null): string | null {
  const state = view?.state;
  if (view?.phase !== 'live' || !state) return null;
  if (state.agent !== 'running' && state.agent !== 'waiting_for_input') return null;
  return state.running_turn_id ?? null;
}
/** One state for each surface: the panel, a lock screen and a notice. Null when voice is not active. */
export function liveVoiceStatus(view: LiveVoiceView): LiveVoiceStatus | null {
  if (view.phase !== 'starting' && view.phase !== 'live') return null;
  const agent = view.state?.agent;
  const speaking = view.state?.output === 'playing' && !view.outputMuted;
  return {
    state:
      view.phase === 'starting'
        ? 'connecting'
        : agent === 'waiting_for_input'
          ? 'waiting'
          : view.muted
            ? 'muted'
            : speaking
              ? 'speaking'
              : 'listening',
    muted: view.muted,
    speaking,
    task: agent === 'running' || agent === 'queued' || agent === 'cancelling' ? agent : null,
  };
}
type Segment = {
  turnId: string;
  epoch: number;
  id: number;
  received: number;
  played: number;
  finished?: number;
};
type VoiceSocket = Pick<
  WebSocket,
  | 'readyState'
  | 'bufferedAmount'
  | 'binaryType'
  | 'send'
  | 'close'
  | 'onopen'
  | 'onmessage'
  | 'onerror'
  | 'onclose'
>;
export type VoiceSocketFactory = (url: string, protocols: string[]) => VoiceSocket;

/** Media never admits a provisional transcript or cancels an ordinary agent task. */
export class LiveVoiceSession {
  private readonly gateway: LiveVoiceGateway;
  private readonly sid: string;
  private readonly audio: LiveVoiceAudio;
  private readonly socketFactory: VoiceSocketFactory;
  private readonly changed: (view: LiveVoiceView) => void;
  private view: LiveVoiceView;
  private socket: VoiceSocket | null = null;
  private opened: VoiceLiveStart | null = null;
  private stopped = false;
  private stopping = false;
  private minimumCaptureGeneration = 0;
  private highestSegmentId = -1;
  private started = false;
  private ready = false;
  private captureGeneration: number | null = null;
  private echo = new VoiceEchoGuard(ECHO_FLOOR);
  private utteranceId = 0;
  private uncertainAdmissions = new Set<number>();
  private sampleOffset = 0;
  private suppressed = false;
  private interruptEpoch: number | null = null;
  private segments = new Map<number, Segment>();
  private transcriptRevision = new Map<number, number>();
  private ownedTurns = new Map<string, 'admitted' | 'speaking'>();
  private readonly playback: VoicePlayback;
  private heartbeat: ReturnType<typeof setInterval> | null = null;
  private connectTimer: ReturnType<typeof setTimeout> | null = null;
  private lastServerMessage = 0;

  constructor(options: {
    gateway: LiveVoiceGateway;
    sid: string;
    audio: LiveVoiceAudio;
    muted?: boolean;
    changed: (view: LiveVoiceView) => void;
    socketFactory?: VoiceSocketFactory;
  }) {
    this.gateway = options.gateway;
    this.sid = options.sid;
    this.audio = options.audio;
    this.playback = new VoicePlayback(this.audio, this.echo, () => {
      void this.stop('Voice output failed.', true);
    });
    this.changed = options.changed;
    this.socketFactory =
      options.socketFactory ?? ((url, protocols) => new WebSocket(url, protocols));
    this.view = {
      phase: 'starting',
      muted: options.muted ?? false,
      outputMuted: false,
      speaks: true,
      transcript: '',
      final: false,
      state: null,
      turnId: null,
      message: null,
      reconciled: false,
      receipts: [],
    };
  }
  current(): LiveVoiceView {
    return this.view;
  }
  private update(patch: Partial<LiveVoiceView>): void {
    this.view = { ...this.view, ...patch };
    this.changed(this.view);
    this.present();
  }
  private present(): void {
    const status = liveVoiceStatus(this.view);
    if (status) this.audio.present?.(status);
  }
  private control(control: LiveVoiceControl): void {
    if (control === 'end') void this.stop();
    else if (control === 'stop_speech') this.interrupt();
    else this.setMuted(control === 'mute');
  }
  async start(): Promise<void> {
    if (this.started) return;
    this.started = true;
    this.update({ phase: 'starting' });
    try {
      this.audio.remote?.((control) => this.control(control));
      await this.audio.prepare((message) => {
        void this.stop(message, true);
      });
      if (this.stopped) return;
      this.present();
      const capabilities = await this.gateway.liveVoiceCapabilities();
      if (this.stopped) return;
      if (!capabilities.enabled || !capabilities.available)
        throw new Error(capabilities.reason ?? 'Local live speech is unavailable.');
      const opened = await this.gateway.startLiveVoice(
        this.sid,
        crypto.randomUUID(),
        this.view.muted,
      );
      this.opened = opened;
      if (this.stopped) {
        await this.gateway.endLiveVoice(this.sid, opened.voice_session_id);
        return;
      }
      if (opened.state.voice_session_id !== opened.voice_session_id)
        throw new Error('Voice session identity does not match.');
      if (!opened.capabilities.engines.tts.available)
        this.update({ speaks: false, outputMuted: true });
      const socket = this.socketFactory(this.gateway.liveVoiceMediaUrl(opened.media_path), [
        'vis-voice.v1',
        `vis-ticket.${opened.ticket}`,
      ]);
      this.socket = socket;
      socket.binaryType = 'arraybuffer';
      socket.onopen = () => this.connected();
      socket.onmessage = (event) => {
        if (this.stopped || this.socket !== socket) return;
        try {
          this.receive(event.data);
        } catch (error) {
          void this.stop(error instanceof Error ? error.message : 'Invalid voice media.', true);
        }
      };
      socket.onerror = () => {
        void this.stop('Voice connection failed. Start again to reconnect.', true);
      };
      socket.onclose = () => {
        void this.stop('Voice disconnected. Start again to reconnect.', true);
      };
      this.connectTimer = setTimeout(() => {
        void this.stop('Voice connection timed out.', true);
      }, L.ticket_ms);
      if (socket.readyState === 1) this.connected();
    } catch (error) {
      await this.stop(error instanceof Error ? error.message : 'Local live speech failed.', true);
    }
  }
  private connected(): void {
    if (this.stopped || this.heartbeat) return;
    if (this.connectTimer) clearTimeout(this.connectTimer);
    this.lastServerMessage = Date.now();
    // The ready event and stop both cancel the connection timer.
    this.connectTimer = this.ready ? null : setTimeout(() => {
      if (!this.view.message) this.update({ message: PREPARING_MESSAGE });
    }, PREPARING_DELAY_MS);
    this.heartbeat = setInterval(() => {
      if (Date.now() - this.lastServerMessage >= L.lease_ms) {
        void this.stop('Voice lease expired. Start again to reconnect.', true);
        return;
      }
      try {
        this.send({ type: 'heartbeat' });
      } catch {
        void this.stop('Voice connection failed.', true);
      }
    }, L.heartbeat_ms);
  }
  private send(value: unknown): void {
    const socket = this.socket;
    if (!socket || socket.readyState !== 1 || this.stopped)
      throw new Error('Voice is disconnected.');
    const data = value instanceof ArrayBuffer ? value : encodeLiveVoiceControl(value);
    const bytes =
      typeof data === 'string' ? new TextEncoder().encode(data).length : data.byteLength;
    if (
      socket.bufferedAmount + bytes >
      ((L.header_bytes + L.frame_samples * 2) * L.input_buffer_ms) / L.frame_ms
    )
      throw new Error('Voice input queue is full.');
    socket.send(data);
  }
  private receive(data: unknown): void {
    this.lastServerMessage = Date.now();
    if (data instanceof ArrayBuffer) {
      this.output(data);
      return;
    }
    if (typeof data !== 'string') throw new Error('Invalid voice message.');
    const event = parseLiveVoiceEvent(data);
    switch (event.type) {
      case 'session.ready':
        if (this.ready) throw new Error('Duplicate voice handshake.');
        this.ready = true;
        if (this.connectTimer) clearTimeout(this.connectTimer);
        this.connectTimer = null;
        this.update({
          phase: 'live',
          message: this.view.message === PREPARING_MESSAGE ? null : this.view.message,
        });
        this.applyState(event.state);
        if (this.view.outputMuted && this.view.speaks) this.send({ type: 'output.mute', muted: true });
        break;
      case 'session.state':
        this.applyState(event.state);
        break;
      case 'task.cancellation':
        this.update({ message: event.message });
        break;
      case 'output.interrupted':
        if (!this.view.state || event.output_epoch < this.view.state.output_epoch) return;
        if (!this.suppressed && event.output_epoch === this.view.state.output_epoch) return;
        if (this.interruptEpoch !== null && event.output_epoch <= this.interruptEpoch) return;
        this.playback.stop();
        this.segments.clear();
        this.suppressed = false;
        this.interruptEpoch = null;
        this.update({
          state: {
            ...this.view.state,
            output_epoch: event.output_epoch,
            output: 'interrupted',
          },
        });
        break;
      case 'transcript': {
        const revision = this.transcriptRevision.get(event.utterance_id) ?? -1;
        if (event.utterance_id > this.utteranceId || event.revision <= revision) return;
        this.transcriptRevision.set(event.utterance_id, event.revision);
        // Only confirmed final controls bypass task admission on the gateway.
        const control = event.text
          .trim()
          .replace(/[.!?]+$/, '')
          .toLowerCase();
        if (event.final && ['stop speaking', 'end voice mode'].includes(control)) {
          this.uncertainAdmissions.delete(event.utterance_id);
          this.clearTranscript(event.utterance_id);
          break;
        }
        if (this.transcriptRevision.size > 32)
          this.transcriptRevision.delete(this.transcriptRevision.keys().next().value!);
        if (event.utterance_id === this.utteranceId)
          this.update({ transcript: event.text, final: event.final });
        break;
      }
      case 'utterance.started':
        // An admission of this utterance stays uncertain until the gateway confirms or rejects it.
        this.utteranceId = event.utterance_id;
        this.uncertainAdmissions.add(event.utterance_id);
        this.update({ transcript: '', final: false });
        break;
      case 'utterance.rejected':
        this.uncertainAdmissions.delete(event.utterance_id);
        this.clearTranscript(event.utterance_id);
        // Speech without words needs no notice. Only an overflow pauses input.
        if (event.reason === 'input_overflow')
          this.update({
            message: 'Speech was not admitted while earlier speech is still being processed.',
          });
        else if (event.reason === 'transcription_failed')
          this.update({ message: 'The speech provider did not answer. Say that again.' });
        break;
      case 'utterance.admitted':
        this.uncertainAdmissions.delete(event.utterance_id);
        // The session shows the message now.
        this.clearTranscript(event.utterance_id);
        if (!this.ownedTurns.has(event.turn_id)) {
          this.ownedTurns.set(event.turn_id, 'admitted');
          if (!this.view.outputMuted && !this.suppressed) this.playback.cue('admitted');
        }
        if (this.ownedTurns.size > 128)
          this.ownedTurns.delete(this.ownedTurns.keys().next().value!);
        // A notice describes an earlier request. A later admission makes it stale.
        this.update({ turnId: event.turn_id, message: null });
        break;
      case 'speech.committed':
        if (
          this.suppressed ||
          this.view.outputMuted ||
          event.output_epoch !== this.view.state?.output_epoch
        )
          return;
        if (!this.ownedTurns.has(event.turn_id))
          throw new Error('Voice output belongs to another turn.');
        if (event.segment_id <= this.highestSegmentId) return;
        this.highestSegmentId = event.segment_id;
        if (this.segments.size >= L.max_pending_segments)
          throw new Error('Too many pending speech segments.');
        this.segments.set(event.segment_id, {
          turnId: event.turn_id,
          epoch: event.output_epoch,
          id: event.segment_id,
          received: 0,
          played: 0,
        });
        break;
      case 'output.finished': {
        if (event.output_epoch !== this.view.state?.output_epoch || this.suppressed) return;
        const segment = this.segments.get(event.segment_id);
        if (!segment || segment.received !== event.sample_count)
          throw new Error('Incomplete voice output.');
        segment.finished = event.sample_count;
        this.retire(segment);
        break;
      }
      case 'error':
        if (event.fatal) void this.stop(event.message, true);
        else {
          if (event.code === 'input_overflow') {
            this.releaseCapture();
            this.captureGeneration = null;
            this.update({ muted: true });
          }
          this.update({ message: event.message });
        }
        break;
      case 'session.closed':
        void this.stop(event.reason);
        break;
    }
  }
  /** The words of a finished utterance leave the message box, unless newer speech is there. */
  private clearTranscript(utteranceId: number): void {
    if (utteranceId === this.utteranceId) this.update({ transcript: '', final: false });
  }
  private applyState(state: VoiceState): void {
    if (!this.opened || state.voice_session_id !== this.opened.voice_session_id)
      throw new Error('Voice session identity does not match.');
    const previous = this.view.state;
    if (
      previous &&
      (state.capture_generation < previous.capture_generation ||
        state.output_epoch < previous.output_epoch)
    )
      return;
    if (previous && state.output_epoch !== previous.output_epoch) {
      this.playback.stop();
      this.segments.clear();
    }
    this.update({ state });
    if (!this.ready) return;
    if (this.view.muted || state.capture !== 'live') {
      this.releaseCapture();
      this.captureGeneration = null;
      if (this.view.muted && state.capture === 'live')
        this.send({ type: 'capture.mute', muted: true });
      if (!this.view.muted && state.capture === 'muted')
        this.send({ type: 'capture.mute', muted: false });
      return;
    }
    if (
      state.capture_generation < this.minimumCaptureGeneration ||
      this.captureGeneration === state.capture_generation
    )
      return;
    if (this.audio.captureRestartsOutput) this.releaseCapture(true);
    this.echo.resetCapture();
    this.sampleOffset = 0;
    this.captureGeneration = state.capture_generation;
    const generation = state.capture_generation;
    void this.audio
      .capture((samples) => {
        if (this.stopped || this.view.muted || this.captureGeneration !== generation) return;
        try {
          this.input(samples, generation);
        } catch (error) {
          void this.stop(error instanceof Error ? error.message : 'Voice capture failed.', true);
        }
      }, () => {
        if (this.stopped || this.captureGeneration !== generation) return;
        this.update({ message: 'Part of your speech was lost because this device is busy. Check the text that was sent.' });
      })
      .catch((error: unknown) => {
        if (!this.stopped && this.captureGeneration === generation)
          void this.stop(error instanceof Error ? error.message : 'Microphone unavailable.', true);
      });
  }
  /** The microphone streams without pauses. The gateway finds the speech in it. */
  private input(samples: Int16Array, generation: number): void {
    this.send(
      encodeVoiceFrame({
        generation,
        streamId: 0,
        sampleOffset: this.sampleOffset,
        samples: this.echo.filter(samples),
      }),
    );
    this.sampleOffset += samples.length;
  }
  private output(data: ArrayBuffer): void {
    const frame = decodeVoiceFrame(data);
    if (
      this.suppressed ||
      this.view.outputMuted ||
      frame.generation !== this.view.state?.output_epoch
    )
      return;
    const segment = this.segments.get(frame.streamId);
    if (!segment) throw new Error('Voice output has no committed segment.');
    if (frame.sampleOffset + frame.samples.length <= segment.received) return;
    if (frame.sampleOffset !== segment.received)
      throw new Error('Voice output is out of order.');
    segment.received += frame.samples.length;
    const start = frame.sampleOffset;
    if (this.ownedTurns.get(segment.turnId) === 'admitted') {
      this.ownedTurns.set(segment.turnId, 'speaking');
      this.playback.cue('speaking');
    }
    this.playback.play(frame.samples, (count) => {
      if (this.stopped || this.segments.get(segment.id) !== segment) return;
      segment.played = Math.max(segment.played, start + count);
      try {
        this.receipt(segment);
      } catch {
        void this.stop('Voice playback receipt failed.', true);
      }
      this.retire(segment);
    });
  }
  private receipt(segment: Segment): void {
    this.send({
      type: 'playback.receipt',
      output_epoch: segment.epoch,
      segment_id: segment.id,
      played: segment.played,
    });
  }
  private retire(segment: Segment): void {
    if (segment.finished !== undefined && segment.played >= segment.finished)
      this.segments.delete(segment.id);
  }
  interrupt(): void {
    this.playback.stop();
    this.segments.clear();
    if (!this.ready || !this.view.state || this.stopped || this.suppressed) return;
    this.suppressed = true;
    this.interruptEpoch = this.view.state.output_epoch;
    try {
      this.send({
        type: 'output.interrupt',
        output_epoch: this.interruptEpoch,
        reason: 'stop_speech',
      });
    } catch {
      void this.stop('Voice interruption could not be sent.', true);
    }
  }
  private releaseCapture(restartsOutput = this.captureGeneration !== null): void {
    // Native mute releases the microphone by changing the audio session.
    // Invalidate old output before that change instead of inventing playback credit.
    if (this.audio.captureRestartsOutput && restartsOutput) {
      if (this.segments.size) this.interrupt();
      else if (this.playback.active) this.playback.stop();
    }
    this.audio.stopCapture();
  }
  setMuted(muted: boolean): void {
    if (muted === this.view.muted) return;
    // Unmute answers the pause notice of an input overflow.
    this.update(muted ? { muted } : { muted, message: null });
    this.minimumCaptureGeneration = (this.view.state?.capture_generation ?? -1) + 1;
    this.releaseCapture();
    this.captureGeneration = null;
    if (!this.ready || this.stopped) return;
    try {
      // The speech before a mute counts: the gateway ends its utterance.
      this.send({ type: 'capture.mute', muted });
    } catch {
      void this.stop('Voice mute failed.', true);
    }
    // Only a new server state can start capture after an explicit unmute.
  }
  setOutputMuted(muted: boolean): void {
    if (!this.view.speaks) return;
    this.update({ outputMuted: muted });
    if (!this.ready || this.stopped) return;
    try {
      if (muted) this.interrupt();
      this.send({ type: 'output.mute', muted });
    } catch {
      void this.stop('Voice output mute failed.', true);
    }
  }
  cancelTask(turnId: string): void {
    if (turnId !== cancellableVoiceTurn(this.view)) return;
    try {
      this.send({ type: 'task.cancel', turn_id: turnId });
    } catch {
      void this.stop('Task cancellation could not be sent.', true);
    }
  }
  async stop(message: string | null = null, failed = false): Promise<void> {
    if (this.stopped || this.stopping) return;
    this.stopping = true;
    // Flush conservative receipts before invalidating this connection.
    this.playback.stop();
    if (this.socket?.readyState === 1) {
      try {
        this.send({ type: 'session.end' });
      } catch {
        /* HTTP cleanup follows. */
      }
    }
    this.stopped = true;
    this.audio.close();
    this.echo.reset();
    this.segments.clear();
    this.ownedTurns.clear();
    if (this.heartbeat) clearInterval(this.heartbeat);
    if (this.connectTimer) clearTimeout(this.connectTimer);
    this.heartbeat = this.connectTimer = null;
    if (this.socket) {
      this.socket.onopen = this.socket.onmessage = this.socket.onerror = this.socket.onclose = null;
      this.socket.close();
      this.socket = null;
    }
    this.update({ phase: failed ? 'error' : 'closed', message });
    if (this.opened) {
      const vid = this.opened.voice_session_id;
      try {
        // Reconcile admissions for display only. Never replay an uncertain utterance.
        const snapshot = await this.gateway.liveVoiceSnapshot(this.sid, vid);
        const receipts = snapshot.receipts.filter((receipt) => receipt.voice_session_id === vid);
        for (const receipt of receipts) this.uncertainAdmissions.delete(receipt.utterance_id);
        this.update({
          reconciled: this.uncertainAdmissions.size === 0,
          receipts,
        });
      } catch {
        this.update({ reconciled: false });
      }
      try {
        await this.gateway.endLiveVoice(this.sid, vid);
      } catch {
        /* The gateway lease also expires. */
      }
    }
  }
}
