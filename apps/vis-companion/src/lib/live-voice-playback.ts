import type { LiveVoiceAudio } from './live-voice-audio';
import type { VoiceEchoGuard } from './live-voice-dsp';
import { LIVE_VOICE_LIMITS as L } from './live-voice-protocol';

const CREDIT = (L.sample_rate * L.output_credit_ms) / 1000;

/** Felt: a soft attack and two overtones that fade faster than the fundamental. */
function felt(hz: number): Int16Array {
  const length = Math.round(0.28 * L.sample_rate);
  const wave = new Float64Array(length);
  let peak = 0;
  for (let i = 0; i < length; i++) {
    const t = i / L.sample_rate;
    const phase = 2 * Math.PI * hz * t;
    const attack = 1 - Math.exp(-t / 0.008);
    const fade = Math.min(1, (1 - i / length) * 6);
    wave[i] = attack ** 2 * fade ** 2 * (
      Math.sin(phase) * Math.exp(-t / 0.079) +
      0.34 * Math.sin(2.01 * phase) * Math.exp(-t / 0.052) +
      0.14 * Math.sin(3.92 * phase) * Math.exp(-t / 0.028)
    );
    peak = Math.max(peak, Math.abs(wave[i]));
  }
  return Int16Array.from(wave, (sample) => Math.round((2300 * sample) / peak));
}

const cues = { admitted: felt(147), speaking: felt(196) };
type Frame = { samples: Int16Array; played?: (count: number) => void };

/** Local cues share the speaker and echo reference, never the gateway's speech credit. */
export class VoicePlayback {
  private pending: Frame[] = [];
  private scheduled = 0;
  private speech = 0;
  private generation = 0;

  private readonly audio: LiveVoiceAudio;
  private readonly echo: VoiceEchoGuard;
  private readonly failed: () => void;

  constructor(audio: LiveVoiceAudio, echo: VoiceEchoGuard, failed: () => void) {
    this.audio = audio;
    this.echo = echo;
    this.failed = failed;
  }

  get active(): boolean {
    return this.scheduled > 0;
  }

  cue(name: keyof typeof cues): void {
    const pcm = cues[name];
    // Never build a backlog of cues behind speech.
    if (this.pending.length || this.scheduled + pcm.length > CREDIT) return;
    for (let i = 0; i < pcm.length; i += L.frame_samples)
      this.pending.push({ samples: pcm.subarray(i, i + L.frame_samples) });
    this.drain();
  }

  play(samples: Int16Array, played: (count: number) => void): void {
    this.speech += samples.length;
    if (this.speech > CREDIT) throw new Error('Voice output exceeded its credit.');
    this.pending.push({ samples, played });
    this.drain();
  }

  private drain(): void {
    const generation = this.generation;
    while (this.pending.length && this.scheduled + this.pending[0].samples.length <= CREDIT) {
      const { samples, played } = this.pending.shift()!;
      this.scheduled += samples.length;
      const rendered = this.echo.submitted(samples, this.audio.outputReferenceStartMs);
      let previous = 0;
      this.audio.play(samples, (count) => {
        if (generation !== this.generation) return;
        this.scheduled -= count - previous;
        if (played) this.speech -= count - previous;
        previous = count;
        rendered(count);
        played?.(count);
        if (this.pending.length) {
          try {
            this.drain();
          } catch {
            this.failed();
          }
        }
      });
    }
  }

  stop(): void {
    this.pending = [];
    this.audio.stopOutput();
    this.echo.stopOutput();
    this.generation++;
    this.scheduled = this.speech = 0;
  }
}
