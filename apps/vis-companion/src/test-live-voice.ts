import { LIVE_VOICE_LIMITS } from './lib/live-voice-protocol';
import type { VoiceLiveCapabilities } from './lib/wire.generated';

/** The live voice capabilities of a gateway whose engines are ready. */
export function voiceCapabilities(over: Partial<VoiceLiveCapabilities> = {}): VoiceLiveCapabilities {
  return {
    enabled: true,
    available: true,
    reason: null,
    limits: LIVE_VOICE_LIMITS,
    engines: {
      available: true,
      asr: {
        available: true,
        engine: 'gigaam-local',
        sample_rate: 24_000,
        max_samples: 720_000,
        providers: [],
        languages: ['en', 'pl'],
        concurrency: 1,
        abort_bound_ms: null,
      },
      tts: {
        available: true,
        engine: 'zonos3-local',
        sample_rate: 24_000,
        providers: [],
        max_characters: 600,
        concurrency: 1,
        abort_bound_ms: null,
      },
    },
    profile: {
      language: 'en',
      privacy: 'local_speech',
      concurrency: 1,
      clients: ['companion_desktop'],
      mobile_qualified: false,
      playback_precision: 'rendered_minus_latency',
    },
    ...over,
  };
}
