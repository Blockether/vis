import { LIVE_VOICE_LIMITS } from './lib/live-voice-protocol';
import type { VoiceLiveCapabilities } from './lib/wire.generated';

/** The live voice capabilities of a gateway whose engines are ready. */
export function voiceCapabilities(over: Partial<VoiceLiveCapabilities> = {}): VoiceLiveCapabilities {
  return {
    enabled: true,
    available: true,
    reason: null,
    limits: LIVE_VOICE_LIMITS,
    engines: null,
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
