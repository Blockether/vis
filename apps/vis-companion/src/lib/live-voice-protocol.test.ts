import { describe, expect, it } from 'vitest';
import {
  decodeVoiceFrame,
  encodeVoiceFrame,
  encodeLiveVoiceControl,
  parseLiveVoiceEvent,
  LIVE_VOICE_LIMITS as L,
} from './live-voice-protocol';
import { VoiceResampler } from './live-voice-dsp';

describe('live voice binary contract', () => {
  it('uses the shared little-endian header and signed PCM', () => {
    const frame = {
      generation: 7,
      streamId: 9,
      sampleOffset: 1440,
      samples: Int16Array.from([-32768, -1, 0, 32767]),
    };
    const encoded = encodeVoiceFrame(frame);
    expect(encoded.byteLength).toBe(L.header_bytes + 8);
    expect(new DataView(encoded).getUint32(8, true)).toBe(1440);
    expect(decodeVoiceFrame(encoded)).toEqual(frame);
  });
  it('rejects empty, odd, truncated and oversized frames', () => {
    const packet = encodeVoiceFrame({
      generation: 1,
      streamId: 1,
      sampleOffset: 0,
      samples: new Int16Array(480),
    });
    expect(() => decodeVoiceFrame(packet.slice(0, L.header_bytes))).toThrow();
    expect(() => decodeVoiceFrame(packet.slice(0, L.header_bytes + 3))).toThrow();
    expect(() => decodeVoiceFrame(new ArrayBuffer(3))).toThrow();
    expect(() => decodeVoiceFrame(new ArrayBuffer(packet.byteLength + 2))).toThrow();
    expect(() =>
      encodeVoiceFrame({
        generation: 0,
        streamId: 0,
        sampleOffset: 0,
        samples: new Int16Array(481),
      }),
    ).toThrow();
  });
  it('accepts a capability that this client does not know', () => {
    const state = {
      voice_session_id: 'v', capture_generation: 1, output_epoch: 1, capture: 'live',
      utterance: 'idle', agent: 'idle', output: 'idle',
    };
    const ready = { type: 'session.ready', state, capabilities: { later: true }, limits: {} };
    expect(parseLiveVoiceEvent(JSON.stringify(ready))).toEqual(ready);
    expect(() => parseLiveVoiceEvent(JSON.stringify({ ...ready, later: true }))).toThrow();
  });
  it('validates events and controls from the canonical schema', () => {
    expect(
      parseLiveVoiceEvent(
        JSON.stringify({
          type: 'transcript',
          utterance_id: 1,
          revision: 0,
          text: 'Hello',
          final: false,
        }),
      ).type,
    ).toBe('transcript');
    expect(() => parseLiveVoiceEvent('{"type":"task.cancel"}')).toThrow();
    expect(() =>
      parseLiveVoiceEvent(
        JSON.stringify({
          type: 'transcript',
          utterance_id: -1,
          revision: 0,
          text: 'Hello',
          final: false,
        }),
      ),
    ).toThrow();
    expect(() => encodeLiveVoiceControl({ type: 'heartbeat', token: 'extra' })).toThrow();
    // The gateway finds speech: a client cannot open an utterance.
    expect(parseLiveVoiceEvent('{"type":"utterance.started","utterance_id":3}').type).toBe(
      'utterance.started',
    );
    expect(() =>
      encodeLiveVoiceControl({ type: 'utterance.start', capture_generation: 1, utterance_id: 1 }),
    ).toThrow();
    expect(() =>
      encodeLiveVoiceControl(JSON.parse('{"type":"heartbeat","constructor":{}}')),
    ).toThrow();
    expect(() => parseLiveVoiceEvent(' '.repeat(L.max_control_bytes + 1))).toThrow();
  });
});

describe('continuous capture', () => {
  it.each([44100, 96000])('has no per-block rounding drift at %i Hz', (rate) => {
    const resampler = new VoiceResampler(rate);
    let count = 0;
    const total = rate * 5;
    for (let offset = 0; offset < total; offset += 128) {
      const frames = resampler.push(new Float32Array(Math.min(128, total - offset)).fill(0.25));
      count += frames.reduce((sum, frame) => sum + frame.length, 0);
      for (const frame of frames) expect(frame[10]).toBe(8192);
    }
    expect(Math.abs(count - 24000 * 5)).toBeLessThanOrEqual(L.frame_samples);
  });
  it('keeps interpolation continuous across arbitrary block boundaries', () => {
    const samples = Float32Array.from({ length: 44100 }, (_, i) => Math.sin(i / 20));
    const whole = new VoiceResampler(44100).push(samples).flatMap((frame) => [...frame]);
    const split = new VoiceResampler(44100);
    const parts: number[] = [];
    for (let i = 0; i < samples.length; i += 113)
      parts.push(...split.push(samples.slice(i, i + 113)).flatMap((frame) => [...frame]));
    expect(parts).toEqual(whole);
  });
});
