// @vitest-environment jsdom
import { afterEach, expect, it, vi } from 'vitest';
import { mockGateway } from '../test-gateway';
import { GatewayClient } from './gateway';
import { setSpeechAsrEngine, setSpeechGatewayVoice, setSpeechTtsEngine } from './storage';

afterEach(() => {
  vi.unstubAllGlobals();
});
it('uses authenticated HTTP lifecycle requests and sends only the one-use ticket to media', async () => {
  const gateway = mockGateway({ liveVoiceCapabilities: {}, startLiveVoice: {}, liveVoiceSnapshot: {}, endLiveVoice: {} });
  const client = new GatewayClient({
    url: 'https://gateway.example.com',
    token: 'test-only-token',
  });
  await client.liveVoiceCapabilities();
  await client.startLiveVoice('a/b', 'client-id', true);
  await client.liveVoiceSnapshot('a/b', 'voice-id');
  await client.endLiveVoice('a/b', 'voice-id');
  const params = { sid: 'a/b', vid: 'voice-id' };
  expect(gateway.calls).toMatchObject([
    { route: 'liveVoiceCapabilities' },
    { route: 'startLiveVoice', params: { sid: 'a/b' } },
    { route: 'liveVoiceSnapshot', params },
    { route: 'endLiveVoice', params },
  ]);
  expect(gateway.calls[1]?.body).toEqual({
    schema: 1,
    client_id: 'client-id',
    language: 'auto',
    privacy: 'local_speech',
    muted: true,
  });
  for (const { headers } of gateway.calls) expect(headers.get('Authorization')).toBe('Bearer test-only-token');
  expect(client.liveVoiceMediaUrl('/v1/sessions/a/voice/live/v/media')).toBe(
    'wss://gateway.example.com/v1/sessions/a/voice/live/v/media',
  );
  expect(() => client.liveVoiceMediaUrl('https://other.example.com/v1/sessions/a/media')).toThrow();
  expect(() => client.liveVoiceMediaUrl('/v1/sessions/a/media?token=secret')).toThrow();
  const prefixed = new GatewayClient({ url: 'https://gateway.example.com/vis' });
  expect(prefixed.liveVoiceMediaUrl('/v1/sessions/a/voice/live/v/media')).toBe(
    'wss://gateway.example.com/vis/v1/sessions/a/voice/live/v/media',
  );
});

it.each(['pl-PL', ])('detects speech independently of the device language: %s', async (language) => {
  vi.stubGlobal('navigator', { language });
  const gateway = mockGateway({ startLiveVoice: {} });
  const client = new GatewayClient({ url: 'https://gateway.example.com' });
  await client.startLiveVoice('a', 'client-id', false);
  expect(gateway.to('startLiveVoice')[0]?.body).toMatchObject({ language: 'auto' });
});

it('omits a saved preset for voice cloning', async () => {
  await setSpeechTtsEngine('zonos3-local');
  await setSpeechGatewayVoice('my-recording');
  const gateway = mockGateway({ startLiveVoice: {} });
  try {
    await new GatewayClient({ url: 'https://gateway.example.com' }).startLiveVoice('s', 'c', false);
    expect(gateway.calls.map((call) => call.route)).toEqual(['startLiveVoice']);
    expect(gateway.calls[0]?.body).not.toHaveProperty('voice_id');
  } finally {
    await setSpeechGatewayVoice(null);
    await setSpeechTtsEngine(null);
  }
});

it('uses offered provider engines and falls back to local speech for stale ones', async () => {
  await setSpeechAsrEngine('openai-codex/transcribe');
  await setSpeechTtsEngine('openai/gpt-4o-mini-tts');
  const gateway = mockGateway({
    liveVoiceCapabilities: { enabled: true, available: true,
      engines: { asr: { providers: ['openai-codex/transcribe'] }, tts: { providers: [] } } },
    startLiveVoice: {},
  });
  try {
    await new GatewayClient({ url: 'https://gateway.example.com' }).startLiveVoice('s', 'c', false);
    expect(gateway.to('startLiveVoice').map((call) => call.body)).toEqual([{ schema: 1, client_id: 'c', language: 'auto',
      privacy: 'provider_speech', muted: false, asr_engine: 'openai-codex/transcribe' }]);
  } finally {
    await setSpeechAsrEngine(null);
    await setSpeechTtsEngine(null);
  }
});

