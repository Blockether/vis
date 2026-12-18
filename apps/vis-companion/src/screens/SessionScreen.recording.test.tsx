// @vitest-environment jsdom
import { fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { renderSessionScreen } from './session-screen-harness';

vi.mock('../lib/native-recording', () => ({
  recordMedia: (kind: string) => Promise.resolve(new Blob(['abc'], { type: kind === 'audio' ? 'audio/wav' : 'video/mp4' })),
}));

afterEach(() => vi.unstubAllGlobals());

function renderRecorder(video = false, voice = false) {
  vi.stubGlobal('URL', class extends URL {
    static createObjectURL() { return 'blob:recording'; }
    static revokeObjectURL() {}
  });
  const pref = { provider: 'openai-codex', model: 'gpt-6.3-astra' };
  const fleet = [
    { id: pref.provider, status: { auth_state: 'unverified', is_authenticated: false }, models: [pref.model], is_default: true, default_model: pref.model,
      model_details: [{ name: pref.model, recording_inputs: ['audio'] }] },
    { id: 'openrouter', models: ['video-model'], status: { is_authenticated: video },
      model_details: [{ name: 'video-model', recording_inputs: ['video'] }] },
  ];
  const caps = { features: {
    voice: voice ? { enabled: true, model: { status: 'ready' } } : { enabled: false, model: { status: 'unavailable' } },
    attachments: { enabled: true, max_files: 4, max_file_bytes: 4096, max_audio_bytes: 4096,
      max_video_bytes: 4096, media_types: ['audio/wav', 'video/mp4'] },
  } };
  const submitTurn = vi.fn().mockResolvedValue({ turn_id: 'media' });
  const setSessionModel = vi.fn(async (_sid, provider, model) => ({ provider, model }));
  const transcribeVoice = vi.fn();
  const stageTurnAttachment = vi.fn();
  renderSessionScreen({ subscriptions: {
    subscribeConnection: (listen: (live: boolean) => void) => { listen(true); return () => {}; },
  }, client: {
    cachedCapabilities: () => caps, capabilities: async () => caps,
    cachedDefaultModel: () => pref, defaultModel: async () => pref,
    cachedRouter: () => fleet, router: async () => fleet,
    transcribeVoice, setSessionModel, submitTurn, stageTurnAttachment,
  } });
  return { submitTurn, transcribeVoice, setSessionModel, stageTurnAttachment };
}

it('keeps file uploads but hides recording on an insecure page', async () => {
  vi.stubGlobal('isSecureContext', false);
  renderRecorder(true);
  await screen.findByLabelText('Choose attachment files');
  expect(screen.queryAllByRole('button', { name: /^Record / })).toHaveLength(0);
});

it('records audio from the + menu and sends it without dictation', async () => {
  const { submitTurn, transcribeVoice, stageTurnAttachment } = renderRecorder();
  expect(screen.queryByRole('button', { name: 'Record audio' })).toBeNull();
  fireEvent.click(await screen.findByRole('button', { name: 'Choose photos, clips, recordings or files' }));
  expect(screen.queryByText('Record video')).toBeNull();
  fireEvent.click(screen.getByText('Record audio'));
  fireEvent.click(await screen.findByText('Attach recording'));
  await waitFor(() => expect(stageTurnAttachment).toHaveBeenCalled());
  fireEvent.click(screen.getByLabelText('Send message'));
  await waitFor(() => expect(submitTurn).toHaveBeenCalled());
  expect(submitTurn.mock.calls[0][2].attachments).toMatchObject([
    { media_type: 'audio/wav', native_input: true, base64: 'data:audio/wav;base64,YWJj' },
  ]);
  expect(transcribeVoice).not.toHaveBeenCalled();
});

it('names the other provider and switches only when attaching video', async () => {
  const { setSessionModel, stageTurnAttachment } = renderRecorder(true);
  const plus = await screen.findByRole('button', { name: 'Choose photos, clips, recordings or files' });
  expect(screen.queryByRole('button', { name: /Record (camera|video|screen)/ })).toBeNull();
  fireEvent.click(plus);
  expect(screen.getByText('Choose file')).toBeTruthy();
  expect(screen.queryByText('Record screen')).toBeNull();
  fireEvent.click(screen.getByText('Record video'));
  expect(screen.queryByRole('dialog', { name: 'Attach' })).toBeNull();
  await screen.findByText(/switches the session to openrouter/);
  expect(setSessionModel).not.toHaveBeenCalled();
  fireEvent.click(screen.getByText('Attach recording'));
  await waitFor(() => expect(setSessionModel).toHaveBeenCalledWith('s1', 'openrouter', 'video-model'));
  await waitFor(() => expect(stageTurnAttachment).toHaveBeenCalledWith('s1', expect.objectContaining({
    media_type: 'video/mp4', native_input: true,
  })));
});

// Reported: on a model that takes audio the microphone opened a recorder instead of dictating.
it('keeps the microphone for dictation on a model that takes audio', async () => {
  renderRecorder(false, true);
  const mic = await screen.findByRole('button', { name: 'Dictate message' });
  fireEvent.click(mic);
  expect(screen.queryByText('Recording audio')).toBeNull();
  expect(screen.queryByText('Attach recording')).toBeNull();
});
