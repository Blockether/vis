// @vitest-environment jsdom
import { beforeEach, describe, expect, it, onTestFinished, vi } from 'vitest';
import { act, fireEvent, screen, waitFor } from '@testing-library/react';

const voice = vi.hoisted(() => ({
  stop: vi.fn<() => Promise<Blob>>(),
  cancel: vi.fn<() => Promise<void>>(),
}));

vi.mock('@/lib/voice', async (importOriginal) => ({
  ...(await importOriginal<typeof import('@/lib/voice')>()),
  startWavRecording: vi.fn(() =>
    Promise.resolve({ stop: voice.stop, cancel: voice.cancel, isCapturing: () => true }),
  ),
}));

vi.mock('@/lib/pending-voice', () => ({
  clearPendingVoice: vi.fn(() => Promise.resolve()),
  readPendingVoice: vi.fn(() => Promise.resolve(null)),
  savePendingVoice: vi.fn(() => Promise.resolve()),
}));

vi.mock('@/lib/live-voice-audio', () => ({
  liveVoiceDeviceReason: () => null,
  liveVoiceNeedsVerification: () => false,
  createLiveVoiceAudio: vi.fn(),
}));

import { claimLiveVoice, updateLiveVoice } from '@/lib/live-voice-owner';
import { GatewayClient } from '@/lib/gateway';
import { LiveVoiceSession, type LiveVoiceView } from '@/lib/live-voice';
import { sessionFixture, renderSessionScreen } from './session-screen-harness';
import { readPendingVoice, savePendingVoice } from '@/lib/pending-voice';
import { startWavRecording } from '@/lib/voice';
import { clearDraftMessage, draftMessageKey } from '@/lib/draft-messages';
import { skipWaits } from '@/test-clock';
import { voiceCapabilities } from '@/test-live-voice';

const capabilities = {
  version: 1,
  features: {
    voice: { enabled: true, model: { status: 'ready' } },
    attachments: { max_files: 8, media_types: ['image/*'] },
  },
};

async function startDictation() {
  const transcribeVoice = vi.fn<() => Promise<{ text: string; speechDetected?: boolean }>>().mockResolvedValue({ text: 'Spoken words' });
  const { rerenderSession } = renderSessionScreen({
    client: {
      cachedCapabilities: () => capabilities,
      capabilities: () => Promise.resolve(capabilities),
      voiceModel: () => Promise.resolve({ status: 'ready' }),
      transcribeVoice,
    },
  });
  fireEvent.click(await screen.findByRole('button', { name: /^Dictate message/ }));
  return { rerenderSession, transcribeVoice, mic: await screen.findByRole('button', { name: 'Finish dictation' }) };
}

const editor = () => screen.getByLabelText('Message Vis') as HTMLTextAreaElement;

// Reported: a long press on the microphone during dictation switched to voice
// conversation, and the dictated words were lost. Any press during a recording
// finishes it and keeps the mode.
describe('a press on the microphone during dictation', () => {
  beforeEach(() => {
    clearDraftMessage(draftMessageKey('http://gateway.example.com', 's1'));
    voice.stop.mockReset().mockResolvedValue(new Blob([new Uint8Array(44)], { type: 'audio/wav' }));
    voice.cancel.mockReset().mockResolvedValue(undefined);
  });

  it('uses one local socket for the preview, pause and Stop without a WAV upload', async () => {
    const local = { ...capabilities, features: { ...capabilities.features,
      voice: { enabled: true, model: { status: 'ready', engine: 'gigaam-local' } } } };
    const audio: number[] = [];
    const socket = {
      readyState: 1, close: vi.fn(), onmessage: (_: MessageEvent) => {}, onclose: () => {},
      send(value: Int16Array | string) {
        if (typeof value !== 'string') {
          audio.push(...value);
          queueMicrotask(() => socket.onmessage(new MessageEvent('message', { data: JSON.stringify({
            sample_offset: audio.length, phrase: 0, final: false, text: 'Draft', speech_detected: true,
          }) })));
          return;
        }
        const request = JSON.parse(value);
        const text = request.final ? (audio.length === 4 ? 'First.' : 'Last.') : 'Draft';
        queueMicrotask(() => socket.onmessage(new MessageEvent('message', {
          data: JSON.stringify({ ...request, text, speech_detected: true }),
        })));
      },
    };
    const openDictation = vi.fn(async () => socket as unknown as WebSocket);
    const transcribeVoice = vi.fn();
    renderSessionScreen({ client: {
      cachedCapabilities: () => local, capabilities: async () => local,
      voiceModel: async () => local.features.voice.model, openDictation, transcribeVoice,
    } });
    const wav = (samples: number[]) => new Blob([new Uint8Array(44), new Int16Array(samples)]);
    voice.stop.mockResolvedValue(wav([4, 5]));
    fireEvent.click(await screen.findByRole('button', { name: /^Dictate message/ }));
    const mic = await screen.findByRole('button', { name: 'Finish dictation' });
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    const signal = new AbortController().signal;
    await act(async () => options!.onStream!(new Int16Array([1, 2, 3, 4]), 0));
    await act(async () => options!.onSegment!(wav([1, 2, 3]), signal));
    fireEvent.click(mic);
    await waitFor(() => expect(editor().value).toBe('First. Last.'));
    expect(openDictation).toHaveBeenCalledOnce();
    expect(socket.close).toHaveBeenCalledOnce();
    expect(audio).toEqual([1, 2, 3, 4, 5]);
    expect(transcribeVoice).not.toHaveBeenCalled();
  });

  // Reported: the text did not flow. It stopped, and could jump back, at the end of each phrase.
  it('keeps every word and writes the next phrase while a final is on its way', async () => {
    const local = { ...capabilities, features: { ...capabilities.features,
      voice: { enabled: true, model: { status: 'ready', engine: 'gigaam-local' } } } };
    const socket = { readyState: 1, close: vi.fn(), onmessage: (_: MessageEvent) => {}, onclose: () => {}, send: vi.fn() };
    const reply = (row: object) => act(async () => socket.onmessage(new MessageEvent('message', {
      data: JSON.stringify({ speech_detected: true, ...row }),
    })));
    renderSessionScreen({ client: {
      cachedCapabilities: () => local, capabilities: async () => local,
      voiceModel: async () => local.features.voice.model, openDictation: async () => socket as unknown as WebSocket,
    } });
    fireEvent.click(await screen.findByRole('button', { name: /^Dictate message/ }));
    await screen.findByRole('button', { name: 'Finish dictation' });
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onStream!(new Int16Array(30000), 0));
    await reply({ sample_offset: 10000, phrase: 0, final: false, text: 'raz dwa' });
    await reply({ sample_offset: 30000, phrase: 0, final: false, text: 'raz dwa trzy cztery' });
    const segment = options!.onSegment!(
      new Blob([new Uint8Array(44), new Int16Array(10000)]), new AbortController().signal,
    );
    await waitFor(() => expect(socket.send).toHaveBeenCalledWith(expect.stringContaining('"final":true')));
    expect(editor().value).toBe('raz dwa trzy cztery');
    // The next phrase starts again with one word. Nothing on screen may go away.
    await reply({ sample_offset: 5000, phrase: 1, final: false, text: 'trzy' });
    expect(editor().value).toBe('raz dwa trzy cztery');
    await reply({ sample_offset: 25000, phrase: 1, final: false, text: 'trzy cztery pięć' });
    expect(editor().value).toBe('raz dwa trzy cztery pięć');
    await reply({ sample_offset: 10000, phrase: 0, final: true, text: 'Raz, dwa.' });
    await act(async () => segment);
    expect(editor().value).toBe('Raz, dwa. trzy cztery pięć');
    await reply({ sample_offset: 28000, phrase: 1, final: false, text: 'trzy cztery pięć sześć' });
    expect(editor().value).toBe('Raz, dwa. trzy cztery pięć sześć');
  });

  // The final can have fewer words than the preview. In silence no later reading replaces the rest.
  it('leaves no gray word behind when the final joins two words', async () => {
    const local = { ...capabilities, features: { ...capabilities.features,
      voice: { enabled: true, model: { status: 'ready', engine: 'gigaam-local' } } } };
    const socket = { readyState: 1, close: vi.fn(), onmessage: (_: MessageEvent) => {}, onclose: () => {}, send: vi.fn() };
    const reply = (row: object) => act(async () => socket.onmessage(new MessageEvent('message', {
      data: JSON.stringify({ speech_detected: true, ...row }),
    })));
    renderSessionScreen({ client: {
      cachedCapabilities: () => local, capabilities: async () => local,
      voiceModel: async () => local.features.voice.model, openDictation: async () => socket as unknown as WebSocket,
    } });
    fireEvent.click(await screen.findByRole('button', { name: /^Dictate message/ }));
    await screen.findByRole('button', { name: 'Finish dictation' });
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onStream!(new Int16Array(30000), 0));
    await reply({ sample_offset: 20000, phrase: 0, final: false, text: 'wrzuć to na git hub' });
    const segment = options!.onSegment!(
      new Blob([new Uint8Array(44), new Int16Array(25000)]), new AbortController().signal,
    );
    await waitFor(() => expect(socket.send).toHaveBeenCalledWith(expect.stringContaining('"final":true')));
    await reply({ sample_offset: 25000, phrase: 0, final: true, text: 'Wrzuć to na GitHub.' });
    await act(async () => segment);
    expect(editor().value).toBe('Wrzuć to na GitHub.');
  });

  // The preview read on while the speaker was quiet, so its last reading ends after the cut.
  it('leaves no gray word behind when the preview is ahead of a phrase that ends in silence', async () => {
    const { transcribeVoice } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    const signal = new AbortController().signal;
    transcribeVoice.mockResolvedValueOnce({ text: 'wrzuć to na git hub' });
    await act(async () => options!.onPreview!(new Blob(['phrase and silence']), signal));
    transcribeVoice.mockResolvedValueOnce({ text: 'Wrzuć to na GitHub.' });
    await act(async () => options!.onSegment!(new Blob(['phrase']), signal, true));
    expect(editor().value).toBe('Wrzuć to na GitHub.');
  });

  it('captures on press and does not stop again on the trailing click', async () => {
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      voiceModel: async () => ({ status: 'ready' }),
    } });
    const mic = await screen.findByRole('button', { name: /^Dictate message/ });
    const starts = vi.mocked(startWavRecording).mock.calls.length;
    fireEvent(mic, new MouseEvent('pointerdown', { button: 0, bubbles: true }));
    expect(startWavRecording).toHaveBeenCalledTimes(starts + 1);
    fireEvent.pointerUp(mic);
    await screen.findByRole('button', { name: 'Finish dictation' });
    fireEvent.click(mic);
    expect(voice.stop).not.toHaveBeenCalled();
  });

  describe('with the pointer over the microphone', () => {
    const hover = async () => {
      const openDictation = vi.fn(async () => ({ readyState: 1, close: vi.fn(), send: vi.fn() }) as unknown as WebSocket);
      const local = { ...capabilities, features: { ...capabilities.features,
        voice: { enabled: true, model: { status: 'ready', engine: 'gigaam-local' } } } };
      Object.defineProperty(navigator, 'permissions', {
        configurable: true, value: { query: async () => ({ state: 'granted' }) },
      });
      onTestFinished(() => { Reflect.deleteProperty(navigator, 'permissions'); });
      renderSessionScreen({ client: {
        cachedCapabilities: () => local, capabilities: async () => local,
        voiceModel: async () => local.features.voice.model, openDictation,
      } });
      const mic = await screen.findByRole('button', { name: /^Dictate message/ });
      await act(async () => {});
      const starts = vi.mocked(startWavRecording).mock.calls.length;
      const enter = () => fireEvent(mic, Object.assign(new MouseEvent('pointerover', { bubbles: true }), { pointerType: 'mouse' }));
      const leave = () => fireEvent(mic, Object.assign(new MouseEvent('pointerout', { bubbles: true }), { pointerType: 'mouse' }));
      const press = () => {
        fireEvent(mic, new MouseEvent('pointerdown', { button: 0, bubbles: true }));
        fireEvent.pointerUp(mic);
        fireEvent.click(mic);
      };
      enter();
      await waitFor(() => expect(startWavRecording).toHaveBeenCalledTimes(starts + 1));
      return { mic, starts, openDictation, enter, leave, press };
    };

    it('opens the microphone early, and only the press starts the dictation', async () => {
      const { mic, starts, openDictation, press } = await hover();
      const started = vi.fn();
      void vi.mocked(startWavRecording).mock.calls.at(-1)![0]!.start!.then(started);
      await act(async () => {});
      expect(started).not.toHaveBeenCalled();
      expect(openDictation).not.toHaveBeenCalled();
      expect(mic).toHaveAccessibleName(/^Dictate message/);
      press();
      await screen.findByRole('button', { name: 'Finish dictation' });
      expect(started).toHaveBeenCalledOnce();
      expect(openDictation).toHaveBeenCalledOnce();
      expect(startWavRecording).toHaveBeenCalledTimes(starts + 1);
      expect(voice.stop).not.toHaveBeenCalled();
    });

    it('starts from the keyboard while the pointer rests on the button', async () => {
      const { mic, starts } = await hover();
      fireEvent.click(mic);
      await screen.findByRole('button', { name: 'Finish dictation' });
      expect(startWavRecording).toHaveBeenCalledTimes(starts + 1);
    });

    it('closes the microphone when the pointer leaves', async () => {
      const { openDictation, leave } = await hover();
      leave();
      await waitFor(() => expect(voice.cancel).toHaveBeenCalledOnce());
      expect(openDictation).not.toHaveBeenCalled();
      expect(savePendingVoice).not.toHaveBeenCalled();
    });

    it('does not lose a press while the microphone of the last visit still closes', async () => {
      const closing = deferred<void>();
      voice.cancel.mockReturnValueOnce(closing.promise);
      const { starts, leave, press } = await hover();
      leave();
      await waitFor(() => expect(voice.cancel).toHaveBeenCalledOnce());
      press();
      await act(async () => closing.resolve());
      await screen.findByRole('button', { name: 'Finish dictation' });
      expect(startWavRecording).toHaveBeenCalledTimes(starts + 2);
    });
  });

  it('retries the tail after stop without repeating the committed phrase', async () => {
    skipWaits();
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    transcribeVoice.mockResolvedValueOnce({ text: 'Dobra, tak, tak.' })
      .mockRejectedValueOnce(new TypeError('Load failed'))
      .mockResolvedValueOnce({ text: 'Ostatnie słowo to pomarańcza.' });
    await act(async () => options!.onSegment!(new Blob(['first']), new AbortController().signal));
    fireEvent.click(mic);
    await screen.findByText(/Saved what you said/);
    expect(editor().value).toBe('Dobra, tak, tak.');
    await waitFor(() => expect(editor().value).toBe('Dobra, tak, tak. Ostatnie słowo to pomarańcza.'));
    expect(transcribeVoice).toHaveBeenCalledTimes(3);
    expect(screen.queryByText(/Saved what you said/)).not.toBeInTheDocument();
  });

  it('uses the reading still in flight at stop when the final pass is blank', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    const preview = deferred<{ text: string }>();
    transcribeVoice.mockReturnValueOnce(preview.promise).mockResolvedValueOnce({ text: '' });
    const pending = options!.onPreview!(new Blob(['tail']), new AbortController().signal);
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(1));
    fireEvent.click(mic);
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(2));
    await act(async () => {
      preview.resolve({ text: 'I ostatnie zdanie.' });
      await pending;
    });
    await screen.findByRole('button', { name: /^Dictate message/ });
    expect(editor().value).toBe('I ostatnie zdanie.');
  });

  it('ignores a superseded preview that returns after the final text', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    const preview = deferred<{ text: string }>();
    const controller = new AbortController();
    transcribeVoice.mockReturnValueOnce(preview.promise);
    const pending = options!.onPreview!(new Blob(['partial']), controller.signal);
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(1));
    controller.abort();
    fireEvent.click(mic);
    await waitFor(() => expect(editor().value).toBe('Spoken words'));
    preview.resolve({ text: 'Old reading' });
    await expect(pending).rejects.toMatchObject({ name: 'AbortError' });
    expect(editor().value).toBe('Spoken words');
  });

  it('does not show a previous session’s preview while retrying pending audio', async () => {
    const { transcribeVoice, rerenderSession } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onPreview!(new Blob(['partial']), new AbortController().signal));
    expect(editor().value).toBe('Spoken words');
    vi.mocked(readPendingVoice).mockResolvedValueOnce(new Blob(['other']));
    const retry = deferred<{ text: string }>();
    transcribeVoice.mockReturnValueOnce(retry.promise);
    rerenderSession('s2');
    fireEvent(window, new Event('online'));
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(2));
    expect(editor().value).toBe('');
    await act(async () => retry.resolve({ text: 'Other session' }));
  });

  it('offers the audio when Stop cannot decode detected speech', async () => {
    const { transcribeVoice, mic } = await startDictation();
    transcribeVoice.mockResolvedValueOnce({ text: '', speechDetected: true });
    fireEvent.click(mic);
    expect(await screen.findByRole('button', { name: 'Save audio' })).toBeVisible();
  });

  it('keeps a voiced segment in the buffer when recognition gives no words', async () => {
    const { transcribeVoice } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    transcribeVoice.mockResolvedValueOnce({ text: '', speechDetected: true });
    await expect(options!.onSegment!(new Blob(['speech']), new AbortController().signal))
      .rejects.toThrow(/speech/i);
  });

  it('waits for the last reading when a complete segment decodes blank', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    const preview = deferred<{ text: string }>();
    transcribeVoice.mockReturnValueOnce(preview.promise).mockResolvedValueOnce({ text: '' });
    const signal = new AbortController().signal;
    const pending = options!.onPreview!(new Blob(['partial']), signal);
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(1));
    const segment = options!.onSegment!(new Blob(['partial and pause']), signal);
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(2));
    await act(async () => {
      preview.resolve({ text: 'First phrase.' });
      await Promise.all([pending, segment]);
    });
    fireEvent.click(mic);
    await screen.findByRole('button', { name: /^Dictate message/ });
    expect(editor().value).toBe('First phrase. Spoken words');
  });

  it('never commits a longer preview as the result of a shorter cut', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    const signal = new AbortController().signal;
    transcribeVoice.mockResolvedValueOnce({ text: 'Tak, tak.' });
    await act(async () => options!.onPreview!(new Blob(['silence, speech']), signal));
    transcribeVoice.mockResolvedValueOnce({ text: '' });
    await act(async () => options!.onSegment!(new Blob(['silence']), signal));
    transcribeVoice.mockResolvedValueOnce({ text: 'Tak, tak.' });
    fireEvent.click(mic);
    await screen.findByRole('button', { name: /^Dictate message/ });
    expect(editor().value).toBe('Tak, tak.');
  });

  it('keeps recognised speech if the final decode returns no words', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onPreview!(new Blob(['partial']), new AbortController().signal));
    transcribeVoice.mockResolvedValueOnce({ text: '' });
    fireEvent.click(mic);
    await screen.findByRole('button', { name: /^Dictate message/ });
    expect(editor().value).toBe('Spoken words');
  });

  it('starts capture on press and cancels a drag without transcribing', async () => {
    const transcribeVoice = vi.fn();
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      transcribeVoice,
    } });
    const mic = await screen.findByRole('button', { name: /^Dictate message/ });
    const starts = vi.mocked(startWavRecording).mock.calls.length;
    fireEvent(mic, new MouseEvent('pointerdown', { button: 0, bubbles: true }));
    expect(startWavRecording).toHaveBeenCalledTimes(starts + 1);
    fireEvent.pointerCancel(mic);
    await waitFor(() => expect(voice.cancel).toHaveBeenCalledTimes(1));
    expect(transcribeVoice).not.toHaveBeenCalled();
  });

  it('keeps the preview in place while finishing the unheard tail without a progress banner', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onPreview!(new Blob(['partial']), new AbortController().signal));
    const final = deferred<{ text: string }>();
    transcribeVoice.mockReturnValueOnce(final.promise);
    fireEvent.click(mic);
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(2));
    expect(editor().value).toBe('Spoken words');
    expect(screen.queryByText(/Transcribing|Sending recording/)).not.toBeInTheDocument();
    await act(async () => final.resolve({ text: 'Spoken words and the last sentence.' }));
    expect(editor().value).toBe('Spoken words and the last sentence.');
  });

  it('replaces provisional words without persisting or appending them to the final draft', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    transcribeVoice.mockResolvedValueOnce({ text: 'Добра' });
    await act(async () => options!.onPreview!(new Blob(['partial']), new AbortController().signal));
    expect(editor().value).toBe('Добра');
    transcribeVoice.mockResolvedValueOnce({ text: 'Dobrze, i' });
    await act(async () => options!.onPreview!(new Blob(['more']), new AbortController().signal));
    expect(editor().value).toBe('Dobrze, i');
    expect(editor().querySelector('[data-dictation-reading]')).toHaveTextContent('Dobrze, i');
    transcribeVoice.mockResolvedValueOnce({ text: 'Dobrze, i teraz' });
    await act(async () => options!.onPreview!(new Blob(['next']), new AbortController().signal));
    expect(editor().querySelector('[data-dictation-reading]')).toHaveTextContent('Dobrze, i teraz');
    transcribeVoice.mockResolvedValueOnce({ text: 'Dobrze, i później' });
    fireEvent.click(mic);
    await waitFor(() => expect(editor().value).toBe('Dobrze, i później'));
    expect(editor().querySelector('[data-dictation-reading]')).toBeNull();
    expect(screen.queryByText('Добра')).not.toBeInTheDocument();
  });

  it('puts each recognised phrase into the draft before the finish tap', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    expect(options?.onSegment).toBeDefined();
    const phrase = new Blob(['first']);
    await act(async () => options!.onSegment!(phrase, new AbortController().signal));
    expect(editor().value).toBe('Spoken words');
    expect(voice.stop).not.toHaveBeenCalled();
    transcribeVoice.mockResolvedValueOnce({ text: 'next' });
    await act(async () => options!.onPreview!(new Blob(['partial']), new AbortController().signal));
    expect(editor().value).toBe('Spoken words next');
    // Only the words that can still change are gray.
    expect(editor()).toHaveClass('text-dialog-foreground');
    const reading = editor().querySelector('[data-dictation-reading]');
    expect(reading).toHaveTextContent(/^next$/);
    expect(reading).toHaveClass('text-dialog-hint');
    transcribeVoice.mockResolvedValueOnce({ text: 'next phrase' });
    fireEvent.click(mic);
    await waitFor(() => expect(editor().value).toBe('Spoken words next phrase'));
    expect(transcribeVoice).toHaveBeenCalledTimes(3);
  });

  // Reported: after the first sentence the text no longer flowed in, whole phrases just appeared.
  it('writes in a confirmed phrase that no preview has shown', async () => {
    const highlights = new Map<string, Set<Range>>();
    vi.stubGlobal('CSS', { ...globalThis.CSS, highlights });
    vi.stubGlobal('Highlight', class extends Set<Range> {
      constructor(...ranges: Range[]) { super(ranges); }
    });
    onTestFinished(() => { vi.unstubAllGlobals(); });
    // No frame may run: on a busy machine it writes the words before the test looks.
    vi.stubGlobal('requestAnimationFrame', () => 1);
    const { transcribeVoice } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    transcribeVoice.mockResolvedValueOnce({ text: 'Pierwsze zdanie.' });
    await act(async () => options!.onSegment!(new Blob(['first']), new AbortController().signal));
    expect(editor().value).toBe('Pierwsze zdanie.');
    expect([...(highlights.get('reveal-hidden') ?? [])].map(String).join('')).toBe('Pierwsze zdanie.');
  });

  it('keeps the words after a pause on screen when the phrase before it is confirmed', async () => {
    const { transcribeVoice } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    const signal = new AbortController().signal;
    transcribeVoice.mockResolvedValueOnce({ text: 'Pierwsze zdanie drugie już' });
    await act(async () => options!.onPreview!(new Blob(['first and more']), signal));
    transcribeVoice.mockResolvedValueOnce({ text: 'Pierwsze zdanie.' });
    await act(async () => options!.onSegment!(new Blob(['first']), signal));
    expect(editor().value).toBe('Pierwsze zdanie. drugie już');
    expect(editor().querySelector('[data-dictation-reading]')).toHaveTextContent(/^drugie już$/);
  });

  it('does not warn about missing words when the preview had them', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onPreview!(new Blob(['partial']), new AbortController().signal));
    transcribeVoice.mockResolvedValueOnce({ text: '', speechDetected: true });
    fireEvent.click(mic);
    await screen.findByRole('button', { name: /^Dictate message/ });
    expect(editor().value).toBe('Spoken words');
    expect(screen.queryByText(/may be incomplete/)).not.toBeInTheDocument();
  });

  it('does not upload a completed phrase twice or report a silent tail as failure', async () => {
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onSegment!(new Blob(['first']), new AbortController().signal));
    voice.stop.mockResolvedValueOnce(new Blob());
    fireEvent.click(mic);
    await screen.findByRole('button', { name: /^Dictate message/ });
    expect(editor().value).toBe('Spoken words');
    expect(transcribeVoice).toHaveBeenCalledTimes(1);
    expect(screen.queryByText(/No speech recognised/)).not.toBeInTheDocument();
  });

  it('does not say that nothing was captured when only the silence after the words had to wait', async () => {
    skipWaits();
    const { transcribeVoice, mic } = await startDictation();
    const options = vi.mocked(startWavRecording).mock.calls.at(-1)?.[0];
    await act(async () => options!.onSegment!(new Blob(['first']), new AbortController().signal, true));
    transcribeVoice.mockRejectedValueOnce(new TypeError('Load failed')).mockResolvedValue({ text: '' });
    fireEvent.click(mic);
    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(3));
    await screen.findByRole('button', { name: /^Dictate message/ });
    expect(editor().value).toBe('Spoken words');
    expect(screen.queryByText(/No speech recognised/)).not.toBeInTheDocument();
  });

  it('shows recording on the microphone without a second listening banner', async () => {
    await startDictation();
    expect(screen.queryByText(/tap the microphone again/i)).not.toBeInTheDocument();
    expect(editor()).toHaveAttribute('data-placeholder', 'Listening…');
    expect(editor()).toHaveClass('empty:before:-top-px');
  });

  it('finishes the dictation on a long press and does not switch the mode', async () => {
    skipWaits();
    const { transcribeVoice, mic } = await startDictation();

    fireEvent(mic, new MouseEvent('pointerdown', { button: 0, bubbles: true }));
    await act(() => new Promise((resolve) => setTimeout(resolve, 600)));
    fireEvent.pointerUp(mic, { button: 0 });
    fireEvent.click(mic);

    await waitFor(() => expect(transcribeVoice).toHaveBeenCalledTimes(1));
    await waitFor(() => expect(editor().value).toBe('Spoken words'));
    expect(voice.cancel).not.toHaveBeenCalled();
    expect(screen.getByRole('button', { name: /^Dictate message/ })).toBeInTheDocument();
  });

  it('finishes the dictation on a context menu press and ignores its trailing click', async () => {
    const { transcribeVoice, mic } = await startDictation();

    fireEvent.contextMenu(mic);
    fireEvent.click(mic);

    await waitFor(() => expect(editor().value).toBe('Spoken words'));
    expect(transcribeVoice).toHaveBeenCalledTimes(1);
    expect(voice.cancel).not.toHaveBeenCalled();
    expect(screen.getByRole('button', { name: /^Dictate message/ })).toBeInTheDocument();
  });
});

function deferred<T>() {
  let resolve!: (value: T) => void;
  let reject!: (reason: Error) => void;
  const promise = new Promise<T>((done, fail) => {
    resolve = done;
    reject = fail;
  });
  return { promise, resolve, reject };
}

// Regression: pending dictation can release WebKit audio after native voice starts.
describe('dictation acquisition ownership', () => {
  beforeEach(() => {
    vi.mocked(startWavRecording).mockClear();
  });

  it('ignores a late microphone failure after navigation', async () => {
    const acquisition = deferred<Awaited<ReturnType<typeof startWavRecording>>>();
    vi.mocked(startWavRecording).mockReturnValueOnce(acquisition.promise);
    const view = renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
    } });
    fireEvent.click(await screen.findByRole('button', { name: /Dictate message/ }));
    view.rerenderSession('s2');
    await act(async () => acquisition.reject(new Error('Old microphone failed')));
    expect(screen.queryByText('Old microphone failed')).not.toBeInTheDocument();
    expect(editor()).not.toHaveAttribute('aria-placeholder', 'Starting microphone…');
    expect(screen.getByRole('button', { name: /Dictate message/ })).toBeInTheDocument();
  });

  // User report: hands-free started without a voice. It now downloads first, in a row of its own.
  // User report: nobody could write a message during the download.
  it('shows the download of the voice in a row and keeps the composer free', async () => {
    const caps = voiceCapabilities();
    caps.engines.tts.available = false;
    const startLiveVoice = vi.fn();
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      liveVoiceCapabilities: async () => caps,
      speechModel: async () => ({ status: 'downloading', engine: 'pokka-local', progress: 42 }),
      startLiveVoice,
    } });
    const start = await screen.findByRole('button', { name: 'Start hands-free voice' });
    fireEvent.change(editor(), { target: { value: '' } });
    fireEvent.click(start);
    expect(await screen.findByRole('progressbar', { name: 'Downloading voice model' })).toHaveAttribute('aria-valuenow', '42');
    expect(editor()).toHaveAttribute('contenteditable', 'true');
    fireEvent.change(editor(), { target: { value: 'Written meanwhile' } });
    expect(screen.getByRole('button', { name: 'Send message' })).toBeEnabled();
    expect(screen.queryByRole('button', { name: 'Start hands-free voice' })).not.toBeInTheDocument();
    expect(startLiveVoice).not.toHaveBeenCalled();
    fireEvent.click(screen.getByRole('button', { name: 'End voice mode' }));
    await waitFor(() => expect(screen.queryByRole('progressbar')).not.toBeInTheDocument());
    expect(editor().value).toBe('Written meanwhile');
  });

  it('does not start hands-free over a draft written during the download', async () => {
    const caps = voiceCapabilities();
    caps.engines.tts.available = false;
    const startLiveVoice = vi.fn();
    let status = 'downloading';
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      liveVoiceCapabilities: async () => caps,
      speechModel: async () => ({ status, engine: 'pokka-local', progress: 42 }),
      startLiveVoice,
    } });
    const start = await screen.findByRole('button', { name: 'Start hands-free voice' });
    fireEvent.change(editor(), { target: { value: '' } });
    fireEvent.click(start);
    await screen.findByRole('progressbar', { name: 'Downloading voice model' });
    fireEvent.change(editor(), { target: { value: 'Written meanwhile' } });
    status = 'ready';
    expect(await screen.findByText(/Voice is ready/, undefined, { timeout: 3000 })).toBeVisible();
    expect(startLiveVoice).not.toHaveBeenCalled();
    expect(editor().value).toBe('Written meanwhile');
    expect(await screen.findByRole('button', { name: 'Start hands-free voice' })).toBeEnabled();
  });

  // User question: what shows when both models download at once?
  it('shows both downloads when both models are missing', async () => {
    const listening = { status: 'downloading', engine: 'gigaam-local', progress: 10 };
    const both = { ...capabilities, features: { ...capabilities.features, voice: { enabled: true, model: listening } } };
    const caps = voiceCapabilities();
    caps.engines.tts.available = false;
    renderSessionScreen({ client: {
      cachedCapabilities: () => both,
      capabilities: async () => both,
      voiceModel: async () => listening,
      liveVoiceCapabilities: async () => caps,
      speechModel: async () => ({ status: 'downloading', engine: 'pokka-local', progress: 42 }),
    } });
    const start = await screen.findByRole('button', { name: 'Start hands-free voice' });
    fireEvent.change(editor(), { target: { value: '' } });
    fireEvent.click(start);
    expect(await screen.findByRole('progressbar', { name: 'Downloading voice model' })).toHaveAttribute('aria-valuenow', '42');
    expect(screen.getByRole('progressbar', { name: 'Downloading transcription model' })).toHaveAttribute('aria-valuenow', '10');
  });

  it('shows the download of the transcription model after a press on the microphone', async () => {
    const absent = { ...capabilities, features: { ...capabilities.features,
      voice: { enabled: true, model: { status: 'absent' } } } };
    vi.mocked(startWavRecording).mockResolvedValueOnce({ stop: voice.stop, cancel: voice.cancel, isCapturing: () => true });
    renderSessionScreen({ client: {
      cachedCapabilities: () => absent,
      capabilities: async () => absent,
      voiceModel: async () => ({ status: 'downloading', engine: 'gigaam-local', progress: 10 }),
    } });
    fireEvent.click(await screen.findByRole('button', { name: /Dictate message/ }));
    expect(await screen.findByRole('progressbar', { name: 'Downloading transcription model' })).toHaveAttribute('aria-valuenow', '10');
    expect(editor()).toHaveAttribute('contenteditable', 'true');
    fireEvent.change(editor(), { target: { value: 'Written meanwhile' } });
    await waitFor(() => expect(screen.getByRole('button', { name: 'Send message' })).toBeEnabled());
  });

  it('waits for pending recorder cancellation before requesting hands-free', async () => {
    const acquisition = deferred<Awaited<ReturnType<typeof startWavRecording>>>();
    const cleanup = deferred<void>();
    const cancel = vi.fn(() => cleanup.promise);
    vi.mocked(startWavRecording).mockReturnValueOnce(acquisition.promise);
    const liveVoiceCapabilities = vi.fn(async () => ({ enabled: false, available: false }));
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      liveVoiceCapabilities,
    } });
    const mic = await screen.findByRole('button', { name: /Dictate message/ });
    fireEvent.change(editor(), { target: { value: '' } });
    fireEvent.click(mic);
    fireEvent.click(screen.getByRole('button', { name: 'Start hands-free voice' }));
    await act(async () => {});
    expect(liveVoiceCapabilities).not.toHaveBeenCalled();
    await act(async () => acquisition.resolve({ stop: voice.stop, cancel, isCapturing: () => true }));
    await waitFor(() => expect(cancel).toHaveBeenCalledTimes(1));
    expect(liveVoiceCapabilities).not.toHaveBeenCalled();
    await act(async () => cleanup.resolve());
    await waitFor(() => expect(liveVoiceCapabilities).toHaveBeenCalledTimes(1));
    expect(screen.queryByRole('button', { name: 'Finish dictation' })).not.toBeInTheDocument();
  });

  it('waits for a pending model lookup and recorder release before native startup', async () => {
    const lookup = deferred<{ status: string }>();
    const cleanup = deferred<void>();
    const modelCapabilities = {
      ...capabilities,
      features: { ...capabilities.features, voice: { enabled: true, model: { status: 'absent' } } },
    };
    const cancel = vi.fn(() => cleanup.promise);
    vi.mocked(startWavRecording).mockResolvedValueOnce({ stop: voice.stop, cancel, isCapturing: () => true });
    const voiceModel = vi.fn(() => lookup.promise);
    const liveVoiceCapabilities = vi.fn(async () => ({ enabled: false, available: false }));
    renderSessionScreen({ client: {
      cachedCapabilities: () => modelCapabilities,
      capabilities: async () => modelCapabilities,
      voiceModel,
      liveVoiceCapabilities,
    } });
    const mic = await screen.findByRole('button', { name: /Dictate message/ });
    fireEvent.change(editor(), { target: { value: '' } });
    fireEvent.click(mic);
    await waitFor(() => expect(voiceModel).toHaveBeenCalledWith({ start: true, engine: null }));
    // Starting shows in the draft's placeholder, and the microphone turns yellow.
    expect(editor()).toHaveAttribute('aria-placeholder', 'Starting microphone…');
    expect(screen.queryByText('Starting microphone…')).not.toBeInTheDocument();
    expect(screen.getByRole('button', { name: 'Starting microphone' })).toHaveClass('text-dialog-hint');
    fireEvent.click(screen.getByRole('button', { name: 'Start hands-free voice' }));
    await act(async () => {});
    expect(liveVoiceCapabilities).not.toHaveBeenCalled();
    await act(async () => lookup.resolve({ status: 'ready' }));
    await waitFor(() => expect(cancel).toHaveBeenCalledTimes(1));
    expect(liveVoiceCapabilities).not.toHaveBeenCalled();
    await act(async () => cleanup.resolve());
    await waitFor(() => expect(liveVoiceCapabilities).toHaveBeenCalledTimes(1));
    expect(screen.queryByRole('button', { name: 'Finish dictation' })).not.toBeInTheDocument();
  });

  it('waits across unmount for old acquisition and cleanup before a Talk link starts native voice', async () => {
    const acquisition = deferred<Awaited<ReturnType<typeof startWavRecording>>>();
    const cleanup = deferred<void>();
    const cancel = vi.fn(() => cleanup.promise);
    vi.mocked(startWavRecording).mockReturnValueOnce(acquisition.promise);
    const client = {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
    };
    const previous = renderSessionScreen({ client });
    fireEvent.click(await screen.findByRole('button', { name: /Dictate message/ }));
    previous.unmount();
    const liveVoiceCapabilities = vi.fn(async () => ({ enabled: false, available: false }));
    renderSessionScreen({ client: { ...client, liveVoiceCapabilities }, talk: 'new-screen' });
    await act(async () => {});
    expect(liveVoiceCapabilities).not.toHaveBeenCalled();
    await act(async () => acquisition.resolve({ stop: voice.stop, cancel, isCapturing: () => true }));
    await waitFor(() => expect(cancel).toHaveBeenCalledTimes(1));
    expect(liveVoiceCapabilities).not.toHaveBeenCalled();
    await act(async () => cleanup.resolve());
    await waitFor(() => expect(liveVoiceCapabilities).toHaveBeenCalledTimes(1));
    expect(screen.queryByRole('button', { name: 'Finish dictation' })).not.toBeInTheDocument();
  });

  it('cancels late acquisition after navigation without publishing recording state', async () => {
    const acquisition = deferred<Awaited<ReturnType<typeof startWavRecording>>>();
    const cancel = vi.fn(async () => {});
    vi.mocked(startWavRecording).mockReturnValueOnce(acquisition.promise);
    const view = renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
    } });
    fireEvent.click(await screen.findByRole('button', { name: /Dictate message/ }));
    view.rerenderSession('s2');
    await act(async () => acquisition.resolve({ stop: voice.stop, cancel, isCapturing: () => true }));
    await waitFor(() => expect(cancel).toHaveBeenCalledTimes(1));
    expect(screen.queryByRole('button', { name: 'Finish dictation' })).not.toBeInTheDocument();
  });
});

// User report: hands-free voice hid behind a hold on the microphone. It has its own button.
it('replaces live speech in the dictation preview and clears it on end', async () => {
  const session = sessionFixture();
  const voice = new LiveVoiceSession({
    sid: session.id,
    gateway: new GatewayClient({ url: 'https://live.example.com' }),
    audio: {
      prepare: vi.fn(), capture: vi.fn(), stopCapture: vi.fn(),
      play: vi.fn(), stopOutput: vi.fn(), close: vi.fn(),
    },
    changed: vi.fn(),
  });
  const interrupt = vi.spyOn(voice, 'interrupt');
  const stopVoice = vi.spyOn(voice, 'stop');
  const view: LiveVoiceView = {
    phase: 'live', muted: false, outputMuted: false, speaks: true, transcript: 'One', final: false,
    state: null, turnId: null, message: null, reconciled: false, receipts: [],
  };
  renderSessionScreen({ session, client: { base: 'https://live.example.com' } });
  act(() => {
    claimLiveVoice({ base: 'https://live.example.com', sid: session.id, title: 'Chat', session: voice, view });
  });
  const change = (patch: Partial<LiveVoiceView>) => act(() => {
    updateLiveVoice(voice, { view: { ...view, ...patch } });
  });
  try {
    await waitFor(() => expect(editor().value).toBe('One'));
    expect(await screen.findByRole('button', { name: 'Mute microphone' })).toHaveClass('text-ok-ink');
    expect(screen.queryByRole('region', { name: 'Hands-free voice' })).toBeNull();
    change({ message: 'Preparing the local speech model.' });
    const notice = screen.getByText('Preparing the local speech model.');
    expect(notice.closest('[class*="sm:mb-"]')).toBeNull();
    expect(notice.closest('[class*="max-sm:py-"]')).toBeNull();
    change({ transcript: 'One two', final: true });
    expect(editor().value).toBe('One two');
    // The microphone and speaker keep their places during a reply.
    expect(screen.queryByRole('button', { name: 'Send message' })).toBeNull();
    const end = screen.getByRole('button', { name: 'End voice mode' });
    const mic = screen.getByRole('button', { name: 'Mute microphone' });
    const speaker = screen.getByRole('button', { name: 'Mute speech' });
    expect(mic.nextElementSibling).toBe(speaker);
    expect(speaker.nextElementSibling).toBe(end);
    expect(screen.queryByRole('button', { name: 'More voice controls' })).toBeNull();
    expect(end).toHaveClass('text-err-ink');
    change({
      transcript: '',
      state: {
        voice_session_id: 'v', capture_generation: 1, output_epoch: 1,
        capture: 'live', utterance: 'idle', agent: 'idle', output: 'playing',
      },
    });
    expect(editor().value).toBe('');
    const stop = screen.getByRole('button', { name: 'Stop speech' });
    expect(stop).toHaveTextContent('Speaking…');
    expect(screen.getByRole('button', { name: 'Mute microphone' })).toBe(mic);
    expect(screen.getByRole('button', { name: 'Mute speech' })).toBe(speaker);
    fireEvent.click(stop);
    expect(interrupt).toHaveBeenCalledOnce();
    expect(stopVoice).not.toHaveBeenCalled();
    const state = {
      voice_session_id: 'v', capture_generation: 1, output_epoch: 1,
      capture: 'live', utterance: 'idle', agent: 'running', output: 'playing',
    } as const;
    change({ muted: true, transcript: '', state });
    expect(screen.getByRole('button', { name: 'Stop speech' })).toBeVisible();
    change({ muted: false, outputMuted: true, transcript: '', state });
    expect(screen.queryByRole('button', { name: 'Stop speech' })).toBeNull();
    expect(editor()).toHaveAttribute('data-placeholder', 'Working…');
    change({ muted: true });
    expect(screen.getByRole('button', { name: 'Unmute microphone' })).toHaveClass('text-muted');
  } finally {
    change({ phase: 'closed', reconciled: true });
  }
  expect(editor().value).toBe('');
});

// User report: after Allow in the browser prompt, the microphone needed a second click.
describe('a microphone the browser has not allowed yet', () => {
  it('starts dictation from the click, so the permission prompt cannot cancel it', async () => {
    const status = Object.assign(new EventTarget(), { state: 'prompt' });
    const query = vi.fn(async () => status);
    Object.defineProperty(navigator, 'permissions', { configurable: true, value: { query } });
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      transcribeVoice: vi.fn(),
    } });
    const mic = await screen.findByRole('button', { name: 'Dictate message' });
    await act(async () => {});
    const starts = vi.mocked(startWavRecording).mock.calls.length;
    fireEvent(mic, new MouseEvent('pointerdown', { button: 0, bubbles: true }));
    expect(startWavRecording).toHaveBeenCalledTimes(starts);
    fireEvent.pointerUp(mic, { button: 0 });
    fireEvent.click(mic);
    await screen.findByRole('button', { name: 'Finish dictation' });
    Reflect.deleteProperty(navigator, 'permissions');
  });
});

describe('hands-free voice button', () => {
  it('starts hands-free voice without dictation', async () => {
    const liveVoiceCapabilities = vi.fn(async () => ({ enabled: false, available: false }));
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      liveVoiceCapabilities,
    } });
    fireEvent.click(await screen.findByRole('button', { name: 'Start hands-free voice' }));
    await waitFor(() => expect(liveVoiceCapabilities).toHaveBeenCalledTimes(1));
    expect(screen.queryByRole('button', { name: 'Finish dictation' })).not.toBeInTheDocument();
  });
  it('does not start again when the session comes back', async () => {
    const liveVoiceCapabilities = vi.fn(async () => ({ enabled: false, available: false }));
    const { rerenderSession } = renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      liveVoiceCapabilities,
    } });
    fireEvent.click(await screen.findByRole('button', { name: 'Start hands-free voice' }));
    await waitFor(() => expect(liveVoiceCapabilities).toHaveBeenCalledTimes(1));
    rerenderSession('s2');
    rerenderSession('s1');
    await act(async () => {});
    expect(liveVoiceCapabilities).toHaveBeenCalledTimes(1);
  });
  it('leaves a held microphone to dictation', async () => {
    skipWaits();
    const liveVoiceCapabilities = vi.fn();
    renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      liveVoiceCapabilities,
    } });
    const mic = await screen.findByRole('button', { name: 'Dictate message' });
    fireEvent(mic, new MouseEvent('pointerdown', { button: 0, bubbles: true }));
    await act(() => new Promise((resolve) => setTimeout(resolve, 600)));
    fireEvent.pointerUp(mic, { button: 0 });
    expect(liveVoiceCapabilities).not.toHaveBeenCalled();
  });
});

// The `Talk to Vis` App Intent (the Action Button) opens a session with a Talk nonce.
describe('a session opened by a Talk link', () => {
  it('requests hands-free voice', async () => {
    renderSessionScreen({
      client: {
        cachedCapabilities: () => capabilities,
        capabilities: () => Promise.resolve(capabilities),
        liveVoiceCapabilities: async () => ({ enabled: false, available: false }),
      },
      talk: '1500',
    });
    expect(await screen.findByText('Hands-free voice is unavailable on this gateway.')).toBeInTheDocument();
  });
});

// Reported: words dictated after a dev reload never arrived and the mic went quiet with no
// notice. Leaving the screen cancelled the recording and dropped the words already spoken.
describe('a dictation whose screen goes away', () => {
  const spoken = new Blob(['spoken'], { type: 'audio/wav' });
  beforeEach(() => {
    clearDraftMessage(draftMessageKey('http://gateway.example.com', 's1'));
    voice.stop.mockReset().mockResolvedValue(spoken);
    voice.cancel.mockReset().mockResolvedValue(undefined);
    vi.mocked(savePendingVoice).mockClear();
  });

  it('keeps the audio in its own session outbox on a session switch', async () => {
    const { rerenderSession } = await startDictation();
    rerenderSession('s2');
    await waitFor(() => expect(savePendingVoice).toHaveBeenCalledWith(
      draftMessageKey('http://gateway.example.com', 's1'), spoken));
    expect(voice.cancel).not.toHaveBeenCalled();
  });

  it('keeps the audio when the screen unmounts', async () => {
    const view = renderSessionScreen({ client: {
      cachedCapabilities: () => capabilities,
      capabilities: async () => capabilities,
      voiceModel: async () => ({ status: 'ready' }),
      transcribeVoice: vi.fn(),
    } });
    fireEvent.click(await screen.findByRole('button', { name: /^Dictate message/ }));
    await screen.findByRole('button', { name: 'Finish dictation' });
    view.unmount();
    await waitFor(() => expect(savePendingVoice).toHaveBeenCalledWith(
      draftMessageKey('http://gateway.example.com', 's1'), spoken));
    expect(voice.cancel).not.toHaveBeenCalled();
  });
});
