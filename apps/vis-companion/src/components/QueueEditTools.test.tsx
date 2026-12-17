// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import type { GatewayClient } from '../lib/gateway';
import { startWavRecording, type WavRecording } from '../lib/voice';
import { QueueEditTools } from './QueueEditTools';

vi.mock('../lib/voice', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../lib/voice')>()),
  startWavRecording: vi.fn(),
}));

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
});

it('keeps only file uploads on an insecure page', () => {
  vi.stubGlobal('isSecureContext', false);
  harness();
  expect(screen.getByLabelText('Attach files')).toBeEnabled();
  expect(screen.queryByLabelText('Dictate')).toBeNull();
});

function recorder(overrides: Partial<WavRecording> = {}): WavRecording {
  return {
    stop: vi.fn(() => Promise.resolve(new Blob(['wav'], { type: 'audio/wav' }))),
    cancel: vi.fn(() => Promise.resolve()),
    isCapturing: () => true,
    ...overrides,
  };
}

function harness(methods: Partial<GatewayClient> = {}) {
  const onFiles = vi.fn();
  const onText = vi.fn();
  const onError = vi.fn();
  const onBusy = vi.fn();
  const client = { transcribeVoice: vi.fn(), ...methods } as unknown as GatewayClient;
  const view = render(
    <QueueEditTools
      client={client}
      sid="session-1"
      onFiles={onFiles}
      onText={onText}
      onError={onError}
      onBusy={onBusy}
    />,
  );
  return { client, onFiles, onText, onError, onBusy, view };
}

function fileInput(): HTMLInputElement {
  const input = document.querySelector('input[type="file"]');
  if (!input) throw new Error('no file input');
  return input as HTMLInputElement;
}

beforeEach(() => {
  vi.mocked(startWavRecording).mockReset();
  vi.mocked(startWavRecording).mockResolvedValue(recorder());
});

describe('queue edit tools', () => {
  it('renders two quiet icons and nothing else at rest', () => {
    const { view } = harness();

    const buttons = screen.getAllByRole('button');
    expect(buttons).toHaveLength(2);
    expect(buttons[0]).toHaveAccessibleName('Attach files');
    expect(buttons[1]).toHaveAccessibleName('Dictate');
    for (const button of buttons) expect(button.querySelector('svg')).toHaveClass('size-4');
    expect(view.container.textContent).toBe('');
  });

  it('hands the picked files to the row and clears the input', () => {
    const { onFiles } = harness();
    const file = new File(['notes'], 'notes.txt', { type: 'text/plain' });

    fireEvent.change(fileInput(), { target: { files: [file] } });

    expect(onFiles).toHaveBeenCalledTimes(1);
    expect(onFiles).toHaveBeenCalledWith([file]);
    // A cleared input lets the same file be picked again in the next press.
    expect(fileInput().value).toBe('');
  });

  it('dictates into the edited row and reports one busy span', async () => {
    const voice = recorder();
    vi.mocked(startWavRecording).mockResolvedValue(voice);
    const transcribeVoice = vi.fn(() => Promise.resolve({ text: 'Spoken words' }));
    const { onText, onBusy, onError } = harness({ transcribeVoice });

    fireEvent.click(screen.getByRole('button', { name: 'Dictate' }));
    const finish = await screen.findByRole('button', { name: 'Finish dictation' });
    fireEvent.click(finish);

    await waitFor(() => expect(onText).toHaveBeenCalledWith('Spoken words'));
    expect(transcribeVoice).toHaveBeenCalledWith('session-1', expect.any(Blob));
    expect(onBusy.mock.calls).toEqual([[true], [false]]);
    expect(onError).not.toHaveBeenCalled();
    expect(screen.getByRole('button', { name: 'Dictate' })).toBeInTheDocument();
  });

  it('reports a failed transcription and goes back to rest', async () => {
    const transcribeVoice = vi.fn(() => Promise.reject(new Error('Voice model is not ready')));
    const { onText, onError, onBusy } = harness({ transcribeVoice });

    fireEvent.click(screen.getByRole('button', { name: 'Dictate' }));
    fireEvent.click(await screen.findByRole('button', { name: 'Finish dictation' }));

    await waitFor(() => expect(onError).toHaveBeenCalledWith('Voice model is not ready'));
    expect(onText).not.toHaveBeenCalled();
    expect(onBusy.mock.calls).toEqual([[true], [false]]);
    expect(screen.getByRole('button', { name: 'Dictate' })).toBeEnabled();
  });

  it('reports a refused microphone without leaving the row busy', async () => {
    vi.mocked(startWavRecording).mockRejectedValue(
      new Error('Microphone permission denied. Allow microphone access for this site and try again.'),
    );
    const { onError, onBusy } = harness();

    fireEvent.click(screen.getByRole('button', { name: 'Dictate' }));

    await waitFor(() =>
      expect(onError).toHaveBeenCalledWith(
        'Microphone permission denied. Allow microphone access for this site and try again.',
      ),
    );
    expect(onBusy.mock.calls).toEqual([[true], [false]]);
    expect(screen.getByRole('button', { name: 'Dictate' })).toBeEnabled();
  });

  it('starts one dictation per press and drops the rest while it opens', async () => {
    let open: (value: WavRecording) => void = () => {};
    vi.mocked(startWavRecording).mockReturnValue(new Promise((resolve) => { open = resolve; }));
    const { onBusy } = harness();

    const dictate = screen.getByRole('button', { name: 'Dictate' });
    fireEvent.click(dictate);
    fireEvent.click(dictate);

    expect(startWavRecording).toHaveBeenCalledTimes(1);
    open(recorder());
    await screen.findByRole('button', { name: 'Finish dictation' });
    expect(onBusy.mock.calls).toEqual([[true]]);
  });

  it('drops the recording when the popup closes, without transcribing', async () => {
    const voice = recorder();
    vi.mocked(startWavRecording).mockResolvedValue(voice);
    const transcribeVoice = vi.fn();
    const { view } = harness({ transcribeVoice });

    fireEvent.click(screen.getByRole('button', { name: 'Dictate' }));
    await screen.findByRole('button', { name: 'Finish dictation' });
    view.unmount();

    await waitFor(() => expect(voice.cancel).toHaveBeenCalledTimes(1));
    expect(voice.stop).not.toHaveBeenCalled();
    expect(transcribeVoice).not.toHaveBeenCalled();
  });
});
