// @vitest-environment jsdom
import { act, fireEvent, render, screen, waitFor, within } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import type { GatewayClient } from '../../lib/gateway';
import { DEFAULT_SPEECH_PREFS } from '../../lib/storage';
import { SpeechEnginesPanel } from './SpeechSettings';

it('polls only the engine that is downloading and stops when it is ready', async () => {
  vi.useFakeTimers();
  const caps = { features: {
    voice: { selected: 'moving', engines: [{ id: 'moving' }, { id: 'held' }] },
    speech: { selected: 'speaker', engines: [{ id: 'speaker' }] },
  } };
  const voiceModel = vi.fn(async ({ engine }: { engine: string }) => ({
    status: engine === 'moving' && voiceModel.mock.calls.length < 3 ? 'downloading' : 'ready',
  }));
  const speechModel = vi.fn(async () => ({ status: 'ready' }));
  const client = {
    cachedCapabilities: () => caps, capabilities: async () => caps, voiceModel, speechModel,
  } as unknown as GatewayClient;
  const view = render(<SpeechEnginesPanel client={client} prefs={DEFAULT_SPEECH_PREFS} onChange={async () => DEFAULT_SPEECH_PREFS} />);
  try {
    await act(() => vi.advanceTimersByTimeAsync(0));
    expect(voiceModel.mock.calls.map(([opts]) => opts.engine)).toEqual(['moving', 'held']);
    expect(speechModel).toHaveBeenCalledOnce();
    await act(() => vi.advanceTimersByTimeAsync(5_000));
    expect(voiceModel.mock.calls.map(([opts]) => opts.engine)).toEqual(['moving', 'held', 'moving']);
    expect(speechModel).toHaveBeenCalledOnce();
  } finally {
    view.unmount();
    vi.useRealTimers();
  }
});

it('links the actual Supertonic licence once before and during acceptance', async () => {
  const licenceUrl = 'https://huggingface.co/Supertone/supertonic-3/blob/main/LICENSE';
  const caps = { features: { speech: { selected: 'supertonic', engines: [{ id: 'supertonic', label: 'Supertonic' }] } } };
  const speechModel = vi.fn(async () => ({
    status: 'absent',
    licenses: [{
      asset: 'supertonic-3',
      license: 'OpenRAIL-M',
      notice: `You agree to the full licence including Attachment A. ${licenceUrl} Preset voices only.`,
      source_url: 'https://huggingface.co/Supertone/supertonic-3/tree/3cadd1e',
    }],
  }));
  const client = {
    cachedCapabilities: () => caps, capabilities: async () => caps,
    speechModel, voiceModel: vi.fn(async () => ({ status: 'ready' })),
  } as unknown as GatewayClient;
  const view = render(<SpeechEnginesPanel client={client} prefs={DEFAULT_SPEECH_PREFS} onChange={async () => DEFAULT_SPEECH_PREFS} />);
  try {
    fireEvent.click(screen.getByRole('button', { name: 'Show Speech engines' }));
    fireEvent.click(screen.getByRole('button', { name: /^TTS/ }));
    fireEvent.click(screen.getByRole('button', { name: /^Settings for Supertonic/ }));
    const engine = within(view.container.querySelector('[data-speech-engine="supertonic"]') as HTMLElement);
    const download = await engine.findByRole('button', { name: 'Download Supertonic model' });
    const expectLicence = () => {
      expect(engine.getAllByRole('link')).toHaveLength(1);
      expect(engine.getByRole('link', { name: 'OpenRAIL-M' })).toHaveAttribute('href', licenceUrl);
      expect(engine.getByText(/Preset voices only/)).not.toHaveTextContent(licenceUrl);
    };
    expectLicence();
    fireEvent.click(download);
    expectLicence();
    expect(speechModel).not.toHaveBeenCalledWith(expect.objectContaining({ start: true }));
    fireEvent.click(engine.getByRole('button', { name: 'Accept and download' }));
    await waitFor(() => expect(speechModel).toHaveBeenCalledWith({ start: true, engine: 'supertonic', isLicenseAccepted: true }));
  } finally {
    view.unmount();
  }
});
