// @vitest-environment jsdom
import { act, render } from '@testing-library/react';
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
