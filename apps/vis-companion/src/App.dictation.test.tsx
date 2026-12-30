// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor, within } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { claimLiveVoice, updateLiveVoice } from './lib/live-voice-owner';
import type { LiveVoiceSession, LiveVoiceView } from './lib/live-voice';
import { renderApp } from './app-harness';
import { listSession } from '@/scenes/Sessions/sessions-screen-harness';

let restore = () => {};
afterEach(() => {
  restore();
  restore = () => {};
});

// `DESK_RAIL` as `fit-rows.ts` spells it — a wide window under a fine pointer.
const onADesk = () => {
  const previous = window.matchMedia;
  window.matchMedia = ((query: string) => ({
    matches: query.includes('pointer: fine'),
    media: query,
    onchange: null,
    addListener: () => {},
    removeListener: () => {},
    addEventListener: () => {},
    removeEventListener: () => {},
    dispatchEvent: () => false,
  })) as never;
  return () => {
    window.matchMedia = previous;
  };
};

const stop = vi.hoisted(() => vi.fn(async () => new Blob()));
vi.mock('./lib/voice', async (original) => ({
  ...(await original<typeof import('./lib/voice')>()),
  startWavRecording: async () => ({ stop, cancel: async () => {}, isCapturing: () => true }),
}));

describe('dictation across sessions', () => {
  it('keeps the original microphone until explicitly finished', async () => {
    const reset = onADesk();
    const view = renderApp({ machines: [{
      label: 'laptop',
      sessions: [listSession({ id: 'one', title: 'Alpha one' }), listSession({ id: 'two', title: 'Beta two' })],
      routes: {
        capabilities: { version: 1, features: {
          voice: { enabled: true, model: { status: 'ready' } },
          attachments: { max_files: 8, media_types: ['image/*'] },
        } },
        voiceModel: { status: 'ready' },
      },
    }] });
    restore = () => { view.restore(); reset(); };
    fireEvent.click(await screen.findByText('Alpha one'));
    fireEvent.click(await screen.findByRole('button', { name: /^Dictate message/ }));
    await screen.findByRole('button', { name: 'Finish dictation' });
    fireEvent.click(screen.getByText('Beta two'));
    await waitFor(() => expect(window.location.hash).toContain('two'));
    expect(stop).not.toHaveBeenCalled();
    const row = document.querySelector('[data-session-row="one"]')!;
    const mark = within(row as HTMLElement).getByLabelText('Dictating');
    expect(mark).toBeVisible();
    expect(mark.closest('[data-session-trailing]')).toHaveClass('shrink-0', 'justify-self-end');
    expect(mark.closest('.truncate')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Open session' }));
    await waitFor(() => expect(window.location.hash).toContain('one'));
    expect(stop).not.toHaveBeenCalled();
    fireEvent.click(screen.getByText('Beta two'));
    await screen.findByLabelText('Dictation in another session');
    fireEvent.click(await screen.findByRole('button', { name: 'Finish dictation' }));
    await waitFor(() => expect(stop).toHaveBeenCalledTimes(1));
    await waitFor(() => expect(screen.queryByLabelText('Dictating')).toBeNull());
    view.unmount();
  });

  it('marks only the hands-free session and clears the mark on end', async () => {
    const view = renderApp({ machines: [{ sessions: [
      listSession({ id: 'one', title: 'Alpha one' }),
      listSession({ id: 'two', title: 'Beta two' }),
    ] }] });
    restore = view.restore;
    await screen.findByText('Alpha one');
    const session = { stop: vi.fn() } as unknown as LiveVoiceSession;
    const live: LiveVoiceView = {
      phase: 'live', muted: false, outputMuted: false, speaks: true, transcript: '', final: false,
      state: null, turnId: null, message: null, reconciled: false, receipts: [],
    };
    try {
      act(() => {
        claimLiveVoice({ base: view.conns[0].url, sid: 'one', title: 'Alpha one', session, view: live });
      });
      expect(screen.getByLabelText('Hands-free voice').closest('[data-session-trailing]')).toBeVisible();
      expect(screen.getByLabelText('Hands-free voice').closest('[data-session-row]')).toHaveAttribute('data-session-row', 'one');
    } finally {
      act(() => updateLiveVoice(session, { view: { ...live, phase: 'closed' } }));
    }
    expect(screen.queryByLabelText('Hands-free voice')).toBeNull();
    view.unmount();
  });
});
