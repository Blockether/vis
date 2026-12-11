// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor, within } from '@testing-library/react';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import { clearDraftMessage, draftMessageKey } from '../lib/draft-messages';
import { GatewayError } from '../lib/gateway';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

const READ_ONLY = 'this session is archived and read-only - unarchive it to keep working';
const composer = () => screen.queryByRole('textbox', { name: 'Message Vis' }) as HTMLTextAreaElement | null;
const dialog = () => screen.queryByRole('dialog', { name: 'Session archived' });

// User report: on the phone, a session archived elsewhere opened as active from the cache.
// The archive arrived a moment later as a small chip at the bottom, under the draft.
describe('an archived session', () => {
  beforeEach(() => clearDraftMessage(draftMessageKey('http://gateway.example.com', 's1')));

  it('has no composer, only the Unarchive bar', () => {
    const submitTurn = vi.fn();
    renderSessionScreen({ session: sessionFixture({ archived_at: 1717 }), client: { submitTurn } });

    expect(composer()).toBeNull();
    expect(screen.getByRole('button', { name: 'Unarchive' })).toBeInTheDocument();
    expect(dialog()).toBeNull();
    expect(submitTurn).not.toHaveBeenCalled();
  });

  it('says so in the middle when the archive arrives, and Unarchive gives the draft back', async () => {
    let answer!: (row: ReturnType<typeof sessionFixture>) => void;
    const session = vi.fn(() => new Promise<ReturnType<typeof sessionFixture>>((resolve) => { answer = resolve; }));
    const setSessionArchived = vi.fn(() => Promise.resolve(sessionFixture({ archived_at: null })));
    renderSessionScreen({ session: sessionFixture(), client: { session, setSessionArchived } });
    fireEvent.input(composer()!, { target: { value: 'Keep going' } });

    await act(async () => answer(sessionFixture({ archived_at: 1717 })));

    const shown = await screen.findByRole('dialog', { name: 'Session archived' });
    expect(composer()).toBeNull();
    fireEvent.click(within(shown).getByRole('button', { name: 'Unarchive' }));

    await waitFor(() => expect(composer()).not.toBeNull());
    expect(composer()!.value).toBe('Keep going');
    expect(dialog()).toBeNull();
    expect(setSessionArchived).toHaveBeenCalledWith('s1', false);
  });

  it('says so in the middle when the gateway refuses a message', async () => {
    const submitTurn = vi.fn(() =>
      Promise.reject(
        new GatewayError(409, READ_ONLY, { error: { type: 'session-archived', message: READ_ONLY } }),
      ),
    );
    renderSessionScreen({ client: { submitTurn } });
    fireEvent.input(composer()!, { target: { value: 'Keep going' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));

    expect(await screen.findByRole('dialog', { name: 'Session archived' })).toBeInTheDocument();
    await waitFor(() => expect(composer()!.value).toBe('Keep going'));
  });

  it('keeps the dialog open with the reason when Unarchive fails', async () => {
    let answer!: (row: ReturnType<typeof sessionFixture>) => void;
    const session = vi.fn(() => new Promise<ReturnType<typeof sessionFixture>>((resolve) => { answer = resolve; }));
    const setSessionArchived = vi.fn(() => Promise.reject(new Error('Gateway unreachable')));
    renderSessionScreen({ session: sessionFixture(), client: { session, setSessionArchived } });
    await act(async () => answer(sessionFixture({ archived_at: 1717 })));

    const shown = await screen.findByRole('dialog', { name: 'Session archived' });
    fireEvent.click(within(shown).getByRole('button', { name: 'Unarchive' }));

    expect(await within(shown).findByRole('alert')).toHaveTextContent('Gateway unreachable');
    expect(composer()).toBeNull();
  });
});
