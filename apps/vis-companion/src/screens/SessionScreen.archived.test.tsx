// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import { clearDraftMessage, draftMessageKey } from '../lib/draft-messages';
import { GatewayError } from '../lib/gateway';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

const archivedAt = new Date(2026, 11, 18, 14, 36).getTime();
const READ_ONLY = 'this session is archived and read-only - unarchive it to keep working';
const composer = () => screen.queryByRole('textbox', { name: 'Message Vis' }) as HTMLTextAreaElement | null;
const dialog = () => screen.queryByRole('dialog', { name: 'Session archived' });

// User report: on the phone, a session archived elsewhere opened as active from the cache.
// The archive arrived a moment later as a small chip at the bottom, under the draft.
describe('an archived session', () => {
  beforeEach(() => clearDraftMessage(draftMessageKey('http://gateway.example.com', 's1')));

  it('has no composer, only the Unarchive bar', () => {
    const submitTurn = vi.fn();
    renderSessionScreen({ session: sessionFixture({ archived_at: archivedAt }), client: { submitTurn } });

    expect(composer()).toBeNull();
    const button = screen.getByRole('button', { name: 'Unarchive' });
    expect(button).toHaveClass('rounded-none');
    expect(screen.getByRole('status', { name: 'Archived' })).toHaveTextContent(/^Dec 18, 2026 · 14:36$/);
    expect(button.closest('[data-composer-card]')).toBeNull();
    expect(screen.getByText('Dec 18, 2026 · 14:36')).toHaveAttribute('datetime', new Date(archivedAt).toISOString());
    expect(screen.queryByText(/Describe a change/)).toBeNull();
    expect(dialog()).toBeNull();
    expect(submitTurn).not.toHaveBeenCalled();
  });

  // User report: the bar and its button were twice as tall as the header at the top.
  it('keeps the Unarchive bar as low as the session header', () => {
    renderSessionScreen({ session: sessionFixture({ archived_at: archivedAt }) });

    const header = document.querySelector('[data-session-header]')!;
    const bar = document.querySelector('[data-archived-bar]')!;
    for (const band of [header, bar]) expect(band).toHaveClass('pane-header-height', 'box-content');
    expect(bar.className).not.toMatch(/(?<![\w-])(?:p|py|pt|pb|h|min-h)-/);
    const button = screen.getByRole('button', { name: 'Unarchive' });
    expect(button).toHaveClass('h-(--layout-inline-height)', 'min-h-(--layout-inline-height)');
  });

  it('replaces the composer when the archive arrives, and Unarchive gives the draft back', async () => {
    let answer!: (row: ReturnType<typeof sessionFixture>) => void;
    const session = vi.fn(() => new Promise<ReturnType<typeof sessionFixture>>((resolve) => { answer = resolve; }));
    const setSessionArchived = vi.fn(() => Promise.resolve(sessionFixture({ archived_at: null })));
    renderSessionScreen({ session: sessionFixture(), client: { session, setSessionArchived } });
    fireEvent.input(composer()!, { target: { value: 'Keep going' } });

    await act(async () => answer(sessionFixture({ archived_at: archivedAt })));

    expect(dialog()).toBeNull();
    expect(composer()).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Unarchive' }));

    await waitFor(() => expect(composer()).not.toBeNull());
    expect(composer()!.value).toBe('Keep going');
    expect(dialog()).toBeNull();
    expect(setSessionArchived).toHaveBeenCalledWith('s1', false);
  });

  it('reads the archive time after a refused send and preserves the draft', async () => {
    const submitTurn = vi.fn(() =>
      Promise.reject(
        new GatewayError(409, READ_ONLY, { error: { type: 'session-archived', message: READ_ONLY } }),
      ),
    );
    const session = vi.fn().mockResolvedValueOnce(sessionFixture()).mockResolvedValue(sessionFixture({ archived_at: archivedAt }));
    const setSessionArchived = vi.fn().mockResolvedValue(sessionFixture());
    renderSessionScreen({ client: { submitTurn, session, setSessionArchived } });
    fireEvent.input(composer()!, { target: { value: 'Keep going' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));

    expect(await screen.findByText('Dec 18, 2026 · 14:36')).toBeInTheDocument();
    expect(dialog()).toBeNull();
    expect(composer()).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Unarchive' }));
    await waitFor(() => expect(composer()!.value).toBe('Keep going'));
  });

  it('does not let a late timestamp read undo an Unarchive', async () => {
    let finish!: (row: ReturnType<typeof sessionFixture>) => void;
    const pending = new Promise<ReturnType<typeof sessionFixture>>((resolve) => { finish = resolve; });
    const session = vi.fn().mockResolvedValueOnce(sessionFixture()).mockReturnValue(pending);
    const submitTurn = vi.fn().mockRejectedValue(
      new GatewayError(409, READ_ONLY, { error: { type: 'session-archived', message: READ_ONLY } }),
    );
    const setSessionArchived = vi.fn().mockResolvedValue(sessionFixture());
    renderSessionScreen({ client: { submitTurn, session, setSessionArchived } });
    fireEvent.input(composer()!, { target: { value: 'Keep going' } });
    fireEvent.click(screen.getByRole('button', { name: 'Send message' }));

    fireEvent.click(await screen.findByRole('button', { name: 'Unarchive' }));
    await waitFor(() => expect(composer()).not.toBeNull());
    await act(async () => finish(sessionFixture({ archived_at: archivedAt })));
    expect(composer()!.value).toBe('Keep going');
    expect(dialog()).toBeNull();
  });

  it('shows the reason in the footer when Unarchive fails', async () => {
    let answer!: (row: ReturnType<typeof sessionFixture>) => void;
    const session = vi.fn(() => new Promise<ReturnType<typeof sessionFixture>>((resolve) => { answer = resolve; }));
    const setSessionArchived = vi.fn(() => Promise.reject(new Error('Gateway unreachable')));
    renderSessionScreen({ session: sessionFixture(), client: { session, setSessionArchived } });
    await act(async () => answer(sessionFixture({ archived_at: archivedAt })));

    expect(dialog()).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Unarchive' }));

    expect(await screen.findByRole('alert')).toHaveTextContent('Gateway unreachable');
    expect(composer()).toBeNull();
  });
});
