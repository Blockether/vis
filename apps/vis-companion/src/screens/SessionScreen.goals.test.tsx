// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { STORY_GOAL } from '../dev/story-data';
import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';

it('updates the header from a goal event without another HTTP request', async () => {
  const hub = subscriptionHub();
  let row = sessionFixture({ goal: STORY_GOAL });
  const read = vi.fn(() => Promise.resolve(row));
  const note = vi.fn((_sid, goal) => (row = { ...row, goal }));
  renderSessionScreen({
    session: row,
    subscriptions: hub,
    client: { session: read, noteSessionGoal: note },
  });
  await screen.findByTitle(/^Goal: Active/);
  const before = read.mock.calls.length;
  act(() =>
    hub.emit({
      type: 'session.goal_updated',
      goal: { ...STORY_GOAL, revision: 4, status: 'complete' },
    } as never),
  );
  await waitFor(() => expect(screen.queryByTitle(/^Goal: Active/)).toBeNull());
  expect(note).toHaveBeenCalledOnce();
  expect(read).toHaveBeenCalledTimes(before);
});

it.each(['pause', 'clear'])('sends /goal %s at once and not as a message', async (action) => {
  const submitTurn = vi.fn();
  const controlGoal = vi.fn(() => Promise.resolve());
  renderSessionScreen({ session: sessionFixture({ goal: STORY_GOAL }), client: { submitTurn, controlGoal } });
  await screen.findByTitle(/^Goal: Active/);
  const composer = screen.getByRole<HTMLTextAreaElement>('textbox', { name: /message/i });
  fireEvent.change(composer, { target: { value: `/goal ${action}` } });
  fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
  await waitFor(() => expect(controlGoal).toHaveBeenCalledWith(expect.any(String), action));
  await waitFor(() => expect(composer).toHaveValue(''));
  expect(submitTurn).not.toHaveBeenCalled();
});

it('gives a refused goal command back', async () => {
  const controlGoal = () => Promise.reject(new Error('Cannot pause a complete goal.'));
  renderSessionScreen({ session: sessionFixture({ goal: STORY_GOAL }), client: { controlGoal } });
  await screen.findByTitle(/^Goal: Active/);
  const composer = screen.getByRole<HTMLTextAreaElement>('textbox', { name: /message/i });
  fireEvent.change(composer, { target: { value: '/goal pause' } });
  fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
  await screen.findByText('Cannot pause a complete goal.');
  expect(composer).toHaveValue('/goal pause');
});

it('refreshes an idle goal from the canonical reconnect snapshot', async () => {
  const hub = subscriptionHub();
  let row = sessionFixture({ goal: STORY_GOAL });
  const note = vi.fn((_sid, goal) => (row = { ...row, goal }));
  renderSessionScreen({ session: row, subscriptions: hub, client: { noteSessionGoal: note } });
  await screen.findByTitle(/^Goal: Active/);
  act(() =>
    hub.emit({
      type: 'session.detail',
      goal: { ...STORY_GOAL, revision: 4, status: 'paused' },
    } as never),
  );
  await waitFor(() =>
    expect(screen.getByTitle(/^Goal: Paused/)).toBeInTheDocument(),
  );
  expect(note).toHaveBeenCalledOnce();
});
