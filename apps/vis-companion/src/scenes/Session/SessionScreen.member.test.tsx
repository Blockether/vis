// @vitest-environment jsdom
import { expect, it, vi } from 'vitest';
import { fireEvent, screen } from '@testing-library/react';

import { renderSessionScreen, sessionFixture, turnRow } from './session-screen-harness';

const QUEUED = {
  turnId: 'q1', request: 'Second question', preview: 'Second question', attachments: [], deliver: 'turn_end',
};

/** What the session screen offers and asks for when `isMember` says who reads it. */
async function open(isMember: boolean, isSignedIn = true) {
  const asked = {
    router: vi.fn(() => Promise.resolve([])),
    markSessionRead: vi.fn(() => Promise.resolve(null)),
    slashes: vi.fn(() => Promise.resolve([])),
  };
  const turn = turnRow({ request: 'First question' });
  renderSessionScreen({
    session: sessionFixture({ turn_count: 1 }),
    client: {
      isMember,
      isSignedIn,
      ...asked,
      transcript: () => Promise.resolve([turn]),
      cachedTranscript: () => [turn],
      cachedQueuedTurns: () => [QUEUED],
      queuedTurns: () => Promise.resolve({ turns: [QUEUED], paused: null }),
    },
  });
  await screen.findByText('First question');
  await screen.findByText('Second question');
  fireEvent.change(screen.getByRole('textbox', { name: /message/i }), { target: { value: '/' } });
  const has = (name: string | RegExp) => screen.queryAllByRole('button', { name, hidden: true }).length > 0; // The queue is folded.
  fireEvent.click(screen.getByRole('button', { name: /^Session actions/ }));
  return {
    attachments: has('Attachments'),
    model: has('Change provider and model'),
    remove: has('Delete queued message 1'),
    edit: has('Edit queued message 1'),
    fork: has(/fork/i),
    spaces: has('Spaces…'),
    asked: Object.entries(asked).filter(([, call]) => call.mock.calls.length > 0).map(([name]) => name),
  };
}

it('offers a guest only what the gateway lets a guest do', async () => {
  expect(await open(true)).toEqual({ attachments: true, model: false, remove: false, edit: false, fork: false, spaces: true, asked: [] });
  expect(screen.getByRole('textbox', { name: /message/i })).toBeEnabled();
});

it('offers the signed-in owner attachments and the session controls', async () => {
  const seen = await open(false);
  expect(seen).toMatchObject({ attachments: true, model: true, remove: true, edit: true });
  expect(seen.asked).not.toEqual([]);
});

it('does not offer sent attachments to the token-based operator', async () => {
  expect(await open(false, false)).toMatchObject({ attachments: false });
});

it.each(['/goal pause', '/help', '!ls'])('keeps the command %s of a guest and says why', async (text) => {
  const controlGoal = vi.fn();
  const submitTurn = vi.fn();
  renderSessionScreen({
    session: sessionFixture({ turn_count: 1 }),
    client: { isMember: true, controlGoal, submitTurn },
  });
  const composer = await screen.findByRole('textbox', { name: /message/i });
  fireEvent.change(composer, { target: { value: text } });
  fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
  await screen.findByText('Commands are not available to guests of this gateway.');
  expect(composer).toHaveValue(text);
  expect(controlGoal).not.toHaveBeenCalled();
  expect(submitTurn).not.toHaveBeenCalled();
});
