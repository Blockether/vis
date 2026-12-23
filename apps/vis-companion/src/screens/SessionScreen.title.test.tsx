// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { expect, it } from 'vitest';
import { renderSessionScreen, sessionFixture, subscriptionHub } from './session-screen-harness';

const sent = {
  turn_id: 'old',
  request: 'First question',
  status: 'completed',
  content: [{ id: 'a', type: 'prose', markdown: 'Existing answer' }],
};

const heading = () => document.querySelector('h1');
const type = (value: string) => fireEvent.input(screen.getByLabelText('Message Vis'), { target: { value } });

// Regression: the next message being typed renamed the header of an untitled session.
it('keeps the header while the next message is typed', async () => {
  renderSessionScreen({
    session: sessionFixture({ title: '', turn_count: 1 }),
    client: { transcript: async () => [sent] },
  });
  await screen.findByText('Existing answer');
  expect(heading()?.textContent).toBe('First question');
  type('Next message');
  expect(heading()?.textContent).toBe('First question');
});

it('takes the title the gateway gives the open session', async () => {
  const hub = subscriptionHub();
  renderSessionScreen({
    session: sessionFixture({ title: '', turn_count: 1 }),
    subscriptions: hub,
    client: { transcript: async () => [sent] },
  });
  await screen.findByText('Existing answer');
  act(() => hub.emit({ type: 'session.title_updated', seq: 1, title: 'Named by Vis' }));
  await waitFor(() => expect(heading()?.textContent).toBe('Named by Vis'));
  act(() => hub.emit({ type: 'session.title_updated', seq: 2, title: 'Another', titled_session_id: 's2' }));
  expect(heading()?.textContent).toBe('Named by Vis');
});
