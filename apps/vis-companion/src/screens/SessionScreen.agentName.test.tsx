// @vitest-environment jsdom
import { describe, expect, it } from 'vitest';
import { act, screen, waitFor } from '@testing-library/react';
import { renderSessionScreen, sessionFixture, subscriptionHub, turnRow } from './session-screen-harness';
import { sseEvent } from '../test-events';

describe('gateway-owned agent name', () => {
  it('updates an open transcript from another client and refreshes after reconnect', async () => {
    const hub = subscriptionHub();
    renderSessionScreen({
      session: sessionFixture({ agent_name: 'Ada' }),
      subscriptions: hub,
      client: {
        noteSessionGoal: () => null,
        transcript: async () => [
          turnRow({
            turn_id: 'old',
            request: 'question',
            content: [{ id: 'a', type: 'prose', markdown: 'Existing answer' }],
          }),
        ],
      },
    });
    await screen.findByText('Existing answer');
    act(() => hub.emit(sseEvent('session.agent_name_updated', { seq: 1, agent_name: 'Grace' })));
    await waitFor(() => expect(screen.getByLabelText('Message Grace')).toBeInTheDocument());
    expect(screen.queryByText('Ada', { exact: true })).toBeNull();
    act(() => hub.emit(sseEvent('session.detail', { agent_name: '助手' })));
    await waitFor(() => expect(screen.getByLabelText('Message 助手')).toBeInTheDocument());
  });
});
