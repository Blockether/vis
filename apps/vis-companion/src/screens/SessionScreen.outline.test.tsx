// @vitest-environment jsdom
import { expect, it } from 'vitest';
import { screen } from '@testing-library/react';
import { renderSessionScreen } from './session-screen-harness';

it('reserves the outline gutter before the second turn', async () => {
  renderSessionScreen({
    client: {
      transcript: async () => [
        {
          turn_id: 'first',
          request: 'Question',
          status: 'completed',
          content: [{ id: 'a', type: 'prose', markdown: 'First answer' }],
        },
      ],
    },
  });
  const answer = await screen.findByText('First answer');
  expect(screen.queryByLabelText('Jump to a message')).toBeNull();
  expect(answer.closest('.transcript-column')).toHaveClass('has-outline');
});
