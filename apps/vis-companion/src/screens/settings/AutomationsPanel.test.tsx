/** @vitest-environment jsdom */
import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it } from 'vitest';
import { AutomationsPanel } from './AutomationsPanel';
import { storyAutomationsClient } from '../../dev/story-data';

describe('Automations band in machine settings', () => {
  it('shows the automations for this machine when its band opens', async () => {
    render(<AutomationsPanel client={storyAutomationsClient()} />);
    await userEvent.click(await screen.findByRole('button', { name: 'Show automations' }));
    expect(await screen.findByText('Morning summary')).toBeVisible();
  });
});
