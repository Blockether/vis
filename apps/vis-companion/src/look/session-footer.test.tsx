// @vitest-environment jsdom
import { cleanup, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { SessionFooterScene } from './session-footer';

afterEach(cleanup);

it.each(['all', 'expanded', 'queued', 'team', 'running'])('shows the live footer in Look: %s', async state => {
  const ready = vi.fn();
  render(<SessionFooterScene state={state} ready={ready} />);
  await waitFor(() => expect(ready).toHaveBeenCalled());
  const footer = document.querySelector('footer')!;
  if (state === 'all' || state === 'expanded') {
    const rows = footer.querySelectorAll('[data-agent-dock] > [data-team-line], [data-chip-frame] > [data-digest-row], [data-live-phase] > div:first-child');
    expect(rows).toHaveLength(3);
    rows.forEach(row => expect(row).toHaveClass('footer-row-height'));
  }
  expect(footer.querySelector('[data-live-phase]')).toBeVisible();
  expect(footer.querySelector('[data-live-phase]')).toHaveTextContent('Vis is working');
  expect(footer.querySelector('[data-composer-card]')).toBeVisible();
  expect(Boolean(footer.querySelector('[data-agent-dock]'))).toBe(!['queued', 'running'].includes(state));
  expect(Boolean(screen.queryByLabelText('Queued messages'))).toBe(!['team', 'running'].includes(state));
  if (state === 'expanded') expect(footer.querySelector('[data-agent-dock] [aria-expanded="true"]')).toBeVisible();
});
