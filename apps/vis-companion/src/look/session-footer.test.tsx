// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { SessionFooterScene } from './session-footer';

afterEach(cleanup);

it.each(['all', 'expanded', 'queued', 'team', 'running'])('shows the live footer in Look: %s', async state => {
  const ready = vi.fn();
  render(<SessionFooterScene state={state} ready={ready} />);
  await waitFor(() => expect(ready).toHaveBeenCalled());
  const footer = document.querySelector('footer')!;
  if (state === 'all' || state === 'expanded') {
    const rows = footer.querySelectorAll('[data-agent-dock] > [data-team-line], [data-live-phase] > div:first-child');
    expect(rows).toHaveLength(2);
    rows.forEach(row => expect(row).toHaveClass('footer-row-height'));
  }
  expect(footer.querySelector('[data-live-phase]')).toBeVisible();
  expect(footer.querySelector('[data-live-phase]')).toHaveTextContent('Vis is working');
  expect(footer.querySelector('[data-composer-card]')).toBeVisible();
  expect(Boolean(footer.querySelector('[data-agent-dock]'))).toBe(!['queued', 'running'].includes(state));
  expect(Boolean(screen.queryByRole('button', { name: 'Queued, 3', expanded: false }))).toBe(!['team', 'running'].includes(state));
  if (state === 'all') {
    // User report: the queue stood under the team, away from the line that opens it.
    fireEvent.click(screen.getByRole('button', { name: 'Queued, 3' }));
    const list = screen.getByRole('region', { name: 'Queued messages' });
    const after = (a: Element, b: Element) => a.compareDocumentPosition(b) & Node.DOCUMENT_POSITION_FOLLOWING;
    expect(after(footer.querySelector('[data-live-phase]')!, list)).toBeTruthy();
    expect(after(list, footer.querySelector('[data-agent-dock]')!)).toBeTruthy();
    expect(footer.querySelector('[data-live-phase]')).toContainElement(screen.getByRole('button', { name: 'Steer all' }));
  }
  if (state === 'expanded') expect(footer.querySelector('[data-agent-dock] [aria-expanded="true"]')).toBeVisible();
});
