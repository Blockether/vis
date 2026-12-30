// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

// jsdom has no audio devices, and hands-free voice does not start without them.
vi.mock('../lib/live-voice-audio', () => ({
  liveVoiceDeviceReason: () => null,
  liveVoiceNeedsVerification: () => false,
  createLiveVoiceAudio: vi.fn(),
}));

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
    expect(list).toContainElement(screen.getByRole('slider', { name: /next turn/ }));
  }
  if (state === 'expanded') expect(footer.querySelector('[data-agent-dock] [aria-expanded="true"]')).toBeVisible();
});

// User decision: a download adds a ring to the running line, beside the queue. It opens the bars under the line.
it('folds the downloads into the running line beside the queue', async () => {
  const ready = vi.fn();
  render(<SessionFooterScene state="download-both" ready={ready} />);
  await waitFor(() => expect(ready).toHaveBeenCalled(), { timeout: 5000 });
  const phase = document.querySelector('[data-live-phase]')!;
  const ring = await screen.findByRole('button', { name: 'Downloading transcription model, 10%; Downloading voice model, 42%', expanded: false });
  expect(phase).toContainElement(ring);
  expect(ring.compareDocumentPosition(screen.getByRole('button', { name: 'Queued, 3' })) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
  expect(screen.queryByRole('progressbar')).toBeNull();
  fireEvent.click(ring);
  expect(screen.getAllByRole('progressbar')).toHaveLength(2);
});

it('shows a failed download without a press', async () => {
  const ready = vi.fn();
  render(<SessionFooterScene state="download-failed" ready={ready} />);
  await waitFor(() => expect(ready).toHaveBeenCalled(), { timeout: 5000 });
  expect(screen.getByText(/Transcription model failed/)).toBeVisible();
  expect(screen.queryByRole('button', { name: /^Downloading/ })).toBeNull();
});
