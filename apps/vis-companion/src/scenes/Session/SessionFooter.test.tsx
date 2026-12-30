// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { SessionViewModel } from './model';
import { QueueToggle } from '@/scenes/QueuedTurnsTray/QueuedTurnsTray';
import { PhaseStatus } from './SessionFooter';

const model = (queued: unknown[]) => ({
  turnState: { connected: true, runningTurn: { status: 'running', startedAt: Date.now(), request: 'Fix it' } },
  turnQueue: { visibleQueue: queued },
  visibleTurns: {},
  sessionFiles: { sessionRoots: [] },
  recordingUpdates: { watching: false },
}) as unknown as SessionViewModel;

afterEach(cleanup);

// User report: the running line looked detached on top of the queued messages.
describe('PhaseStatus above the queue', () => {
  const band = (queued: unknown[]) => render(<PhaseStatus model={model(queued)} joined={false} />)
    .container.querySelector('[data-live-phase]');

  it('tops the queue with the same line and inset', () => {
    expect(band([{}])).toHaveClass('border-b', 'border-edge', 'sm:border', 'sm:border-b-0', 'sm:border-field-edge', 'edge-inner');
  });

  it('joins the composer with the same line when nothing is queued', () => {
    expect(band([])).toHaveClass('border-b', 'border-edge', 'sm:border', 'sm:border-b-0', 'sm:border-field-edge', 'edge-inner');
    // User report: the running line was higher than the queued messages under it.
    expect(band([])!.firstElementChild).toHaveClass('footer-row-height');
  });
});

// User decision: the running line carries the queue, so a folded queue adds no row.
describe('the queue in the running line', () => {
  it.each([false, true])('shows the queue by its icon beside the clock and opens it (team: %s)', (joined) => {
    const onOpenChange = vi.fn();
    const { container } = render(<PhaseStatus model={model([{}, {}])} joined={joined}
      controls={<QueueToggle count={2} open={false} onOpenChange={onOpenChange} listId="queue" />} />);
    // By role: a control inside an aria-hidden line would not be found.
    const toggle = screen.getByRole('button', { name: 'Queued, 2', expanded: false });
    expect(container.querySelector('[data-live-phase]')).toContainElement(toggle);
    // User decision: the icon only, without the word and a chevron.
    expect(toggle).toHaveTextContent(/^$/);
    expect(toggle.querySelectorAll('svg')).toHaveLength(1);
    expect(toggle.querySelector('svg')).toHaveClass('lucide-list-plus');
    fireEvent.click(toggle);
    expect(onOpenChange).toHaveBeenCalledExactlyOnceWith(true);
  });
});
