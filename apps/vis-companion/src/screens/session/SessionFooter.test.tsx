// @vitest-environment jsdom
import { cleanup, render } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';
import type { SessionViewModel } from './model';
import { PhaseStatus } from './SessionFooter';

const model = (queued: unknown[]) => ({
  turnState: { connected: true, runningTurn: { status: 'running', startedAt: Date.now(), request: 'Fix it', iterations: [] } },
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

  it('tops the queue card with the same frame and inset', () => {
    expect(band([{}])).toHaveClass('border', 'border-b-0', 'border-edge', 'px-(--layout-gutter)');
  });

  it('joins the composer with the same frame when nothing is queued', () => {
    expect(band([])).toHaveClass('border', 'border-b-0', 'border-edge', 'py-(--layout-sm)', 'px-(--layout-gutter)');
  });
});
