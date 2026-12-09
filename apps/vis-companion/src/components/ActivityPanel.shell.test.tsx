// @vitest-environment jsdom
import { fireEvent, render, screen, within } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { ActivityPanel } from './ActivityPanel';
import { activityProjectionFromWire } from '../lib/activity';
import shellGallery from '../../../../contract/fixtures/activity-shell.json';

const projections = shellGallery.map(({ projection }) => activityProjectionFromWire(projection)!);

function rows() {
  render(<ActivityPanel activity={projections} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  for (const group of screen.getByRole('list', { name: 'Operation groups' }).children) {
    fireEvent.click(within(group as HTMLElement).getAllByRole('button', { expanded: false })[0]);
  }
  // The panel joins the projections, so each row id has its projection index in front.
  return projections.map(({ rows: [row] }, index) => ({
    row,
    element: document.querySelector<HTMLElement>(`[data-activity-row="${index}:${row.id}"]`)!,
  }));
}

describe('Bash rows of the engine fixture', () => {
  // User report: marks beside commands (running, no exit, stopped, failed) were noise.
  it('draws no mark for a command in any state', () => {
    for (const { row, element } of rows()) {
      const mark = element.querySelector('svg.text-ok, svg.text-err, svg.text-warn, svg.text-accent-ink, svg.text-dialog-hint');
      expect(mark, row.presentation?.headline).toBeNull();
    }
  });

  // User report: a finished `rg` with no match (exit 1) still drew a grey mark.
  it('draws no mark for a command that ended without a verdict', () => {
    const projection = structuredClone(shellGallery[3].projection);
    const row = projection.rows[0] as { presentation: Record<string, unknown> };
    delete row.presentation.verdict;
    delete row.presentation.outcome;
    render(<ActivityPanel activity={[activityProjectionFromWire(projection)!]} />);
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    expect(document.querySelector('svg.text-err, svg.text-dialog-hint')).toBeNull();
  });

  it('writes the reason of a failed command on its own line, and no reason for a passed one', () => {
    for (const { row, element } of rows()) {
      const outcome = element.querySelector('p[data-activity-outcome]');
      if (row.presentation?.verdict === 'failed') {
        expect(outcome?.textContent).toBe(row.presentation.outcome);
      } else {
        expect(outcome).toBeNull();
      }
    }
  });
});
