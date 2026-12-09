// @vitest-environment jsdom
import { fireEvent, render, screen, within } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { ActivityPanel } from './ActivityPanel';
import { activityProjectionFromWire } from '../lib/activity';
import { TONE_WORD } from '../lib/view-ink';
import shellGallery from '../../../../contract/fixtures/activity-shell.json';

const projections = shellGallery.map(({ projection }) => activityProjectionFromWire(projection)!);

/** Whether the terminal box carries an exit code: the command ended. */
function ended(row: (typeof projections)[number]['rows'][number]) {
  return Boolean(row.presentation?.content.some((block) => block.type === 'terminal' && block.exit !== undefined));
}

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
  // A real session showed a passed mark on a server that still ran after its call returned.
  it('marks a command as passed only when the engine gives that verdict', () => {
    for (const { row, element } of rows()) {
      const verdict = row.presentation?.verdict;
      const tone =
        row.state === 'running'
          ? 'running'
          : verdict === 'failed'
            ? 'error'
            : verdict === 'passed' || ended(row)
              ? 'ok'
              : 'idle';
      expect(element.querySelector('.sr-only')?.textContent, row.presentation?.headline).toBe(`, ${TONE_WORD[tone]}`);
    }
  });

  // User report: a green check beside every passed command and read was noise.
  it('draws a mark only for a command that asks for attention', () => {
    for (const { row, element } of rows()) {
      const verdict = row.presentation?.verdict;
      const passed = row.state === 'succeeded' && (verdict === 'passed' || (verdict === undefined && ended(row)));
      const mark = element.querySelector('svg.text-ok, svg.text-err, svg.text-warn, svg.text-accent-ink, svg.text-dialog-hint');
      expect(mark == null, row.presentation?.headline).toBe(passed);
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
