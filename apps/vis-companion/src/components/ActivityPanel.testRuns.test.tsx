// @vitest-environment jsdom
// Regression, session 9824ba74: a js.run_tests receipt drew a framed card below the
// Read, Search and Shell groups. Test runs are one group, Tests (JS, RUST), of plain rows.
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { ActivityPanel } from './ActivityPanel';
import type { ActivityProjection, ActivityRow } from '../lib/activity';
import { ACTIVITY_RESULTS } from '../dev/story-data';

afterEach(cleanup);

function run(id: string, operation: string, passed: number, failed: number, sequence: number): ActivityRow {
  return {
    ...structuredClone(ACTIVITY_RESULTS).rows[0],
    id,
    sequence,
    operation,
    presenter: 'tests',
    state: 'succeeded',
    children: undefined,
    error_summary: undefined,
    resources: [],
    evidence: [],
    presentation: {
      headline: operation,
      summary: `${failed} failed, ${passed} passed`,
      verdict: failed ? 'failed' : 'passed',
      content: [{
        type: 'tally',
        total: passed + failed,
        segments: [
          { label: 'passed', count: passed, tone: 'ok' },
          { label: 'failed', count: failed, tone: 'error' },
        ],
      }],
    },
  };
}

function paint(rows: ActivityRow[]) {
  const projection: ActivityProjection = {
    state: 'succeeded',
    counts: { running: 0, succeeded: rows.length, failed: 0, cancelled: 0 },
    rows,
  };
  render(<ActivityPanel activity={projection} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
}

it('shows one test run as a Tests (JS) group with its counts, no framed card', () => {
  paint([run('js', 'js.run_tests', 23, 31, 1)]);
  const group = screen.getByRole('button', { name: /^Tests \(JS\)/ });
  expect(group).toHaveTextContent('31 failed · 23 passed');
  expect(document.querySelector('[data-activity-rich]')).toBeNull();
  expect(document.querySelector('[data-tally-track]')).toBeNull();
  fireEvent.click(group);
  const row = document.querySelector<HTMLElement>('[data-activity-row="0:js"]')!;
  expect(row).not.toHaveAttribute('data-activity-rich');
  expect(row.querySelector('[data-activity-tally]')).toHaveTextContent('31 failed · 23 passed');
  // The full bar is detail: it opens with the row, and a finished run drops 54 / 54.
  fireEvent.click(screen.getByRole('button', { name: /js\.run_tests/ }));
  expect(row.querySelector('[data-tally-track]')).not.toBeNull();
  expect(row.textContent).not.toContain('54 / 54');
});

it('joins runs of several languages into one Tests group', () => {
  paint([run('js', 'js.run_tests', 23, 31, 1), run('rs', 'rs.run_tests', 41, 0, 2)]);
  const group = screen.getByRole('button', { name: /^Tests \(JS, RUST\) ×2/ });
  expect(group).toHaveTextContent('1 failed');
  expect(document.querySelector('[data-activity-rich]')).toBeNull();
});
