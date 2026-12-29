// @vitest-environment jsdom
// #233: live Activity must keep mounted rows and the reader's disclosure choices.
import { fireEvent, render, screen } from '@testing-library/react';
import { expect, it } from 'vitest';
import { ActivityPanel } from './ActivityPanel';
import type { ActivityProjection } from '../lib/wire.generated';

/** Two reads of one block. */
function reads(): ActivityProjection {
  return {
    state: 'succeeded',
    counts: { running: 0, succeeded: 2, failed: 0, cancelled: 0 },
    rows: [1, 2].map((sequence) => ({
      id: `op-${sequence}`,
      sequence,
      operation: 'cat',
      presenter: 'observation',
      signal: 'observation',
      state: 'succeeded',
      summary: `src/review-${sequence}.rs`,
      resources: [],
      evidence: [],
      presentation: {
        headline: `src/review-${sequence}.rs`,
        summary: '',
        content: [{ type: 'text', text: `Read result ${sequence}` }],
      },
    })),
  };
}

function openFirstRead() {
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  const group = screen.queryByRole('button', { name: /^Read/ });
  if (group) fireEvent.click(group);
  const row = document.querySelector('[data-activity-row]')!;
  fireEvent.click(row.querySelector('button')!);
  return { row, content: screen.getByText('Read result 1') };
}

it('mounts only the row heading until the reader opens its details', () => {
  const activity = reads();
  const { container } = render(<ActivityPanel inline activity={{ ...activity, rows: activity.rows.slice(0, 1) }} />);
  const row = container.querySelector('[data-activity-row]')!;
  expect(screen.queryByText('Read result 1')).toBeNull();
  expect(container.querySelector('[data-slot="collapsible-content"]')).toBeNull();
  const button = row.querySelector('button')!;
  fireEvent.click(button);
  expect(screen.getByText('Read result 1')).toBeVisible();
  fireEvent.click(button);
  expect(screen.queryByText('Read result 1')).toBeNull();
});

it('retains group, row and content nodes across live updates', () => {
  const activity = reads();
  const view = render(<ActivityPanel activity={activity} />);
  const { row, content } = openFirstRead();
  const group = screen.getByRole('button', { name: /^Read/ });
  for (const duration_ms of [200, 300, 400]) {
    const updated = structuredClone(activity);
    updated.rows[1].duration_ms = duration_ms;
    view.rerender(<ActivityPanel activity={updated} />);
    expect(group.isConnected).toBe(true);
    expect(group).toHaveAttribute('aria-expanded', 'true');
    expect(row.isConnected).toBe(true);
    expect(content).toBeVisible();
  }
});

it.each([false, true])(
  'keeps a singleton mounted when a repeat arrives (same arguments: %s)',
  (same) => {
    const activity = reads();
    if (same)
      activity.rows.forEach((row) => {
        row.argument_key = 'same';
      });
    const view = render(
      <ActivityPanel activity={{ ...activity, rows: activity.rows.slice(0, 1) }} />,
    );
    const { row, content } = openFirstRead();
    view.rerender(<ActivityPanel activity={activity} />);
    expect(row.isConnected).toBe(true);
    expect(content).toBeVisible();
    expect(screen.getByRole('button', { name: /^Read/ })).toHaveAttribute(
      'aria-expanded',
      'true',
    );
  },
);
