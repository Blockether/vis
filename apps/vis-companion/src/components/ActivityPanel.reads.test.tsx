// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import readFixture from '../../../../contract/fixtures/activity-reads.json';
import type { ActivityProjection } from '../lib/wire.generated';
import { activityProjectionFromWire } from '../lib/activity';
import { ActivityPanel } from './ActivityPanel';

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
});

function reads(): ActivityProjection {
  return structuredClone(readFixture) as ActivityProjection;
}

function openReads(activity = reads()) {
  const view = render(<ActivityPanel activity={activity} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  const group = document.querySelector<HTMLElement>('[data-activity-group] > button');
  if (group) fireEvent.click(group);
  return view;
}

it('accepts opaque read target identities and rejects malformed ones', () => {
  expect(activityProjectionFromWire(readFixture)).toEqual(readFixture);
  for (const key of ['', 'a'.repeat(63), 'A'.repeat(64), 42, null]) {
    const activity = structuredClone(readFixture);
    Object.assign(activity.rows[0], { read_key: key });
    expect(activityProjectionFromWire(activity)).toBeNull();
  }
});

it('merges ranges into one summary without a disclosure or changing invocation counts', () => {
  const activity = reads();
  openReads(activity);
  expect(screen.getByRole('button', { name: 'Collapse Activity' })).toHaveTextContent(
    '2 observations',
  );
  expect(document.querySelectorAll('[data-activity-row]')).toHaveLength(1);
  const row = document.querySelector('[data-activity-row="0:read-1"]')!;
  expect(row).not.toHaveTextContent(/Read|^·/);
  expect(row).toHaveTextContent('PLAN.md · lines 583–584, 615–616');
  expect(within(row as HTMLElement).queryByRole('button')).toBeNull();
  expect(within(row as HTMLElement).getByLabelText('Duration 3ms')).toBeVisible();
  expect(row.querySelector('[data-activity-content]')).toBeNull();
  expect(activity).toEqual(readFixture);
});

it('shows only the arguments under a shared operation and keeps distinct headlines', () => {
  const activity = reads();
  activity.rows.forEach((row, index) => {
    delete row.read_key;
    delete row.argument_key;
    delete row.presentation;
    row.fallback = { headline: index ? 'Read failed' : 'Read', object: `file-${index}.rs` };
  });
  openReads(activity);
  const rows = document.querySelectorAll('[data-activity-row]');
  expect(rows[0]).toHaveTextContent(/^file-0.rs/);
  expect(rows[1]).toHaveTextContent('Read failed ·file-1.rs');
});

it('updates the summary-only row when another range arrives', () => {
  const activity = reads();
  const view = openReads({ ...activity, rows: activity.rows.slice(0, 1) });
  view.rerender(<ActivityPanel activity={activity} />);
  fireEvent.click(screen.getByRole('button', { name: /^Read/ }));
  const row = document.querySelector('[data-activity-row]')!;
  expect(document.querySelectorAll('[data-activity-row]')).toHaveLength(1);
  expect(row).toHaveTextContent('PLAN.md · lines 583–584, 615–616');
  expect(row.querySelector('[data-activity-content]')).toBeNull();
});

it('keeps explicitly opened content mounted when another range arrives', () => {
  const activity = reads();
  activity.rows.forEach((row, index) => {
    row.presentation!.content = [{ type: 'code', text: `Snapshot ${index + 1}` }];
  });
  const view = openReads({ ...activity, rows: activity.rows.slice(0, 1) });
  const row = document.querySelector('[data-activity-row]')!;
  fireEvent.click(within(row as HTMLElement).getByRole('button'));
  const content = row.querySelector('[data-activity-content]')!;
  const firstCode = content.firstElementChild!;
  view.rerender(<ActivityPanel activity={activity} />);
  expect(row.isConnected).toBe(true);
  expect(content.isConnected).toBe(true);
  expect(firstCode.isConnected).toBe(true);
  expect(content).toHaveTextContent('Snapshot 2');
});

it.each([
  'missing',
  'different',
  'failed',
  'running',
  'cancelled',
  'sections',
  'children',
  'errors',
])('keeps %s reads separate instead of hiding evidence', (reason) => {
  const activity = reads();
  const row = activity.rows[1];
  if (reason === 'missing') delete row.read_key;
  if (reason === 'different') row.read_key = 'd'.repeat(64);
  if (reason === 'failed') {
    row.state = 'failed';
    row.error_summary = 'Permission denied';
  }
  if (reason === 'running' || reason === 'cancelled') row.state = reason;
  if (reason === 'sections')
    row.presentation!.sections = [{ headline: 'Details', summary: '', content: [] }];
  if (reason === 'children') row.children = [{ ...activity.rows[0], id: 'child' }];
  if (reason === 'errors') row.evidence = [{ kind: 'error', text: 'Read evidence' }];
  if (reason === 'custom') row.presentation!.headline = 'Inspect file';
  openReads(activity);
  expect(document.querySelectorAll('[data-activity-depth="0"]')).toHaveLength(2);
  if (reason === 'failed') {
    expect(screen.queryByText('Permission denied')).toBeNull();
    fireEvent.click(
      document.querySelector<HTMLElement>(
        '[data-activity-row="0:read-2"] [data-disclosure-toggle]',
      )!,
    );
    expect(screen.getAllByText('Permission denied').length).toBeGreaterThan(0);
  }
});

it('preserves explicit content and truncation without inventing durations', () => {
  const activity = reads();
  activity.rows[0].presentation!.content = [
    { type: 'code', text: '583 │ Verify the affected tests.' },
  ];
  activity.rows[1].presentation!.summary = activity.rows[0].presentation!.summary;
  activity.rows[1].presentation!.content = [
    { type: 'code', text: '583 │ Updated plan text.' },
    { type: 'code', text: '' },
  ];
  activity.rows[1].is_truncated = true;
  delete activity.rows[1].duration_ms;
  openReads(activity);
  expect(document.querySelectorAll('[data-activity-row]')).toHaveLength(1);
  const row = document.querySelector('[data-activity-row]')!;
  expect(within(row as HTMLElement).queryByLabelText(/^Duration /)).toBeNull();
  fireEvent.click(within(row as HTMLElement).getByRole('button'));
  expect(row.textContent).toContain('583 │ Verify the affected tests.');
  expect(row.textContent).toContain('583 │ Updated plan text.');
  expect(row.textContent).not.toContain('Details truncated');
});
