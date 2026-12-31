// @vitest-environment jsdom
// Regression #251: List summaries stay concise until a specific call is opened.
import { fireEvent, render, screen, within } from '@testing-library/react';
import { expect, it } from 'vitest';
import { ACTIVITY_LISTING, ACTIVITY_LISTING_BATCH } from '@/test-data/gateway-data';
import { ActivityPanel } from './ActivityPanel';

function listings() {
  const activity = structuredClone(ACTIVITY_LISTING);
  activity.rows.push({
    ...structuredClone(activity.rows[0]),
    id: 'ls-2',
    sequence: 2,
    presentation: {
      headline: 'Listed apps/vis-companion/test',
      summary: '0 directories · 1 file',
      content: [{ type: 'table', columns: ['Name'], rows: [['second.test.ts']] }],
    },
  });
  activity.counts.succeeded = 2;
  return activity;
}

it.each([false, true])('keeps grouped List concise (streamed: %s)', (streamed) => {
  const activity = listings();
  const view = render(
    <ActivityPanel activity={streamed ? { ...activity, rows: activity.rows.slice(0, 1) } : activity} />,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  if (streamed) view.rerender(<ActivityPanel activity={activity} />);
  const group = screen.getByRole('button', { name: /^List/ });
  expect(group).toHaveAttribute('aria-expanded', 'false');
  expect(document.querySelector('[data-activity-row]')).toBeNull();
  expect(screen.queryByRole('table')).toBeNull();

  fireEvent.click(group);
  expect(screen.getByText('3 directories · 2 files')).toBeVisible();
  expect(screen.queryByRole('table')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /Listed apps\/vis-companion\/test/ }));
  expect(screen.getAllByRole('table')).toHaveLength(1);
  expect(screen.getByText('second.test.ts')).toBeVisible();
  expect(screen.queryByText('main.tsx')).toBeNull();

  view.rerender(<ActivityPanel activity={structuredClone(activity)} />);
  expect(group).toHaveAttribute('aria-expanded', 'true');
  expect(screen.getByText('second.test.ts')).toBeVisible();
});

it('keeps multi-directory sections behind their List call', () => {
  render(<ActivityPanel activity={ACTIVITY_LISTING_BATCH} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(screen.getByText('7 entries')).toBeVisible();
  expect(document.querySelector('[data-activity-section]')).toBeNull();
  const call = screen.getByRole('button', { name: /Listed 2 directories/ });
  fireEvent.click(call);
  expect(document.querySelectorAll('[data-activity-section]')).toHaveLength(2);
  expect(screen.queryByRole('table')).toBeNull();
  const section = document.querySelectorAll('[data-activity-section]')[1] as HTMLElement;
  fireEvent.click(within(section).getByRole('button'));
  expect(screen.getByText('listing.test.ts')).toBeVisible();
  expect(screen.queryByText('main.tsx')).toBeNull();
  fireEvent.click(call);
  expect(document.querySelector('[data-activity-section]')).toBeNull();
  expect(screen.queryByRole('table')).toBeNull();
});

function plainListings(paths: string[]) {
  const activity = structuredClone(ACTIVITY_LISTING);
  const { presentation: _, ...row } = activity.rows[0];
  activity.rows = paths.map((path, index) => ({
    ...row, id: `ls-${index}`, sequence: index + 1, summary: path, resources: [],
  }));
  activity.counts.succeeded = paths.length;
  return activity;
}

it.each([
  ['one call', ['/Users/ana/.vis/logs'], ['~/.vis/logs']],
  ['folders with one name', ['/Users/ana/a/logs', '/Users/ana/b/logs'], ['~/a/logs', '~/b/logs']],
  ['a folder outside home', ['/var/logs'], ['/var/logs']],
])('shows the home folder of List as a tilde: %s', (_name, paths, shown) => {
  const { container } = render(<ActivityPanel activity={plainListings(paths)} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect([...container.querySelectorAll('code')].map((code) => code.textContent)).toEqual(shown);
});

it.each([['ls', 'List'], ['cat', 'Read'], ['grep', 'Search'], ['patch', 'Patch']])(
  'names a %s call without a receipt %s', (operation, name) => {
    for (const count of [1, 2]) {
      const activity = plainListings(['/Users/ana/a.ts', '/Users/ana/b.ts'].slice(0, count));
      for (const row of activity.rows) row.operation = operation;
      const { container, unmount } = render(<ActivityPanel activity={activity} />);
      fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
      const group = screen.queryByRole('button', { name: new RegExp('^' + name) });
      if (count === 2 && group) fireEvent.click(group);
      expect(container.textContent).toContain(name);
      expect(container.textContent).not.toMatch(new RegExp(`\\b${operation}\\b`));
      unmount();
    }
  });

it('shows a tilde in the heading of a repeated List call', () => {
  const { container } = render(
    <ActivityPanel activity={plainListings(['/Users/ana/logs', '/Users/ana/logs', '/Users/ana/src'])} />,
  );
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(screen.getByRole('button', { name: /^List/ }));
  expect(container.textContent).toContain('~/logs');
  expect(container.textContent).not.toContain('/Users/ana');
});
