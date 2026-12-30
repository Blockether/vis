// @vitest-environment jsdom
// Regression #201: group titles use presentation without changing operation identity.
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import groupingCases from '../../../../../contract/fixtures/activity-groups.json';
import { activityFrom } from '@/test-wire';
import { ActivityPanel } from './ActivityPanel';

afterEach(cleanup);

/** The head of the first search group. Two groups have the same title. */
const searches = () =>
  document.querySelector<HTMLElement>('[data-activity-group="0:search-1"] > button')!;

it('labels extension groups and preserves disclosures, arguments and live failures', () => {
  const sample = groupingCases.find(
    (sample) => sample.name === 'extension presentations label exact-operation groups',
  )!;
  const interleaved = activityFrom(sample.projection);
  const { rerender } = render(<ActivityPanel activity={interleaved} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect([...document.querySelectorAll('[data-activity-row]')].map(row =>
    row.getAttribute('data-activity-row'),
  )).toEqual(interleaved.rows.map(row => `0:${row.id}`));

  // Exercise the same extensions in consecutive runs, with matching searches together.
  const activity = structuredClone(interleaved);
  const order = ['search-1', 'search-3', 'search-2', 'status-1', 'status-2', 'lookup-1', 'lookup-2'];
  for (const row of activity.rows) row.sequence = order.indexOf(row.id) + 1;
  rerender(<ActivityPanel activity={activity} />);
  expect(
    [...document.querySelectorAll('[data-activity-group]')].map((group) =>
      group.getAttribute('data-activity-group'),
    ),
  ).toEqual(['0:search-1', '0:status-1', '0:lookup-1']);
  expect(screen.getAllByRole('button', { name: /Search reviews/ })).toHaveLength(2);
  expect(screen.getByRole('button', { name: /Check review deployment/ })).toBeVisible();
  // Closed groups show status in the tally; their operation details stay behind the chevron.
  expect(screen.queryByText(/Review service unavailable/)).toBeNull();
  expect(searches().textContent).toContain(
    '1 failed',
  );
  expect(screen.getByRole('button', { name: /Check review deployment/ }).textContent).toContain(
    '1 running',
  );
  expect(screen.queryByText(/Waiting for deployment · running/)).toBeNull();
  expect(document.body.textContent).not.toContain('reviews.search');
  expect(document.body.textContent).not.toContain('reviews.deployment_status');

  fireEvent.click(searches());
  // The opened group lists the failed call; the reason itself waits inside that step.
  expect(document.body.textContent).not.toContain('Review service unavailable');
  fireEvent.click(
    document.querySelector<HTMLElement>(
      '[data-activity-row="0:search-2"] [data-disclosure-toggle]',
    )!,
  );
  expect(document.body.textContent).toContain('Review service unavailable');
  const group = searches().nextElementSibling as HTMLElement;
  const argumentsHead = () => group.querySelector<HTMLElement>('[data-activity-arguments] > button')!;
  expect(
    group.querySelector('[data-activity-arguments]')?.getAttribute('data-activity-arguments'),
  ).toBe('0:search-1');
  fireEvent.click(argumentsHead());
  expect(
    [...group.querySelectorAll('[data-activity-row]')].map((row) =>
      row.getAttribute('data-activity-row'),
    ),
  ).toEqual(['0:search-1', '0:search-3', '0:search-2']);

  const settled = structuredClone(activity);
  settled.rows.find((row) => row.id === 'status-1')!.state = 'succeeded';
  settled.state = 'failed';
  settled.counts = { running: 0, succeeded: 6, failed: 1, cancelled: 0 };
  rerender(<ActivityPanel activity={settled} />);
  expect(
    searches().getAttribute('aria-expanded'),
  ).toBe('true');
  expect(
    argumentsHead().getAttribute('aria-expanded'),
  ).toBe('true');
});

it('keeps an extension disclosure open when its fallback gains a headline', () => {
  const sample = groupingCases.find(
    (sample) =>
      sample.name ===
      'first nonblank extension headline wins in entry order with operation fallback',
  )!;
  const presented = activityFrom(sample.projection);
  const missing = structuredClone(presented);
  missing.rows.forEach((row) => {
    delete row.presentation;
  });
  const { rerender } = render(<ActivityPanel activity={missing} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(screen.getByRole('button', { name: /reviews.search/ }));
  rerender(<ActivityPanel activity={presented} />);
  expect(
    screen.getByRole('button', { name: /Search open reviews/ }).getAttribute('aria-expanded'),
  ).toBe('true');
  expect(screen.getByRole('button', { name: /reviews.custom/ })).toBeVisible();
  expect(screen.getByRole('button', { name: /^Read/ })).toBeVisible();
});


it.each([1, 2])('keeps the Read chevron next to the verb for %i targets', (count) => {
  const base = activityFrom(groupingCases[0].projection);
  const rows = ['a.ts', 'b.ts'].slice(0, count).map((summary, sequence) => ({
    ...base.rows[0], id: summary, sequence, operation: 'cat', summary,
    presenter: 'observation' as const, signal: 'observation' as const, resources: [],
    presentation: { headline: 'Read', summary, content: [{ type: 'text' as const, text: 'contents' }] },
  }));
  render(<ActivityPanel inline activity={{ ...base, rows }} />);
  const button = screen.getByRole('button', { name: /^Read/ });
  const verb = button.querySelector('.activity-verb')!;
  expect(verb).toHaveTextContent(/^Read$/);
  expect(verb.lastElementChild).toHaveClass('lucide-chevron-right');
  expect(button.querySelectorAll('.lucide-chevron-right')).toHaveLength(1);
  fireEvent.click(button);
  expect(button).toHaveAttribute('aria-expanded', 'true');
  expect(verb.lastElementChild).toHaveClass('lucide-chevron-right');
});

it('previews every fitting target and drops the preview when a group opens', () => {
  const base = activityFrom(groupingCases[0].projection);
  const names = ['a.ts', 'b.ts', 'c.ts', 'd.ts'];
  const rows = names.map((summary, sequence) => ({
    ...base.rows[0], id: summary, sequence, operation: 'cat', summary,
    presentation: undefined, fallback: undefined,
  }));
  const view = render(<ActivityPanel inline activity={{ ...base, rows }} />);
  const button = screen.getByRole('button', { name: /^Read/ });
  const chevron = button.querySelector('.activity-verb svg');
  expect(chevron).toBeInTheDocument();
  expect(button.querySelectorAll('svg')).toHaveLength(1);
  expect(button).toHaveTextContent(names.join(', '));
  fireEvent.click(button);
  expect(button).not.toHaveTextContent('a.ts');
  expect(button.querySelector('.activity-verb svg')).toBe(chevron);
  fireEvent.click(button);
  view.rerender(<ActivityPanel inline activity={{ ...base, rows: rows.map(row => ({ ...row, operation: 'grep' })) }} />);
  expect(screen.queryByRole('button', { name: /^Search/ })).toBeNull();
  expect(screen.getByLabelText('Operation groups')).toHaveTextContent(names.join(', '));
});

it('names both tools in a mixed group and keeps a distinct Git group', () => {
  const base = activityFrom(groupingCases[0].projection);
  const rows = ['git status', 'npm run lint'].map((command, sequence) => ({
    ...base.rows[0], id: command, sequence, operation: 'bash', presenter: 'shell' as const,
    presentation: { headline: 'Shell', summary: '', content: [{ type: 'shell' as const, command: [command], output: [] }] },
  }));
  const view = render(<ActivityPanel inline activity={{ ...base, rows }} />);
  expect(screen.getByRole('button', { name: /^Git \+ npm/ })).toHaveTextContent('Checking Git status, Linting code');
  expect(view.container.querySelector('.activity-icon .lucide-square-terminal')).toBeTruthy();
  const log = { ...rows[1], presentation: { ...rows[1].presentation, content: [{ type: 'shell' as const, command: ['git log -1'], output: [] }] } };
  view.rerender(<ActivityPanel inline activity={{ ...base, rows: [rows[0], log] }} />);
  const group = screen.getByRole('button', { name: /^Git/ });
  expect(group).toHaveTextContent('Checking Git status, Reading commit history');
  expect(view.container.querySelector('.activity-icon .lucide-git-branch')).toBeTruthy();
  fireEvent.click(group);
  expect(screen.getByTitle('git log -1')).toHaveTextContent('Reading commit history');
});

it('keeps Shell when a mixed group includes an unknown program', () => {
  const base = activityFrom(groupingCases[0].projection);
  const rows = ['npm test', 'spel open'].map((command, sequence) => ({
    ...base.rows[0], id: command, sequence, operation: 'bash', presenter: 'shell' as const,
    presentation: { headline: 'Shell', summary: '', content: [{ type: 'shell' as const, command: [command], output: [] }] },
  }));
  render(<ActivityPanel inline activity={{ ...base, rows }} />);
  expect(screen.getByRole('button', { name: /^Shell/ })).toHaveTextContent('Running tests, spel open');
});

it('describes searches without regex syntax, query counts or separator dots', () => {
  const base = activityFrom(groupingCases[0].projection);
  const rows = [String.raw`(function|const|class) (operationGroups|mergeActivity)\b`,
    String.raw`\bopenPath\b\s*[=(:] | openReviewPath`].map((summary, sequence) => ({
    ...base.rows[0], id: String(sequence), sequence, operation: 'grep', summary,
    presentation: undefined, fallback: { headline: 'Searched', object: summary }, resources: [],
  }));
  const view = render(<ActivityPanel inline activity={{ ...base, rows }} />);
  const list = screen.getByLabelText('Operation groups');
  expect([...list.querySelectorAll('code')].map(node => node.textContent)).toEqual(['operationGroups', 'openPath']);
  expect(list).toHaveTextContent('Definitions of operationGroups');
  expect(list).toHaveTextContent('openPath');
  expect(list).not.toHaveTextContent(/[\\|·*]|queries|\+\d/);
  expect(list.querySelector('button')).toBeNull();
  view.rerender(<ActivityPanel inline activity={{ ...base, rows: rows.slice(1) }} />);
  expect(list).toHaveTextContent('openPath');
  expect(list).not.toHaveTextContent(/[\\|·*]/);
});

it.each(['cat', 'ls', 'grep'])('styles single and grouped %s targets as code', operation => {
  const base = activityFrom(groupingCases[0].projection);
  const names = ['alpha', 'beta'];
  const rows = names.map((summary, sequence) => ({
    ...base.rows[0], id: summary, sequence, operation, summary, resources: [],
    presentation: undefined, fallback: { headline: operation, object: summary },
  }));
  const view = render(<ActivityPanel inline activity={{ ...base, rows }} />);
  const targets = () => [...screen.getByLabelText('Operation groups').querySelectorAll('code')].map(node => node.textContent);
  expect(targets()).toEqual(names);
  view.rerender(<ActivityPanel inline activity={{ ...base, rows: rows.slice(0, 1) }} />);
  expect(targets()).toEqual(['alpha']);
});
