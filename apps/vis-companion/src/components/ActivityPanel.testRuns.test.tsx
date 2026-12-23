// @vitest-environment jsdom
// Regression, session 9824ba74: a js.run_tests receipt drew a framed card below the
// Read, Search and Shell groups. Test runs are one group, Tests (JS, RUST), of plain rows.
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { digestCaption } from '../lib/digest-caption';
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

it('shows one test run once without a disclosure for counts alone', () => {
  paint([{ ...run('js', 'js.run_tests', 12, 0, 1), duration_ms: 125 }]);
  const row = screen.getByText('Tests').closest('[data-activity-row]')!;
  expect(row).toHaveTextContent('12 passed');
  expect(row).toHaveTextContent('125ms');
  expect(row.querySelector('button')).toBeNull();
  expect(document.querySelectorAll('[data-language-logo]')).toHaveLength(1);
  expect(document.querySelectorAll('[data-activity-tally]')).toHaveLength(1);
});

it('opens failure details directly from a single test row', () => {
  const js = run('js', 'js.run_tests', 23, 31, 1);
  js.presentation!.content!.push({ type: 'text', text: 'Failure details' });
  paint([js]);
  const head = screen.getByRole('button', { name: /^Tests/ });
  expect(head).toHaveTextContent('23 passed · 31 failed');
  expect(document.querySelector('[data-activity-rich]')).toBeNull();
  fireEvent.click(head);
  expect(screen.getByText('Failure details')).toBeVisible();
  expect(document.querySelector('[data-tally-track]')).toBeNull();
  expect(document.body).not.toHaveTextContent('54 / 54');
  expect(document.body.textContent!.split('31 failed')).toHaveLength(2);
  expect(document.querySelectorAll('[data-language-logo]')).toHaveLength(1);
});

it('joins runs of several languages into one Tests group', () => {
  paint([run('js', 'js.run_tests', 23, 31, 1), run('rs', 'rs.run_tests', 41, 0, 2)]);
  const group = screen.getByRole('button', { name: /^Tests \(JS, RUST\) ×2/ });
  expect(group.querySelector('[title="passed"]')).toHaveTextContent('64 passed');
  expect(group.querySelector('[title="failed"]')).toHaveTextContent('31 failed');
  expect(group.querySelector('.lucide-circle-check')).toBeInTheDocument();
  expect(group.querySelector('.lucide-circle-x')).toBeInTheDocument();
  expect(document.querySelector('[data-activity-rich]')).toBeNull();
});

function check(id: string, operation: string, presenter: 'lint' | 'format', summary: string, passed: boolean, sequence: number): ActivityRow {
  return {
    ...run(id, operation, 0, 0, sequence),
    presenter,
    presentation: {
      headline: operation,
      summary,
      verdict: passed ? 'passed' : 'failed',
      content: [{ type: 'code', text: 'let x = 1;', start_line: 4, marks: [4] }],
    },
  } as ActivityRow;
}

it('groups language checks and formats by language, as plain rows', () => {
  paint([
    check('py', 'py.check', 'lint', '2 errors in 3 files', false, 1),
    check('rs', 'rs.check', 'lint', 'no findings in 9 files', true, 2),
    check('fmt', 'js.format', 'format', '1 file reformatted', true, 3),
  ]);
  const checks = screen.getByRole('button', { name: /^Checks \(PY, RUST\) ×2/ });
  expect(checks).toHaveTextContent('1 failed');
  const format = screen.getByRole('button', { name: /^Format \(JS\)/ });
  expect(format).toHaveTextContent('1 file reformatted');
  fireEvent.click(checks);
  expect(document.querySelector('[data-activity-rich]')).toBeNull();
  expect(document.querySelector('[data-activity-row="0:py"]')).toHaveTextContent('2 errors in 3 files');
});

it('names concurrent test tools and shows the language marks beside the results', () => {
  const rows = [run('r', 'rs.run_tests', 1, 0, 1), run('c', 'clj.run_tests', 1, 0, 2)];
  expect(digestCaption('', rows, [], []).title).toBe('Testing Rust and Clojure');
  paint(rows);
  fireEvent.click(screen.getByRole('button', { name: /^Tests/ }));
  for (const id of ['r', 'c']) {
    const row = document.querySelector(`[data-activity-row="0:${id}"]`)!;
    expect(row.querySelector('[data-language-logo]')).not.toBeNull();
    expect(row.querySelector('button')).toBeNull();
    expect(row.querySelector('[data-tally-track]')).toBeNull();
  }
  expect(document.querySelectorAll('[data-activity-row] .lucide-circle-check')).toHaveLength(2);
  expect(document.body).not.toHaveTextContent('run_tests');
});

it.each([
  ['rs.check', 'lint', 'Linting Rust'],
  ['py.format', 'format', 'Formatting Python'],
] as const)('names %s by its work in the digest and in Activity', (operation, presenter, title) => {
  const row = check('a', operation, presenter, 'no findings', true, 1);
  expect(digestCaption('', [row], [], []).title).toBe(title);
  row.presentation!.headline = `${operation} · vis-engine`;
  expect(digestCaption('', [row], [], []).title).toBe(`${title} · vis-engine`);
  paint([row]);
  fireEvent.click(screen.getByRole('button', { name: /^(Checks|Format) / }));
  expect(document.body).toHaveTextContent(`${title} · vis-engine`);
  expect(document.body).not.toHaveTextContent(operation);
});

it('names concurrent checks of several languages once', () => {
  const rows = [check('r', 'rs.check', 'lint', '', true, 1), check('j', 'js.check', 'lint', '', true, 2)];
  expect(digestCaption('', rows, [], []).title).toBe('Linting Rust and JavaScript');
});

it('keeps test targets while the tools run and prefers them to a thinking heading', () => {
  const row = run('r', 'rs.run_tests', 0, 0, 1);
  row.state = 'running';
  row.presentation = { headline: 'Rust · vis-lang', summary: '', content: [] };
  expect(digestCaption('', [row], [], []).title).toBe('Testing Rust · vis-lang');
  expect(digestCaption('**Verify packages**', [row], [], []).title).toBe('Testing Rust · vis-lang');
  expect(digestCaption('**Verify packages**', [], [{ source: 'run()' }], []).title).toBe('Verify packages');
});

it('uses a distinct mark for every built-in language and shows only the count beside it', () => {
  const languages = ['rs', 'clj', 'py', 'js'];
  paint(languages.map((lang, i) => run(lang, lang + '.run_tests', 1, 0, i)));
  fireEvent.click(screen.getByRole('button', { name: /^Tests/ }));
  for (const language of languages) {
    const row = document.querySelector(`[data-activity-row="0:${language}"]`)!;
    expect(row.querySelector('.sr-only')).toHaveTextContent(/Rust|Clojure|Python|JavaScript/);
    expect(row.querySelector('[data-language-logo]')).toHaveAttribute('data-language-logo', language);
    expect(row.querySelector('[data-activity-tally]')).toHaveTextContent('1 passed');
  }
});

it('sizes the result columns for single, double and triple digit counts', () => {
  const row = run('clj', 'clj.run_tests', 123, 12, 1);
  const tally = row.presentation!.content![0];
  if (tally.type !== 'tally') throw new Error('Expected test counts');
  tally.total = 138;
  tally.segments.push({ label: 'skipped', count: 3, tone: 'idle' });
  paint([run('rs', 'rs.run_tests', 1, 0, 2), row]);
  fireEvent.click(screen.getByRole('button', { name: /^Tests/ }));
  const counts = document.querySelectorAll('[data-activity-row="0:clj"] [data-count-digits]');
  // Spare column width belongs after the number, away from its icon.
  for (const count of document.querySelectorAll('[data-count-digits]')) {
    expect(count).toHaveClass('text-left');
  }
  expect([...counts].map((node) => [node.textContent, node.getAttribute('data-count-digits')]))
    .toEqual([['123', '3'], ['12', '2'], ['3', '1']]);
});

it('ends each test tally with its duration and sums the group before rounding', () => {
  paint([
    { ...run('js', 'js.run_tests', 8, 1, 1), duration_ms: 625 },
    { ...run('rs', 'rs.run_tests', 4, 0, 2), duration_ms: 875 },
  ]);
  const group = screen.getByRole('button', { name: /^Tests/ });
  expect(group.querySelector('[data-activity-tally]')).toHaveTextContent('12 passed · 1 failed');
  fireEvent.click(group);
  for (const [element, duration] of [
    [group, '1.5s'],
    [document.querySelector('[data-activity-row="0:js"]')!, '625ms'],
    [document.querySelector('[data-activity-row="0:rs"]')!, '875ms'],
  ] as const) {
    expect(element.querySelectorAll('time')).toHaveLength(1);
    const tally = element.querySelector('[data-activity-tally]')!;
    expect(tally).toHaveClass('ml-auto');
    expect(tally.lastElementChild).toHaveAttribute('aria-label', `Duration ${duration}`);
  }
});

it('omits a partial total when a run has no duration', () => {
  paint([
    { ...run('js', 'js.run_tests', 8, 1, 1), duration_ms: 625 },
    { ...run('rs', 'rs.run_tests', 4, 0, 2), duration_ms: undefined },
  ]);
  expect(screen.getByRole('button', { name: /^Tests/ }).querySelector('time')).toBeNull();
});

it('keeps the test target visible beside its logo and the language accessible', () => {
  const row = run('rust', 'rs.run_tests', 5, 0, 1);
  row.presentation!.headline = 'Rust · vis-core';
  paint([row]);
  expect(screen.getByText('Rust')).toHaveClass('sr-only');
  expect(screen.getByText('vis-core')).toBeVisible();
});
