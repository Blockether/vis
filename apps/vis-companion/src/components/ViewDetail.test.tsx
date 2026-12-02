// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { SHARED_CODE_PROJECTION, SHARED_DETAIL_PROJECTION, SHARED_DETAIL_VIEW } from '../dev/rich-activity';
import { activityProjectionFromWire } from '../lib/activity';
import { applyLivePatch, liveViewFromWire } from '../lib/live-view';
import { ActivityPanel } from './ActivityPanel';
import { LiveViewPanel } from './LiveView';
import { validCodeLines } from '../lib/view-detail';
import { CompareGrid, NumberedCode, TallyBar } from './ViewDetail';

afterEach(cleanup);

it('keeps tally shares, zero counts and the unfilled part of the track separate', () => {
  const segments = [
    { label: 'passed', count: 37, tone: 'ok' },
    { label: 'failed', count: 1, tone: 'error' },
    { label: 'skipped', count: 0, tone: 'idle' },
  ] as const;
  const { container, rerender } = render(<TallyBar segments={[...segments]} total={120} />);
  const track = container.querySelector<HTMLElement>('[data-tally-track]')!;
  expect(track.style.gridTemplateColumns).toEqual('minmax(1px, 37fr) minmax(1px, 1fr) minmax(0px, 82fr)');
  expect(track.querySelector('[data-tally-remainder]')).not.toBeNull();
  expect([...track.querySelectorAll('[data-tally-segment]')].map((item) => item.getAttribute('data-tally-segment'))).toEqual(['passed', 'failed']);
  expect(screen.getByText('38 / 120')).toBeVisible();
  expect(screen.getByText('37')).toHaveClass('text-ok');
  expect(screen.getByText('1')).toHaveClass('text-err');
  expect(screen.queryByText('skipped')).toBeNull();

  rerender(<TallyBar segments={segments.map((segment) => ({ ...segment, count: 0 }))} />);
  expect(track.children).toHaveLength(0);
  expect(screen.getByText('passed')).toHaveTextContent('0 passed');
  expect(screen.queryByText('failed')).toBeNull();
});

it('tints comparison values by tone and keeps multiple lines and syntax', () => {
  const { container } = render(<CompareGrid rows={[
    { label: 'form', text: 'print(1)\nprint(2)', language: 'python' },
    { label: 'expected', text: '42', tone: 'ok' },
    { label: 'actual', text: 'nil', tone: 'error' },
    { label: 'note', text: 'unstable', tone: 'warn' },
    { label: 'run', text: 'queued', tone: 'running' },
  ]} />);
  const values = [...container.querySelectorAll('dd')];
  expect(values[0].textContent).toBe('print(1)\nprint(2)');
  expect(values[0].querySelector('.text-code-syntax-number')).not.toBeNull();
  expect(values[0]).toHaveClass('whitespace-pre-wrap');
  expect(values[1]).toHaveClass('bg-ok/10');
  expect(values[2]).toHaveClass('bg-err-surface');
  expect(values[3]).toHaveClass('bg-warn-surface');
  expect(values[4].className).not.toContain('bg-');
});

it('counts and marks source lines without putting the gutter in the code', () => {
  const { container, rerender } = render(<NumberedCode text={'before\ncheck\nafter'} start_line={99} marks={[100]} />);
  const numbers = [...container.querySelectorAll('[data-code-number]')];
  expect(numbers.map((node) => node.textContent)).toEqual(['99', '100', '101']);
  for (const number of numbers) expect(number).toHaveClass('text-right', 'select-none');
  expect(numbers[0]).not.toHaveClass('text-err');
  expect(numbers[1]).toHaveClass('text-err');
  expect(container.querySelector('[data-code-mark="100"]')).toHaveClass('bg-err-surface');
  rerender(<NumberedCode text={'10  before\n11  check'} marks={[2]} />);
  expect(container.querySelector('[data-code-number]')).toBeNull();
  expect(container.querySelector('[data-code-mark="2"]')).toHaveTextContent('11 check');
});

it('puts a quiet trail before a regular-weight headline on a section and a presentation', () => {
  const activity = activityProjectionFromWire(structuredClone(SHARED_DETAIL_PROJECTION))!;
  activity.rows[0].presentation!.trail = ['runtime'];
  const { container } = render(<ActivityPanel activity={activity} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(screen.getByRole('button', { name: /runtime ›\s*Run Clojure tests/ }));
  const trails = [...container.querySelectorAll('[data-activity-trail]')];
  expect(trails.map((node) => node.textContent?.trim())).toEqual(['runtime ›', 'runtime › run-turn! ›']);
  for (const node of trails) {
    expect(node).toHaveClass('text-dialog-hint', 'truncate');
    expect(node.parentElement).toHaveClass('font-normal');
    expect(node.nextElementSibling).toHaveClass('shrink-0');
  }
  expect(trails[1].nextElementSibling).toHaveTextContent('restores its committed files');
});

it('uses identical component DOM in Activity and Live View for the same wire blocks', () => {
  const activity = activityProjectionFromWire(structuredClone(SHARED_DETAIL_PROJECTION))!;
  const lint = activityProjectionFromWire(structuredClone(SHARED_CODE_PROJECTION))!;
  activity.rows.push({ ...lint.rows[0], sequence: 2 });
  const { container } = render(<>
    <ActivityPanel activity={activity} />
    <LiveViewPanel view={SHARED_DETAIL_VIEW} isSettled />
  </>);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  fireEvent.click(screen.getByRole('button', { name: /Run Clojure tests/ }));
  fireEvent.click(screen.getByRole('button', { name: /Lint Clojure/ }));
  const axis = container.querySelector<HTMLElement>('[data-activity-axis]')!;
  fireEvent.click(within(axis).getByRole('button', { name: /restores its committed files/ }));
  fireEvent.click(within(axis).getByRole('button', { name: /unused binding sid/ }));
  for (const detail of ['tally', 'compare', 'steps', 'badges', 'code']) {
    const nodes = [...container.querySelectorAll(`[data-view-${detail}]`)];
    expect(nodes).toHaveLength(2);
    expect(nodes[0].outerHTML).toBe(nodes[1].outerHTML);
  }
});

it('keeps bounded tally, compare and code details through live updates', () => {
  const view = liveViewFromWire({ id: 'updates', title: 'Updates', nodes: [
    { id: 'tally', type: 'tally', total: 3, segments: [{ label: 'passed', count: 1, tone: 'ok' }] },
    { id: 'compare', type: 'compare', rows: [{ label: 'actual', text: '1' }] },
    { id: 'code', type: 'code', text: 'a\nb' },
  ] })!;
  const received = applyLivePatch(view, { patch: { seq: 1, ops: [
    { op: 'set', node_id: 'tally', segments: [{ label: 'passed', count: 2, tone: 'ok' }] },
    { op: 'set', node_id: 'compare', rows: [{ label: 'actual', text: '2', tone: 'error' }] },
    { op: 'set', node_id: 'code', start_line: 8, marks: [9] },
  ] } });
  expect(received.nodes).toMatchObject([
    { type: 'tally', total: 3, segments: [{ count: 2 }] },
    { type: 'compare', rows: [{ text: '2', tone: 'error' }] },
    { type: 'code', start_line: 8, marks: [9] },
  ]);
  expect(applyLivePatch(received, { patch: { seq: 2, ops: [
    { op: 'set', node_id: 'tally', total: 1 },
    { op: 'set', node_id: 'compare', rows: [] },
    { op: 'set', node_id: 'code', marks: [9, 9] },
  ] } }).nodes).toEqual(received.nodes);
});

it('refuses a code mark that is not a line of the code, as the engine does', () => {
  expect(validCodeLines({ text: 'a\nb', start_line: 10, marks: [10, 11] })).toBe(true);
  expect(validCodeLines({ text: 'a\nb', start_line: 10, marks: [12] })).toBe(false);
  expect(validCodeLines({ text: 'a\nb', start_line: 10, marks: [9] })).toBe(false);
  expect(validCodeLines({ text: 'a', marks: [1] })).toBe(true);
  expect(validCodeLines({ text: 'a', marks: [2] })).toBe(false);
});

it('shows the first tally before disclosure and retains only later tallies inside it', () => {
  const activity = activityProjectionFromWire(structuredClone(SHARED_DETAIL_PROJECTION))!;
  activity.rows[0].presentation!.content.push({
    type: 'tally', segments: [{ label: 'retried', count: 1, tone: 'warn' }],
  });
  const { container } = render(<ActivityPanel activity={activity} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  const toggle = screen.getByRole('button', { name: /Run Clojure tests/, expanded: false });
  expect(screen.getByText('42 / 44')).toBeVisible();
  expect(screen.queryByText(/retried/)).not.toBeInTheDocument();
  fireEvent.click(toggle);
  expect(screen.getAllByText('42 / 44')).toHaveLength(1);
  expect(screen.getByText(/retried/)).toBeVisible();
  expect(container.querySelectorAll('[data-view-tally]')).toHaveLength(2);
});

it('lets long rich titles wrap and says the counts once, in the tally', () => {
  const activity = activityProjectionFromWire(structuredClone(SHARED_DETAIL_PROJECTION))!;
  const row = activity.rows[0];
  row.duration_ms = 14825;
  row.presentation!.aside = 'Lazytest';
  render(<ActivityPanel activity={activity} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  const headline = screen.getByText('Run Clojure tests');
  const heading = screen.getByRole('heading', { name: /Run Clojure tests/ });
  expect(headline).not.toHaveClass('truncate');
  expect(headline).toHaveClass('[overflow-wrap:anywhere]');
  // Regression, user report: the summary repeated the counts of the tally under it.
  expect(heading).not.toHaveTextContent('1 failed');
  expect(screen.queryByText('1 failed, 41 passed')).not.toBeInTheDocument();
  expect(screen.getByText('42 / 44')).toBeVisible();
});

it('caps the shared compare label track and wraps complete labels inside it', () => {
  const { container } = render(<CompareGrid rows={[
    { label: 'expected', text: '1' },
    { label: 'only in second argument', text: '2' },
  ]} />);
  const grid = container.querySelector('[data-view-compare]');
  expect(grid).toHaveClass('grid-cols-[fit-content(min(30%,6rem))_minmax(0,1fr)]');
  const labels = grid!.querySelectorAll('dt');
  expect(labels).toHaveLength(2);
  expect(labels[1]).toHaveTextContent('only in second argument');
  expect(labels[1]).toHaveClass('[overflow-wrap:anywhere]');
});

it('does not add a disclosure when the tally is the only content', () => {
  const activity = activityProjectionFromWire(structuredClone(SHARED_DETAIL_PROJECTION))!;
  const presentation = activity.rows[0].presentation!;
  presentation.content = presentation.content.filter((block) => block.type === 'tally');
  presentation.sections = [];
  render(<ActivityPanel activity={activity} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(screen.getByRole('heading', { name: /Run Clojure tests/ })).toBeVisible();
  expect(screen.queryByRole('button', { name: /Run Clojure tests/ })).not.toBeInTheDocument();
  expect(screen.getByText('42 / 44')).toBeVisible();
});
