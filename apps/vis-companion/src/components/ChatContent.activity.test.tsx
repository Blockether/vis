// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { IterationTrace } from './ChatContent';
import { renderOpenSteps } from './trace-harness';
import type { ActivityProjection } from '../lib/activity';
import { reduceRunningTurnEvent, type RunningTurn } from '../lib/running-turn';
import type { SseEvent } from '../lib/types';

afterEach(cleanup);

const outcomes = ['succeeded', 'failed', 'cancelled'] as const;
type Outcome = (typeof outcomes)[number];

function snapshot(state: 'running' | Outcome, revision?: number): ActivityProjection {
  const running = state === 'running';
  const headline = running ? 'Checking suite' : `Suite ${state}`;
  return {
    ...(revision === undefined
      ? {}
      : {
          history: {
            id: '11111111-2222-3333-4444-555555555555',
            revision,
            total: 1,
            after: 0,
            next_after: null,
          },
        }),
    state,
    counts: { running: 0, succeeded: 0, failed: 0, cancelled: 0, [state]: 1 },
    rows: [
      {
        id: 'suite-call',
        sequence: 1,
        operation: 'suite',
        presenter: 'tests',
        signal: 'verification',
        state,
        summary: headline,
        ...(running ? {} : { duration_ms: 125, result_summary: `Final ${state} evidence` }),
        resources: [],
        evidence: [],
        presentation: {
          headline,
          summary: running ? 'Waiting for suite' : `Final ${state} summary`,
          content: running
            ? [{ type: 'progress', label: 'Suite progress' }]
            : [{ type: 'text', text: `Final ${state} evidence` }],
        },
      },
    ],
  };
}

function apply(turn: RunningTurn | null, value: Record<string, unknown>): RunningTurn {
  const next = reduceRunningTurnEvent(turn, value as unknown as SseEvent);
  if (!next) throw new Error('expected a running turn');
  return next;
}

// The digest and the expanded Activity can share a headline.
function activityPanel() {
  return within(screen.getByLabelText('Execution trace'));
}

function start(): RunningTurn {
  return apply(apply(null, { type: 'turn.started', turn_id: 'lifecycle-turn' }), {
    type: 'block.started',
    iteration: 1,
    form_index: 0,
    scope: 'python',
    code: "await bash('npm test')",
  });
}

function activityEvent(turn: RunningTurn, activity: ActivityProjection): RunningTurn {
  return apply(turn, { type: 'block.activity', iteration: 1, form_index: 0, activity });
}

function trace(turn: RunningTurn) {
  return (
    <IterationTrace
      iterations={turn.iterations}
      whole
      live={turn.status === 'running'}
    />
  );
}

it('keeps step icons at one size across the header and tabs', () => {
  const view = renderOpenSteps(<IterationTrace whole iterations={[{
    id: 'step', thinking: 'Testing the gateway.',
    forms: [{ source: 'check()', duration_ms: 100, error: { message: 'Failed' }, activity: snapshot('failed') }],
  }]} />);
  const digest = view.container.querySelector('[data-step-digest]')!;
  expect(digest.className).not.toContain('svg:first-child]:size-');
  expect(digest.querySelector('svg')).toHaveClass('size-3.5');
  expect(screen.getByRole('tab', { name: /Failures/ }).querySelector('.lucide-circle-x')).toBeInTheDocument();
  expect(digest.querySelector('.lucide-circle-x')).toHaveClass('size-3.5', 'text-err');
  expect(view.container.querySelector('[data-digest-row] .lucide-clock')).toHaveClass('size-3.5');
  for (const tab of screen.getAllByRole('tab')) {
    expect(tab.className).not.toContain('svg]:size-');
    expect(tab.querySelector('svg')).toHaveClass('size-3.5');
  }
});

it('drops empty tabs when a step loses its content', () => {
  const step = (filled: boolean) => {
    const activity = snapshot('failed');
    if (!filled) activity.rows = [];
    return <IterationTrace whole iterations={[{
      id: 'step',
      thinking: filled ? 'Checking the gateway.' : '  ',
      forms: [{
        source: filled ? 'check()' : ' ',
        stdout: filled ? 'details' : '\n',
        error: { message: 'Check failed' },
        activity,
      }],
    }]} />;
  };
  const view = renderOpenSteps(step(true));
  const tabs = () => screen.getAllByRole('tab').map((tab) => tab.textContent);
  expect(tabs()).toEqual(['Activity', 'Thinking', 'Output', 'Failures']);
  view.rerender(step(false));
  expect(tabs()).toEqual(['Failures']);
  expect(screen.getByRole('tab', { name: 'Failures', selected: true })).toBeVisible();
});

it.each(['Output', 'Thinking'])('shows %s without Activity until the first operation', (tab) => {
  const turn = start();
  if (tab === 'Thinking') turn.iterations[0].thinking = 'Checking the gateway.';
  const view = renderOpenSteps(trace(turn));
  expect(screen.queryByRole('tab', { name: 'Activity' })).toBeNull();
  expect(screen.getByRole('tab', { name: tab, selected: true })).toBeVisible();
  expect(screen.getByRole('tab', { name: 'Output' })).toBeVisible();
  view.rerender(trace(activityEvent(turn, snapshot('running'))));
  expect(screen.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
});

it.each(outcomes.flatMap((outcome) => [false, true].map((history) => ({ outcome, history }))))(
  'replaces running Activity with $outcome through live events (history: $history)',
  ({ outcome, history }) => {
    const running = activityEvent(start(), snapshot('running', history ? 1 : undefined));
    const view = renderOpenSteps(trace(running));
    expect(activityPanel().getByText('Checking suite')).toBeVisible();
    // Running work opens shut like every step; a press shows its live progress.
    expect(screen.queryByText('Suite progress · In progress')).toBeNull();
    fireEvent.click(activityPanel().getByRole('button', { name: /Checking suite/ }));
    expect(screen.getByText('Suite progress · In progress')).toBeVisible();
    expect(screen.getByLabelText('Running')).toBeVisible();

    const settled = activityEvent(running, snapshot(outcome, history ? 2 : undefined));
    view.rerender(trace(settled));
    expect(screen.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
    expect(document.querySelectorAll('[data-activity-row]')).toHaveLength(1);
    expect(screen.queryByText('Checking suite')).toBeNull();
    expect(screen.queryByText('Waiting for suite')).toBeNull();
    expect(screen.queryByText(/In progress/)).toBeNull();
    expect(screen.queryByLabelText('Running')).toBeNull();
    expect(screen.queryByRole('progressbar')).toBeNull();
    expect(activityPanel().getByText(`Suite ${outcome}`)).toBeVisible();
    expect(screen.getByText(`Final ${outcome} summary`)).toBeVisible();
    const row = activityPanel().getByRole('button', { name: new RegExp(`Suite ${outcome}`) });
    if (row.getAttribute('aria-expanded') !== 'true') fireEvent.click(row);
    expect(screen.getByText(`Final ${outcome} evidence`)).toBeVisible();
  },
);

it.each(
  outcomes.flatMap((outcome) => [false, true].map((determinate) => ({ outcome, determinate }))),
)(
  'settles retained progress after $outcome without inventing counts (determinate: $determinate)',
  ({ outcome, determinate }) => {
    const initial = snapshot('running');
    initial.rows[0].presentation!.content = [
      { type: 'progress', label: 'Suite progress', ...(determinate ? { value: 1, total: 3 } : {}) },
    ];
    const running = activityEvent(start(), initial);
    const view = renderOpenSteps(trace(running));
    fireEvent.click(activityPanel().getByRole('button', { name: /Checking suite/ }));
    expect(screen.getByRole('progressbar', { name: 'Suite progress' })).toBeVisible();

    // A terminal callback returning None retains authored presentation, not lifecycle state.
    const terminal = snapshot(outcome);
    terminal.rows[0].presentation = initial.rows[0].presentation;
    view.rerender(trace(activityEvent(running, terminal)));
    const row = activityPanel().getByRole('button', { name: /Checking suite/ });
    if (row.getAttribute('aria-expanded') !== 'true') fireEvent.click(row);
    expect(screen.queryByLabelText('Running')).toBeNull();
    expect(screen.queryByText(/In progress/)).toBeNull();
    expect(activityPanel().getByText('Checking suite')).toBeVisible();
    if (determinate) {
      expect(screen.getByText('Suite progress · 1 / 3')).toBeVisible();
      expect(screen.getByRole('progressbar').getAttribute('value')).toBe('1');
      expect(screen.getByRole('progressbar').getAttribute('max')).toBe('3');
    } else {
      expect(screen.getByText('Suite progress · Stopped')).toBeVisible();
      expect(screen.queryByRole('progressbar')).toBeNull();
    }
  },
);

it.each(outcomes)('does not resurrect running after a %s revision', (outcome) => {
  const running = activityEvent(start(), snapshot('running', 1));
  const settled = activityEvent(running, snapshot(outcome, 2));
  const view = renderOpenSteps(trace(settled));
  const replay = activityEvent(settled, snapshot('running', 1));
  view.rerender(trace(replay));
  expect(screen.queryByText('Checking suite')).toBeNull();
  expect(screen.queryByLabelText('Running')).toBeNull();
  expect(activityPanel().getByText(`Suite ${outcome}`)).toBeVisible();
  expect(replay).toBe(settled);
});

it('accepts a newer running invocation without reopening an already settled operation', () => {
  const settled = activityEvent(start(), snapshot('succeeded', 2));
  const next = snapshot('running', 3);
  next.rows[0].id = 'next-suite-call';
  next.rows[0].sequence = 2;
  next.rows.unshift(snapshot('succeeded').rows[0]);
  next.history!.total = 2;
  next.counts.succeeded = 1;
  const updated = activityEvent(settled, next);
  expect(updated.iterations[0].forms?.[0].activity).toEqual(next);
});

// Regression: appending work to one trace group must retain every observation and mutation.
it.each(['same form', 'next form', 'next iteration'] as const)(
  'keeps Activity and counters when calls arrive in the %s',
  (target) => {
    const first = snapshot('succeeded', 1);
    first.rows[0] = {
      ...first.rows[0],
      id: 'list-call',
      operation: 'ls',
      presenter: 'observation',
      signal: 'observation',
      summary: 'List files',
      presentation: { headline: 'List files', summary: '2 files', content: [] },
    };
    let turn = activityEvent(start(), first);
    const view = renderOpenSteps(trace(turn));
    expect(screen.getByRole('button', { name: /Collapse steps:.*1 observation/ })).toBeVisible();

    const next = snapshot('succeeded', 2);
    next.rows = [
      {
        ...first.rows[0],
        id: 'read-call',
        operation: 'cat',
        summary: 'Read file',
        presentation: { headline: 'Read file', summary: '12 lines', content: [] },
      },
      {
        ...first.rows[0],
        id: 'patch-call',
        operation: 'patch',
        presenter: 'patch',
        signal: 'mutation',
        summary: 'Patch file',
        presentation: { headline: 'Patch file', summary: '1 edit', content: [] },
      },
    ];
    if (target === 'same form') {
      next.rows.unshift(first.rows[0]);
    } else {
      next.history!.id = '22222222-3333-4444-5555-666666666666';
      turn = apply(turn, {
        type: 'block.started',
        iteration: target === 'next iteration' ? 2 : 1,
        run: { head: 1, kind: 'steps' },
        form_index: target === 'next form' ? 1 : 0,
        scope: 'python',
        code: 'patch_file()',
      });
    }
    next.rows = next.rows.map((row, index) => ({ ...row, sequence: index + 1 }));
    next.counts.succeeded = next.rows.length;
    next.history!.total = next.rows.length;
    turn = apply(turn, {
      type: 'block.activity',
      iteration: target === 'next iteration' ? 2 : 1,
      run: { head: 1, kind: 'steps' },
      form_index: target === 'next form' ? 1 : 0,
      activity: next,
    });
    view.rerender(trace(turn));

    expect(screen.getByRole('button', { name: /Collapse steps:.*2 observations/ })).toBeVisible();
    expect(screen.getByRole('button', { name: /Collapse steps:.*1 mutation/ })).toBeVisible();
    // Regression, user screenshot: the band under the digest repeated its counts.
    const band = screen.getByRole('tab', { name: 'Activity' });
    expect(band).toHaveTextContent(/^Activity$/);
    const rows = Array.from(document.querySelectorAll('[data-activity-row]'));
    expect(rows).toHaveLength(3);
    expect(rows.map((row) => row.textContent)).toEqual(
      expect.arrayContaining([
        expect.stringContaining('List files'),
        expect.stringContaining('Read file'),
        expect.stringContaining('Patch file'),
      ]),
    );
    rows.forEach((row) => expect(row).toBeVisible());
  },
);

// Regression, user screenshot: a failed step's Activity band still counted `1 running`,
// because the last snapshot on the form predated the engine's settlement.
it.each([
  {
    name: 'a failed form of a live turn',
    status: 'running',
    form: { error: 'boom', duration_ms: 42 },
    outcome: 'failed',
  },
  {
    name: 'an interrupted form',
    status: 'running',
    form: { error: { type: 'vis/interrupted' } },
    outcome: 'cancelled',
  },
  { name: 'an unfinished form of an ended turn', status: 'failed', form: {}, outcome: 'cancelled' },
] as const)('counts no running work in $name', ({ status, form, outcome }) => {
  const running = activityEvent(start(), snapshot('running'));
  const [iteration] = running.iterations;
  const ended: RunningTurn = {
    ...running,
    status,
    iterations: [{ ...iteration, forms: [{ ...iteration.forms![0], ...form }] }],
  };
  render(trace(ended));

  // A counter splits its word for the phone (`1 fail` + `ed`), so match the whole counter.
  const counter = (text: string) => (_: string, node: Element | null) => node?.textContent === text;
  expect(screen.queryByText(counter('1 running'))).toBeNull();
  expect(screen.getByText(counter(`1 ${outcome}`))).toBeVisible();
  expect(screen.queryByLabelText('Running')).toBeNull();
});

it('counts the time of a running step before its result arrives', () => {
  vi.useFakeTimers({ now: 1_765_000_000_000 });
  try {
    const turn = apply(start(), {
      type: 'block.started', iteration: 1, form_index: 0, started_at: Date.now(),
    });
    const view = render(trace(turn));
    const time = () => view.container.querySelector('[data-digest-row] time');
    expect(time()).toBeNull();
    act(() => { vi.advanceTimersByTime(65_000); });
    expect(time()).toHaveTextContent('1m 5s');
    view.rerender(trace(apply(turn, {
      type: 'block.output', iteration: 1, form_index: 0, duration_ms: 65_400, stdout: 'done',
    })));
    act(() => { vi.advanceTimersByTime(10_000); });
    expect(time()).toHaveTextContent('1m 5s');
  } finally {
    vi.useRealTimers();
  }
});

it('counts concurrent calls in the digest and leaves only the circle for one', () => {
  const parallel = snapshot('running');
  parallel.rows.push({ ...parallel.rows[0], id: 'other', sequence: 2 });
  parallel.counts.running = 2;
  const turn = start();
  const view = render(trace(activityEvent(turn, parallel)));
  const digest = screen.getByRole('button', { name: /Expand steps.*2 running/ });
  expect(within(digest).getByText('2', { selector: '[data-running-count]' })).toBeVisible();
  view.rerender(trace(activityEvent(turn, snapshot('running'))));
  expect(digest.querySelector('[data-running-count]')).toBeNull();
  expect(digest.querySelector('svg.animate-spin')).toBeVisible();
});
