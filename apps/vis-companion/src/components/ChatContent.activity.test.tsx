// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { StepTrace } from './ChatContent';
import { renderOpenSteps } from './trace-harness';
import type { ActivityProjection, Step, StepBlock } from '../lib/wire.generated';
import { storySteps } from '../dev/story-steps';

afterEach(cleanup);

const outcomes = ['succeeded', 'failed', 'cancelled'] as const;
type Outcome = (typeof outcomes)[number];

function snapshot(state: 'running' | Outcome): ActivityProjection {
  const running = state === 'running';
  const headline = running ? 'Checking suite' : `Suite ${state}`;
  return {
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

type Turn = { status: string; steps: Step[] };

// The digest and the expanded Activity can share a headline.
function activityPanel() {
  return within(screen.getByLabelText('Execution trace'));
}

/** A running turn with one running block. */
function start(): Turn {
  return {
    status: 'running',
    steps: storySteps([
      { status: 'running', blocks: [{ status: 'running', scope: 'python', code: "await bash('npm test')" }] },
    ]),
  };
}

/** The turn with new fields on its first block, as `block.updated` gives them. */
function withBlock(turn: Turn, fields: Partial<StepBlock>): Turn {
  const [step, ...rest] = turn.steps;
  const [block, ...blocks] = step.blocks;
  return { ...turn, steps: [{ ...step, blocks: [{ ...block, ...fields }, ...blocks] }, ...rest] };
}

const activityEvent = (turn: Turn, activity: ActivityProjection): Turn => withBlock(turn, { activity });

function trace(turn: Turn) {
  return (
    <StepTrace
      steps={turn.steps}
      whole
      live={turn.status === 'running'}
    />
  );
}

it('drops empty tabs when a step loses its content', () => {
  const step = (filled: boolean) => {
    const activity = snapshot('failed');
    if (!filled) activity.rows = [];
    return <StepTrace whole steps={storySteps([{
      id: 'step',
      thinking: filled ? 'Checking the gateway.' : '  ',
      blocks: [{ status: 'failed',
        code: filled ? 'check()' : ' ',
        stdout: filled ? 'details' : '\n',
        error: 'Check failed',
        activity,
      }],
    }])} />;
  };
  const view = renderOpenSteps(step(true));
  const tabs = () => screen.getAllByRole('tab').map((tab) => tab.textContent);
  expect(tabs()).toEqual(['Activity', 'Thinking', 'Code']);
  view.rerender(step(false));
  expect(tabs()).toEqual(['Code']);
  expect(screen.getByText('Check failed')).toBeVisible();
});

it.each(['Code', 'Thinking'])('shows %s without Activity until the first operation', (tab) => {
  const turn = start();
  if (tab === 'Thinking') turn.steps[0].thinking = 'Checking the gateway.';
  const view = renderOpenSteps(trace(turn));
  expect(screen.queryByRole('tab', { name: 'Activity' })).toBeNull();
  expect(screen.getByRole('tab', { name: tab, selected: true })).toBeVisible();
  expect(screen.getByRole('tab', { name: 'Code' })).toBeVisible();
  view.rerender(trace(activityEvent(turn, snapshot('running'))));
  expect(screen.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
});

it.each(outcomes)(
  'replaces running Activity with %s through live events',
  (outcome) => {
    const running = activityEvent(start(), snapshot('running'));
    const view = renderOpenSteps(trace(running));
    expect(activityPanel().getByText('Checking suite')).toBeVisible();
    // Running work opens shut like every step; a press shows its live progress.
    expect(screen.queryByText('Suite progress · In progress')).toBeNull();
    fireEvent.click(activityPanel().getByRole('button', { name: /Checking suite/ }));
    expect(screen.getByText('Suite progress · In progress')).toBeVisible();
    expect(screen.getByLabelText('Running')).toBeVisible();

    const settled = activityEvent(running, snapshot(outcome));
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

it.each([{ outcome: 'succeeded', determinate: true }, { outcome: 'cancelled', determinate: false }] as const)(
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

// Regression: appending work to one trace group must retain every observation and mutation.
it.each(['same form', 'next form', 'next iteration'] as const)(
  'keeps Activity and counters when calls arrive in the %s',
  (target) => {
    const first = snapshot('succeeded');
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

    const next = snapshot('succeeded');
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
      const added = { status: 'running' as const, scope: 'python', code: 'patch_file()' };
      const [step] = turn.steps;
      turn = {
        ...turn,
        steps: storySteps(
          target === 'next iteration'
            ? [
                { ...step, run: { head: 1, kind: 'steps' } },
                { status: 'running', run: { head: 1, kind: 'steps' }, blocks: [added] },
              ]
            : [{ ...step, blocks: [...step.blocks, { ...added, id: 'step-1:1', index: 1 }] }],
        ),
      };
      view.rerender(trace(turn));
      expect(activityPanel().getByText('List files')).toBeVisible();
      expect(activityPanel().getByLabelText('Running')).toBeVisible();
      fireEvent.click(screen.getByRole('tab', { name: 'Code' }));
      expect([...document.querySelectorAll('[data-code-body]')].at(-1)).toHaveTextContent('patch_file()');
      fireEvent.click(screen.getByRole('tab', { name: 'Activity' }));
    }
    next.rows = next.rows.map((row, index) => ({ ...row, sequence: index + 1 }));
    next.counts.succeeded = next.rows.length;
    if (target === 'same form') turn = activityEvent(turn, next);
    else {
      const at = target === 'next iteration' ? 1 : 0;
      turn = {
        ...turn,
        steps: turn.steps.map((step, index) => index !== at ? step : {
          ...step,
          blocks: step.blocks.map((block) =>
            block.code === 'patch_file()' ? { ...block, activity: next } : block),
        }),
      };
    }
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
// because the last snapshot on the block predated the engine's settlement.
it.each([
  {
    name: 'a failed block of a live turn',
    status: 'running',
    block: { status: 'failed', error: 'boom', duration_ms: 42 },
    outcome: 'failed',
  },
  { name: 'an interrupted block', status: 'running', block: { status: 'interrupted' }, outcome: 'interrupted' },
  { name: 'a cancelled block of an ended turn', status: 'failed', block: { status: 'cancelled' }, outcome: 'cancelled' },
] as const)('counts no running work in $name', ({ status, block, outcome }) => {
  const ended = withBlock(activityEvent(start(), snapshot('running')), block);
  render(trace({ ...ended, status }));

  // A counter splits its word for the phone (`1 fail` + `ed`), so match the whole counter.
  const counter = (text: string) => (_: string, node: Element | null) => node?.textContent === text;
  expect(screen.queryByText(counter('1 running'))).toBeNull();
  expect(screen.getByText(counter(`1 ${outcome}`))).toBeVisible();
  expect(screen.queryByLabelText('Running')).toBeNull();
});

it('shows a started block until its first operation takes over', () => {
  const turn = start();
  const view = renderOpenSteps(trace(turn));
  const spinners = () => view.container.querySelectorAll('svg.animate-spin');
  expect(activityPanel().getByLabelText('Running')).not.toBeVisible();
  expect(screen.getByText('1 running')).toHaveClass('sr-only');
  expect(activityPanel().queryByText('Running')).toBeNull();
  expect(spinners()).toHaveLength(1);
  view.rerender(trace(activityEvent(turn, snapshot('running'))));
  expect(activityPanel().getByText('Checking suite')).toBeVisible();
  expect(activityPanel().getByLabelText('Running')).toBeVisible();
  expect(spinners()).toHaveLength(1);
  view.rerender(trace(withBlock(turn, { status: 'done', activity: snapshot('succeeded') })));
  expect(spinners()).toHaveLength(0);
});

it('counts the time of a running step before its result arrives', () => {
  vi.useFakeTimers({ now: 1_765_000_000_000 });
  try {
    const turn = withBlock(start(), { started_at: Date.now() });
    const view = render(trace(turn));
    const time = () => view.container.querySelector('[data-digest-row] time');
    expect(time()).toBeNull();
    act(() => { vi.advanceTimersByTime(65_000); });
    expect(time()).toHaveTextContent('1m 5s');
    view.rerender(trace(withBlock(turn, { status: 'done', duration_ms: 65_400, stdout: 'done' })));
    act(() => { vi.advanceTimersByTime(10_000); });
    expect(time()).toHaveTextContent('1m 5s');
  } finally {
    vi.useRealTimers();
  }
});

// User report: the digest has no spinner, the shimmer of its title shows the running work.
it('names concurrent calls in the digest without a running mark', () => {
  const parallel = snapshot('running');
  parallel.rows.push({ ...parallel.rows[0], id: 'other', sequence: 2 });
  parallel.counts.running = 2;
  render(trace(activityEvent(start(), parallel)));
  const digest = screen.getByRole('button', { name: /Expand steps.*2 running/ });
  expect(digest.querySelector('svg.animate-spin, [data-running-count]')).toBeNull();
  expect(digest.querySelector('.shimmer-text')).toBeVisible();
});

it('opens Thinking in a tab before the first tool call has code or Activity', () => {
  const turn = start();
  const thinking = 'Checking the gateway.';
  turn.steps[0].thinking = thinking;
  const preparing = withBlock(turn, { code: '' });
  const view = renderOpenSteps(trace(preparing));
  expect(screen.getAllByRole('tab')).toHaveLength(1);
  expect(screen.getByRole('tab', { name: 'Thinking', selected: true })).toBeVisible();
  expect(screen.getByText(thinking, { selector: 'p' })).toBeVisible();
  view.rerender(trace(activityEvent(turn, snapshot('running'))));
  expect(screen.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
  fireEvent.click(screen.getByRole('tab', { name: 'Thinking' }));
  expect(screen.getByText(thinking, { selector: 'p' })).toBeVisible();
});

it.each([
  ['cat', 'Reading', 'docs/dev/COMPANION.md', 'Read docs/dev/COMPANION.md', ['docs/dev/COMPANION.md']],
  ['ls', 'Listed', 'apps/vis-companion/src', 'List apps/vis-companion/src', ['apps/vis-companion/src']],
  ['patch', 'Edited', 'src/main.ts', 'Patch src/main.ts', ['src/main.ts']],
  ['grep', 'Searched', String.raw`\bpaths\b|Resource`, 'Search paths, Resource', ['paths', 'Resource']],
  ['grep', 'Searched', '(function|class) Foo', 'Search Definitions of Foo', ['Foo']],
  ['grep', 'Searched', String.raw`\d+`, 'Search Pattern in files', []],
] as const)('renders only the targets of %s %s %s as digest code', (operation, headline, object, title, names) => {
  const activity = snapshot('succeeded');
  activity.rows[0] = {
    ...activity.rows[0], operation, presenter: 'observation', signal: 'observation',
    presentation: undefined, fallback: { headline, object },
  };
  render(trace(activityEvent(start(), activity)));
  const digest = document.querySelector('[data-step-digest]')!;
  expect(digest).toHaveAttribute('title', title);
  expect(digest.firstElementChild?.textContent).toBe(title);
  expect(digest.querySelector('strong')).toBeNull();
  expect([...digest.querySelectorAll('code')].map(node => node.textContent)).toEqual(names);
});
