// @vitest-environment jsdom
// Activity is a FIELD of the form that produced it, so every case here hands the
// axis the engine's own bounded snapshot — the fixture the host projects — and
// reads the document that landed. Nothing here opens, patches or closes a view:
// that is the Live View rail, and it is a different file for that reason.
import { cleanup, fireEvent, render, screen, within } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';
import { ActivityPanel, ActivityTally } from './ActivityPanel';
import { activityCostParts, activityStatePart } from './activity-parts';
import activityFixture from '../../../../contract/fixtures/activity.json';
import argumentCases from '../../../../contract/fixtures/activity-arguments.json';
import { ACTIVITY_LONG_RUNNING, ACTIVITY_TREE_CHANGES } from '../dev/story-data';
import * as storyData from '../dev/story-data';
import { SessionRootsContext } from '../lib/session-roots';
import { activityProjectionFromWire, type ActivityProjection } from '../lib/activity';

afterEach(cleanup);

// Regression from session 8c5ed98b-851a-4e65-91c1-14fbdc04f1eb: a fast Bash call
// finishes before wait; the shared projection reconciles its output into ONE receipt.
// One handle is one command: its summary carries the exit code, its output opens on request.
it('shows legacy Bash activity as one row with its exit code in the summary', () => {
  const activity = activityProjection();
  const command = 'git status --short --branch';
  // Saved projections used bash-handle resources and _bash_wait polls.
  const handle = [{ type: 'bash-handle', id: 'git' }];
  const outputSection = {
    headline: 'Output',
    summary: '1 line',
    content: [{ type: 'code' as const, text: '## main...origin/main' }],
  };
  const spawn = {
    ...activity.rows[0],
    id: 'spawn',
    sequence: 1,
    operation: 'bash',
    presenter: 'shell' as const,
    state: 'succeeded' as const,
    summary: `${command} · exit 0`,
    resources: handle,
    presentation: { headline: 'Command finished', summary: `${command} · exit 0`, content: [] },
  };
  const wait = {
    ...spawn,
    id: 'wait',
    sequence: 2,
    operation: '_bash_wait',
    presentation: { ...spawn.presentation, sections: [outputSection] },
  };
  activity.rows = [
    { ...wait, id: 'group-spawn', operation: 'bash', handle_id: 'git', children: [spawn, wait] },
  ];
  activity.counts = { running: 0, succeeded: 2, failed: 0, cancelled: 0 };
  paintActivity({ activity });
  expect(screen.queryByText('## main...origin/main')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /Command finished.*git status.*exit 0/ }));
  expect(document.querySelector('[data-activity-children]')).toBeNull();
  expect(screen.queryByText(/Exit code/)).toBeNull();
  // The output section starts shut: its head line shows, its text waits for a press.
  expect(screen.queryByText('## main...origin/main')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /^Output/ }));
  expect(screen.getByText('## main...origin/main')).toBeVisible();

  // A running spawn stays in the data, but it never shows as a second command.
  cleanup();
  activity.rows[0].children = [
    { ...spawn, presentation: { ...spawn.presentation, headline: 'Running command' } },
    wait,
  ];
  paintActivity({ activity });
  fireEvent.click(screen.getByRole('button', { name: /Command finished.*git status/ }));
  expect(document.querySelector('[data-activity-children]')).toBeNull();
  expect(screen.queryByText('Running command')).toBeNull();
  expect(screen.getAllByText(/Command finished/)).toHaveLength(1);
});

it.each(['grep', 'rg', 'ripgrep', 'find'])('shows the %s command as typed', (tool) => {
  const activity = activityProjection();
  const command = `${tool} -i MixedCase src`;
  activity.rows = [{
    ...activity.rows[0], operation: 'bash', presenter: 'shell', summary: command,
    presentation: {
      headline: command, summary: '',
      content: [{ type: 'terminal', command: [command], lines: [] }],
    },
  }];
  paintActivity({ activity });
  const head = screen.getByRole('button', { name: new RegExp(tool + ' -i MixedCase') });
  fireEvent.click(head);
  expect(screen.getByRole('group', { name: 'Terminal' })).toHaveTextContent(command);
});

it('shows the original commands and arguments inside a Shell group', () => {
  const activity = activityProjection();
  const commands = [
    ['ps -p 123 -o pid,command', '&& ps -p 456 -o pid,command | head -5'],
    ['curl -sS https://example.test/ServiceA/health?verbose=true', '|| true'],
    ['cd ~/vis && git diff -- Cargo.lock | wc -l'],
    ['git diff -- MixedCase.ts'],
  ];
  activity.rows = commands.map((command, index) => ({
    ...activity.rows[0], id: `shell-${index}`, operation: 'bash', presenter: 'shell',
    state: 'succeeded', summary: command.join(' '), duration_ms: [335, 1300, 136000, 78][index],
    presentation: {
      headline: command.join(' '), summary: '',
      content: [{ type: 'terminal', command, lines: [] }],
    },
  }));
  paintActivity({ activity });
  fireEvent.click(screen.getByRole('button', { name: /Shell ×4/ }));
  for (const command of commands) {
    const label = screen.getByText(command.join(' '));
    expect(label).toBeVisible();
    expect(label.closest('button')).toHaveClass('grid-cols-[minmax(0,1fr)_auto_6em]');
  }
});

it('keeps chained shell commands short, with one rail and a clock before the time', () => {
  const activity = activityProjection();
  const command = [
    'cd ~/vis && gh run cancel 50395172722 -R Blockether/vis 2>&1 | tail -1;',
    'git tag -f -m "release; git diff && echo" v1.10.0 ' + 'a'.repeat(40),
    '&& git push -f origin refs/tags/v1.10.0; gh run list',
  ].join(' ');
  activity.rows = [{
    ...activity.rows[0], id: 'release', operation: 'bash', presenter: 'shell', state: 'succeeded',
    summary: command, duration_ms: 50500,
    presentation: {
      headline: command, summary: '',
      content: [{ type: 'terminal', command: [command], lines: [{ text: 'Cancelled', stream: 'stdout' }] }],
    },
  }];
  activity.counts = { running: 0, succeeded: 1, failed: 0, cancelled: 0 };
  paintActivity({ activity });
  // The head is the command itself. Only the width cuts it.
  const head = screen.getByRole('button', { name: /gh run cancel/ });
  expect(within(head).getByTitle(command)).toHaveTextContent(command, { normalizeWhitespace: false });
  expect(within(head).getByTitle(command)).toHaveClass('truncate');
  const time = within(head).getByLabelText('Duration 50.5s');
  expect(time.firstElementChild).toHaveClass('lucide-clock');
  fireEvent.click(head);
  const terminal = screen.getByRole('group', { name: 'Terminal' });
  expect(terminal).not.toHaveClass('border-l');
  expect(terminal.closest('[data-activity-chronology]')).toHaveClass('before:border-l');
  expect(within(terminal).getByText('Cancelled')).toBeVisible();
  expect(terminal.querySelector('details')).toBeNull();
  expect(within(terminal).getByText(command)).toBeVisible();
});

// A terminal block shows the command by stage and its output, stderr apart. The head
// carries the outcome after an arrow and the working directory as an aside.
it('paints a Bash terminal block with its outcome, aside and live tail', () => {
  const activity = activityProjection();
  const terminal = {
    type: 'terminal' as const,
    command: ['npm test', '&& npm run lint'],
    lines: [
      { text: 'one', stream: 'stdout' as const },
      { text: 'two', stream: 'stdout' as const },
      { text: 'warning: slow', stream: 'stderr' as const },
      { text: '41 passed', stream: 'stdout' as const },
    ],
    omitted_lines: 3,
    exit: 0,
  };
  const row = {
    ...activity.rows[0],
    id: 'terminal',
    operation: 'bash',
    presenter: 'shell' as const,
    state: 'succeeded' as const,
    summary: 'npm test && npm run lint',
    presentation: {
      headline: 'npm test && npm run lint',
      summary: '',
      outcome: '41 passed',
      aside: '~/vis · exit 0',
      content: [terminal],
    },
  };
  activity.rows = [row];
  activity.counts = { running: 0, succeeded: 1, failed: 0, cancelled: 0 };
  paintActivity({ activity });
  expect(document.querySelector('[data-activity-outcome]')).toHaveTextContent('41 passed');
  expect(document.querySelector('[data-activity-aside]')).toHaveTextContent('~/vis · exit 0');
  expect(document.querySelector('[data-activity-terminal]')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /npm test && npm run lint/ }));
  const block = screen.getByRole('group', { name: 'Terminal' });
  // A phone hides the aside in the head line, so the open step repeats it first.
  expect(document.querySelector('[data-activity-aside-body]')).toHaveTextContent('~/vis · exit 0');
  expect(within(block).getByText('41 passed')).toBeVisible();
  expect(within(block).getByText('npm test')).toBeVisible();
  expect(within(block).getByText('Output')).toHaveClass('border-t');
  const stages = block.querySelectorAll('[data-terminal-stage]');
  expect(stages[0]).toBeVisible();
  expect([...stages].map((stage) => stage.textContent)).toEqual(['$ npm test', '&& npm run lint']);
  expect(within(block).getByText('… 3 earlier lines')).toBeVisible();
  expect(within(block).getByText('warning: slow')).toHaveAttribute(
    'data-terminal-stream',
    'stderr',
  );

  // A closed running step shows the last output lines under its head, without the command.
  cleanup();
  activity.rows = [{ ...row, state: 'running' as const }];
  activity.counts = { running: 1, succeeded: 0, failed: 0, cancelled: 0 };
  paintActivity({ activity });
  const tail = screen.getByRole('group', { name: 'Terminal' });
  expect(tail.querySelectorAll('[data-terminal-stage]')).toHaveLength(0);
  const lines = [...tail.querySelectorAll('[data-terminal-stream]')];
  expect(lines.map((line) => line.textContent)).toEqual(['two', 'warning: slow', '41 passed']);
});

it('does not render technical resource IDs as expandable files', () => {
  const activity = structuredClone(storyData.ACTIVITY_RESULTS);
  activity.rows = [activity.rows[4]];
  activity.rows[0].presentation!.content = [];
  activity.rows[0].resources = [
    { type: 'council-thread', id: 'technical-thread-258' },
    { type: 'bash-handle', id: 'technical-bash' }, // Legacy saved resource.
    { type: 'task', id: 't18' },
    { type: 'subagent', id: 'technical-child-session' },
  ];
  paintActivity({ activity });
  expect(document.body.textContent).not.toContain('technical-thread-258');
  expect(document.body.textContent).not.toContain('technical-bash');
  expect(document.body.textContent).not.toContain('t18');
  expect(document.body.textContent).not.toContain('technical-child-session');
  expect(screen.queryByRole('button', { name: /Published Council message/ })).toBeNull();
});

it.each([
  ['council.publish', 'Published Council message'],
  ['council.get', 'Read Council message'],
])('shows the %s label, its IDs and the message body', (operation, headline) => {
  const activity = structuredClone(storyData.ACTIVITY_RESULTS);
  activity.rows = activity.rows.filter((row) => row.operation === operation);
  expect(activity.rows).toHaveLength(1);
  paintActivity({ activity });
  expect(screen.getByRole('button', { name: new RegExp(headline) })).toBeVisible();
  // The engine names the message and its thread, so a reply can use the real thread.
  expect(document.querySelector('[data-activity-summary]')).toHaveTextContent(
    'Message 42 · Thread 42',
  );
  openEverySettledStep();
  expect(document.body.textContent).toContain(
    'Read links to the file; Patch shows its changes after one disclosure.',
  );
  expect(screen.queryByRole('table')).toBeNull();
  for (const metadata of [
    'Activity review',
    'Created at',
    'Source',
    'Replies',
    'Details truncated',
  ]) {
    expect(document.body.textContent).not.toContain(metadata);
  }
});

// The team rows of the turn show the work of its subagents; a team call does not open into their answers.
it.each([
  ['council.run', false],
  ['council.wait', false],
  ['council.resume', false],
  ['council.read', true],
])('opens %s into its sections: %s', (operation, shown) => {
  const activity = activityProjection();
  activity.rows = [{
    ...activity.rows[0],
    operation,
    state: 'succeeded',
    presentation: {
      headline: 'Council',
      summary: '1 completed',
      content: [],
      sections: [{ headline: 'All 85 SDK tests pass and the answer is long', summary: 'Completed', content: [] }],
    },
  }];
  paintActivity({ activity });
  openEverySettledStep();
  expect(document.body.textContent?.includes('All 85 SDK tests pass and the answer is long')).toBe(shown);
});

it('keeps embedded document headings and code inside their Activity step', () => {
  const activity = structuredClone(storyData.ACTIVITY_RESULTS);
  // Grep keeps only its summary, so the engine fixture has no code block. Give the
  // documentation step one, to keep the frameless code check.
  activity.rows
    .find((row) => row.operation === 'doc')!
    .presentation!.content.push({ type: 'code', text: '(activity/present row)' });
  paintActivity({ activity });
  openEverySettledStep();
  expect(screen.getByRole('heading', { name: 'Activity', level: 5 })).toBeVisible();
  expect(screen.queryAllByRole('region', { name: 'text code' })).toHaveLength(0);
  // Issue #260: a clean verification row no longer embeds its runner output.
  expect(screen.getAllByRole('group', { name: 'text code' })).toHaveLength(1);
  const grep = document.querySelector<HTMLElement>('[data-activity-row$=":result-2"]')!;
  expect(grep).toHaveTextContent('grep');
  expect(within(grep).queryByRole('group')).toBeNull();
});

it('shares a table layout without losing repeated headers or result groups', () => {
  paintActivity({ activity: storyData.ACTIVITY_TABLES });
  openEverySettledStep();
  expect(screen.getAllByRole('table')).toHaveLength(1);
  expect(screen.getAllByRole('columnheader', { name: 'Result' })).toHaveLength(3);
  expect(screen.getByRole('table').querySelectorAll('tbody')).toHaveLength(3);
  expect(screen.getAllByRole('cell', { name: 'informational' })).toHaveLength(3);
  expect(screen.getByRole('cell', { name: /部署/ })).toBeVisible();
});

it('keeps table schemas and intervening content separate, including empty groups', () => {
  const activity = structuredClone(storyData.ACTIVITY_TABLES);
  const table = activity.rows[0].presentation!.content![0];
  if (table.type !== 'table') throw new Error('expected table fixture');
  activity.rows[0].presentation!.content = [
    table,
    { ...table, rows: [] },
    { type: 'text', text: 'Next result' },
    { type: 'text', text: 'Still separate' },
    table,
    { ...table, columns: ['Metric', 'Result'] },
    { ...table, columns: ['Result', 'Metric'] },
    { type: 'table', columns: ['Detail', 'Result', 'State'], rows: [['Literal', '<tag>', '**ready**']] },
  ];
  paintActivity({ activity });
  openEverySettledStep();
  expect(screen.getAllByRole('table')).toHaveLength(5);
  expect(screen.getByText('No rows').getAttribute('colspan')).toBe('2');
  expect(screen.getByText('Next result')).toBeVisible();
  expect(screen.getByText('Still separate')).toBeVisible();
  expect(screen.getByRole('cell', { name: '<tag>' }).innerHTML).toBe('&lt;tag&gt;');
  expect(screen.getByRole('cell', { name: '**ready**' }).textContent).toBe('**ready**');
});

/**
 * The engine's own Activity fixture, parsed. Protocol 7 ships it as a bare
 * projection on the form that produced it, not as a classified view, so the
 * axis takes the snapshot itself.
 */
function activityProjection(): ActivityProjection {
  const projection = activityProjectionFromWire(activityFixture);
  if (!projection) throw new Error('the engine Activity fixture must be paintable');
  return projection;
}

function paintActivity(props: Partial<Parameters<typeof ActivityPanel>[0]> = {}) {
  const { activity = activityProjection(), ...rest } = props;
  render(<ActivityPanel activity={activity} {...rest} />);
  const expand = screen.queryByRole('button', { name: 'Expand Activity' });
  if (expand) fireEvent.click(expand);
  return document.body.innerHTML;
}

/**
 * Every step starts shut: what it did is one line, and what it left waits behind
 * its chevron. A case that reads UNDER a step presses it first — the step's own
 * headline is the toggle. Grouped changes appear with their group, so the press
 * repeats until no step is shut; the folds inside a step (a patch, a count) are
 * left as they stand.
 */
function openEverySettledStep() {
  for (;;) {
    const shut = document.querySelectorAll<HTMLElement>(
      '[data-activity-row] > div > :is(h4, p) > [data-disclosure-toggle][aria-expanded="false"]',
    );
    if (shut.length === 0) return;
    shut.forEach((toggle) => fireEvent.click(toggle));
  }
}

describe('joined Activity operation groups', () => {
  function reads() {
    const base = activityProjection();
    const rows = ['a', 'b', 'c'].map((id, sequence) => ({
      ...base.rows[0],
      id,
      sequence,
      operation: 'cat',
      state: 'succeeded' as const,
      summary: `${id}.rs`,
      result_summary: `${id} content`,
      presentation: undefined,
      children: undefined,
      evidence: [],
      resources: [{ type: 'file' as const, id: 'core.rs' }],
    }));
    return {
      ...base,
      state: 'succeeded' as const,
      counts: { running: 0, succeeded: 3, failed: 0, cancelled: 0 },
      rows,
    };
  }

  it('collapses adjacent identical arguments, preserves different/unknown calls and every outcome', () => {
    const activity = activityProjectionFromWire(argumentCases[0].projection)!;
    const { rerender } = render(<ActivityPanel activity={activity} />);
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    fireEvent.click(screen.getByRole('button', { name: /Search ×5/ }));
    const repeat = screen.getByRole('button', { name: /same query ×2/ });
    expect(repeat.textContent).toContain('1 running');
    expect(repeat.textContent).toContain('1 failed');
    expect(repeat.getAttribute('aria-expanded')).toBe('false');
    expect(document.querySelector('[data-activity-row="0:search-3"]')).toBeNull();
    for (const id of ['search-2', 'unknown-1', 'unknown-2', 'read-1']) {
      expect(document.querySelector(`[data-activity-row="0:${id}"]`)).toBeInTheDocument();
    }
    expect(screen.queryByText(/Search directory unavailable/)).toBeNull();
    fireEvent.click(repeat);
    // The opened group lists the failed call; the reason itself waits inside that step.
    expect(screen.queryByText(/Search directory unavailable/)).toBeNull();
    fireEvent.click(
      document.querySelector<HTMLElement>(
        '[data-activity-row="0:search-3"] [data-disclosure-toggle]',
      )!,
    );
    expect(screen.getByText(/Search directory unavailable/)).toBeVisible();
    fireEvent.click(
      document.querySelector<HTMLElement>(
        '[data-activity-row="0:search-1"] [data-disclosure-toggle]',
      )!,
    );
    expect(screen.getByText('First search: 2 matches')).toBeVisible();
    expect(document.querySelector('[data-activity-row="0:search-3"]')).toBeInTheDocument();
    expect(document.querySelector('[data-activity-row="0:search-4"]')).toBeInTheDocument();
    rerender(
      <ActivityPanel
        activity={{
          ...activity,
          state: 'failed',
          rows: activity.rows.map((row) =>
            row.id === 'search-4'
              ? {
                  ...row,
                  state: 'succeeded',
                  result_summary: 'Last search: 5 matches',
                  presentation: {
                    headline: 'Searched',
                    summary: 'same query',
                    content: [{ type: 'text', text: 'Last search: 5 matches' }],
                  },
                }
              : row,
          ),
        }}
      />,
    );
    expect(
      screen.getByRole('button', { name: /same query ×2/ }).getAttribute('aria-expanded'),
    ).toBe('true');
    expect(screen.getByText('First search: 2 matches')).toBeVisible();
    fireEvent.click(
      document.querySelector<HTMLElement>(
        '[data-activity-row="0:search-4"] [data-disclosure-toggle]',
      )!,
    );
    expect(screen.getByText('Last search: 5 matches')).toBeVisible();
  });

  it('groups adjacent reads, counts unique files and preserves disclosure through updates', () => {
    const activity = reads();
    const { rerender } = render(<ActivityPanel activity={activity} />);
    const initiallyShut = screen.getByRole('button', {
      name: 'Expand Activity',
    });
    expect(initiallyShut.textContent).toContain('ACTIVITY');
    expect(initiallyShut.textContent).toContain('3 observations');
    expect(screen.queryByRole('button', { name: /Read ×3/ })).toBeNull();
    fireEvent.click(initiallyShut);
    const group = screen.getByRole('button', { name: /Read ×3/ });
    expect(group.textContent).toContain('1 file');
    expect(group.getAttribute('aria-expanded')).toBe('false');
    fireEvent.click(group);
    expect(document.querySelector('[data-activity-row="0:b"]')).toBeInTheDocument();
    rerender(
      <ActivityPanel
        activity={{
          ...activity,
          rows: [...activity.rows, { ...activity.rows[0], id: 'd', sequence: 3 }],
        }}
      />,
    );
    expect(screen.getByRole('button', { name: /Read ×4/ }).getAttribute('aria-expanded')).toBe(
      'true',
    );
    const band = screen.getByRole('button', { name: /Collapse Activity/ });
    fireEvent.click(band);
    fireEvent.click(screen.getByRole('button', { name: /Expand Activity/ }));
    expect(screen.getByRole('button', { name: /Read ×4/ }).getAttribute('aria-expanded')).toBe(
      'true',
    );
  });

  it('keeps interleaved operations in invocation order across live updates', () => {
    const activity = reads();
    const rows = Array.from({ length: 20 }, (_, sequence) => ({
      ...activity.rows[0], id: `call-${sequence}`, sequence,
      operation: sequence % 2 ? 'grep' : 'cat',
    }));
    const panel = (count: number) => (
      <ActivityPanel activity={{ ...activity, rows: rows.slice(0, count).reverse() }} />
    );
    const { rerender } = render(panel(10));
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    for (const count of [10, 20]) {
      rerender(panel(count));
      expect([...document.querySelectorAll('[data-activity-row]')].map(row =>
        row.getAttribute('data-activity-row'),
      )).toEqual(rows.slice(0, count).map(row => `0:${row.id}`));
    }
  });

  it('counts failed and cancelled outcomes in a collapsed group and prints neither', () => {
    const activity = reads();
    render(
      <ActivityPanel
        activity={{
          ...activity,
          state: 'failed',
          counts: { running: 0, succeeded: 1, failed: 1, cancelled: 1 },
          rows: activity.rows.map((row, index) => ({
            ...row,
            state: index === 1 ? 'failed' : index === 2 ? 'cancelled' : 'succeeded',
            error_summary: index === 1 ? 'Permission denied' : undefined,
          })),
        }}
      />,
    );
    expect(screen.queryByRole('button', { name: /Read ×3/ })).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    expect(screen.getByRole('button', { name: /Read ×3/ }).textContent).toContain('1 failed');
    expect(screen.getByRole('button', { name: /Read ×3/ }).textContent).toContain('1 cancelled');
    expect(screen.queryByText(/Permission denied/)).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /Read ×3/ }));
    expect(screen.queryByText(/Permission denied/)).toBeNull();
    fireEvent.click(
      document.querySelector<HTMLElement>('[data-activity-row="0:b"] [data-disclosure-toggle]')!,
    );
    expect(screen.getByText(/Permission denied/)).toBeVisible();
    expect(screen.getByText(', Cancelled')).toBeInTheDocument();
    // A row says its state in words, never with a state ring.
    expect(document.querySelector('[data-activity-row] svg[class*="lucide-circle"]')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /Collapse Activity/ }));
    expect(screen.getByRole('button', { name: /Expand Activity/ }).textContent).toContain(
      '1 failed',
    );
  });

  it('updates commands by snapshot identity, not by parsing identical command strings', () => {
    const activity = reads();
    const rows = activity.rows.slice(0, 2).map((row) => ({
      ...row,
      operation: 'bash',
      summary: 'npm test',
      state: 'running' as const,
    }));
    const { rerender } = render(<ActivityPanel activity={{ ...activity, rows }} />);
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    fireEvent.click(screen.getByRole('button', { name: /Shell ×2/ }));
    const next = {
      ...activity,
      rows: rows.map((row) => ({ ...row, state: 'succeeded' as const })),
    };
    const original = JSON.stringify(next);
    rerender(<ActivityPanel activity={next} />);
    expect(screen.getByRole('button', { name: /Shell ×2/ }).getAttribute('aria-expanded')).toBe(
      'true',
    );
    expect(document.querySelectorAll('[data-activity-row]')).toHaveLength(2);
    expect(JSON.stringify(next)).toBe(original);
  });
});

describe("one form's Activity on the phone", () => {
  it('shows batch sections after opening their call and replaces them without resetting disclosure', () => {
    const activity = storyData.ACTIVITY_LISTING_BATCH;
    const { rerender } = render(<ActivityPanel activity={activity} />);
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    // Regression #230: opening one result must not expand every long section.
    // #251: directory breakdowns stay behind their specific List call.
    expect(document.querySelector('[data-activity-section]')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /Listed 2 directories/ }));
    const headline = activity.rows[0].presentation!.sections![0].headline;
    const toggle = screen.getByRole('button', {
      name: (name) => name.startsWith(headline),
    });
    expect(screen.getByText('3 directories · 2 files')).toBeVisible();
    expect(screen.getByText('0 directories · 2 files')).toBeVisible();
    expect(screen.queryByRole('table')).toBeNull();
    fireEvent.click(toggle);
    expect(screen.getAllByRole('table')).toHaveLength(1);
    expect(screen.getAllByRole('group', { name: 'Activity table' })).toHaveLength(1);
    const row = activity.rows[0];
    rerender(
      <ActivityPanel
        activity={{
          ...activity,
          rows: [
            {
              ...row,
              presentation: {
                ...row.presentation!,
                summary: '8 entries',
                sections: [...row.presentation!.sections!].reverse(),
              },
            },
          ],
        }}
      />,
    );
    expect(screen.getByRole('button', { name: (name) => name.startsWith(headline) })).toBe(toggle);
    expect(toggle.getAttribute('aria-expanded')).toBe('true');
    expect(screen.getByText('8 entries')).toBeVisible();
    expect(screen.getAllByRole('table')).toHaveLength(1);
    fireEvent.click(toggle);
    expect(screen.queryByRole('table')).toBeNull();
    expect(screen.getByText('0 directories · 2 files')).toBeVisible();
  });
  it('draws the chronology without being asked, in engine sequence', () => {
    paintActivity();

    const chronology = screen.getByRole('list', {
      name: 'Operation groups',
    });
    const chronologyText = chronology.textContent ?? '';
    expect(chronologyText.indexOf('Searched 18 matches')).toBeLessThan(
      chronologyText.indexOf('suite'),
    );
    // The band folds independently; it does not add another live region.
    expect(chronologyText).not.toContain('[{query: needle}]');
    expect(chronologyText).not.toContain('24 passed');
    expect(screen.getByRole('button', { name: 'Collapse Activity' })).toBeVisible();
    expect(screen.queryByRole('status')).toBeNull();
    expect(screen.queryByRole('button', { name: /interrupt/i })).toBeNull();
  });
});

// The band names only the activity kinds with nonzero counts.
describe('what the iteration cost', () => {
  it('stays quiet about a kind that did not happen', () => {
    const parts = activityCostParts(activityProjection());

    expect(parts.map((part) => part.text)).toEqual(['1 observation', '1 verification']);
    // Colour REPEATS the noun. Reading the words alone must lose nothing, so the
    // quiet count wears the margin's own ink and no tone at all.
  });

  it.each([
    ['mutation', '1 mutation', 'mutation'],
    ['observation', '1 observation', 'observation'],
    ['verification', '1 verification', 'verification'],
    ['external', '1 external', 'external'],
    ['generic', '', ''],
  ] as const)('hides zero counters for %s activity on web and phone', (signal, text, icon) => {
    const projection = activityProjection();
    const activity = {
      ...projection,
      rows: [{ ...projection.rows[0], signal, state: 'succeeded' as const }],
      counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
    };
    const parts = activityCostParts(activity);
    expect(parts.map((part) => part.text)).toEqual(text ? [text] : []);
    expect(parts.map((part) => part.icon)).toEqual(icon ? [icon] : []);

    render(<ActivityPanel activity={activity} />);
    const band = screen.getByRole('button', { name: 'Expand Activity' });
    expect(band).not.toHaveTextContent(/\b0 (mut|obs|ver|ext)/);
    expect(band).not.toHaveTextContent('·');
    expect(band).toHaveTextContent(text || /^ACTIVITY$/);
    if (text) expect(within(band).getByTitle(text).querySelector('svg')).toBeInTheDocument();
  });

  it('puts the failure count after its icon', () => {
    render(<ActivityTally parts={[{ icon: 'failure', text: '1 failed', tone: '' }]} />);
    const tally = screen.getByTitle('1 failed');
    expect(tally.firstChild).toBe(tally.querySelector('svg'));
    expect(tally.firstElementChild).toHaveClass('lucide-circle-x', 'text-err');
    expect(tally.firstElementChild).not.toHaveClass('order-last');
  });

  it('leaves the failures to the marks and the state word', () => {
    const projection = activityProjection();
    const [first, ...rest] = projection.rows;

    expect(
      activityCostParts({
        ...projection,
        counts: { running: 0, succeeded: 1, failed: 1, cancelled: 0 },
        rows: [{ ...first, signal: 'mutation' as const, state: 'failed' as const }, ...rest],
      }).map((part) => part.text),
    ).toEqual(['1 mutation', '1 verification']);
  });

  it('counts shell handles once and keeps other external calls separate', () => {
    const projection = activityProjection();
    const external = { ...projection.rows[0], operation: 'gh_watch', signal: 'external' as const };
    const shell = { ...external, presenter: 'shell' as const, operation: 'bash', summary: 'git status' };
    const parts = activityCostParts({
      ...projection,
      rows: [
        { ...shell, id: 'a', handle_id: 'job-1' },
        { ...shell, id: 'b', handle_id: 'job-1', operation: '_bash_wait' },
        { ...shell, id: 'c', handle_id: 'job-2' },
        { ...shell, id: 'd' },
        external,
      ],
    });
    expect(parts.map((part) => part.text)).toEqual(['3 commands', '1 external']);
    const { container } = render(<ActivityTally parts={parts} />);
    expect(container.querySelectorAll('svg')).toHaveLength(2);
    expect(screen.getByTitle('3 commands')).toHaveTextContent('3 commands');
    expect(screen.getByTitle('1 external')).toHaveTextContent('1 external');
    container.querySelectorAll('.sr-only').forEach((node) => node.remove());
    expect(container).toHaveTextContent(/^31$/);
  });

  it('counts non-shell calls tagged external', () => {
    const projection = activityProjection();
    const [first, ...rest] = projection.rows;
    const parts = activityCostParts({
      ...projection,
      rows: [{ ...first, signal: 'external' as const }, ...rest],
    });

    expect(parts.map((part) => part.text)).toEqual(['1 verification', '1 external']);
  });

  // Regression, user report: under a digest row that counts the same work, the band
  // repeated "1 failed · 1 observation".
  it('leaves the counts to the digest row that already says them', () => {
    const projection = activityProjection();
    const [first, ...rest] = projection.rows;
    const activity = {
      ...projection,
      counts: { running: 0, succeeded: 1, failed: 1, cancelled: 0 },
      rows: [{ ...first, state: 'failed' as const }, ...rest],
    };
    render(<ActivityPanel activity={activity} counted />);

    expect(screen.getByRole('button', { name: 'Expand Activity' })).toHaveTextContent(/^ACTIVITY$/);
  });

  // Rows past the first page have not arrived, so the rows present cannot say what
  // the rest cost: the header keeps the plain count until then.
  it('keeps the plain count while a history is only partly loaded', () => {
    render(
      <ActivityPanel
        activity={{
          ...activityProjection(),
          history: { id: 'history-1', revision: 1, total: 40, after: 0, next_after: 32 },
        }}
      />,
    );
    const toggle = screen.getByRole('button', { name: 'Expand Activity' });

    expect(toggle).toHaveTextContent('40 operations');
    expect(toggle).not.toHaveTextContent('mutation');
  });
});

// A flat chronology shares the turn spine; it never draws a second set of markers.
describe('a run reads as one thread', () => {

  it('answers a patch with what it changed, and folds only the patch itself', () => {
    const projection = activityProjection();
    const [first, ...rest] = projection.rows;

    paintActivity({
      activity: {
        ...projection,
        rows: [
          {
            ...first,
            operation: 'patch',
            summary: '2 files',
            resources: [{ type: 'file', id: 'src/components/ui.tsx' }],
            evidence: [
              {
                kind: 'diff' as const,
                text: 'src/components/ui.tsx',
                lines: [{ kind: 'addition' as const, text: 'added' }],
                additions: 7,
                deletions: 3,
                modifications: 0,
                is_truncated: false,
                is_redacted: false,
              },
            ],
          },
          ...rest,
        ],
      },
    });

    // Regression, T107 design review: the patch hung its paths inside a bordered
    // card, under the word "Patch" in bold — the row's own head printed a second
    // time, twenty pixels lower. The head is gone; only the diff still folds.
    openEverySettledStep();
    expect(screen.queryByText('Patch')).toBeNull();
    expect(screen.queryByText('Changed files')).toBeNull();
    expect(screen.queryByText('1 file')).toBeNull();
    expect(document.querySelector('[data-path="src/components/ui.tsx"]')).toBeInTheDocument();

    // Only the patch text folds.
    expect(screen.queryByText('added')).toBeNull();
    fireEvent.click(
      screen.getByRole('button', {
        name: 'Expand the diff of src/components/ui.tsx',
      }),
    );
    expect(screen.getByText('added')).toBeVisible();
  });

  it('prints four paths and folds the rest behind one quiet count', () => {
    const projection = activityProjection();
    const [first] = projection.rows;
    const paths = [
      'src/components/ActivityPanel.tsx',
      'src/components/ChatContent.tsx',
      'src/components/ui.tsx',
      'src/index.css',
      'src/lib/activity.ts',
      'src/dev/story-data.ts',
    ];

    paintActivity({
      activity: {
        ...projection,
        rows: [
          {
            ...first,
            resources: paths.map((id) => ({ type: 'file' as const, id })),
          },
        ],
      },
    });

    // Six paths under one step is the row with the least to say spending the most
    // height on saying it. Four print; the rest are a count, one press away.
    openEverySettledStep();
    expect(document.querySelectorAll('[data-path]')).toHaveLength(4);
    expect(document.querySelector('[data-path="src/lib/activity.ts"]')).toBeNull();

    fireEvent.click(screen.getByRole('button', { name: 'Show 2 more paths' }));
    expect(document.querySelectorAll('[data-path]')).toHaveLength(6);
  });
});

// One fact, one place. The mark, the verb and the pill each said "this failed",
// the error card repeated the row it hangs under, and a row counted the very list
// of paths printed below it — four spellings of two facts.
describe('the axis says a thing once', () => {
  function paintStep(row: Partial<ActivityProjection['rows'][number]>) {
    const projection = activityProjection();
    const [first] = projection.rows;
    paintActivity({
      activity: {
        ...projection,
        state: 'failed' as const,
        rows: [{ ...first, ...row }],
      },
    });
  }

  it("prints the engine's reason only when no text opens under the step", () => {
    paintStep({
      state: 'failed' as const,
      error_summary: 'the provider closed the stream before the first token',
      evidence: [],
    });
    fireEvent.click(
      document.querySelector<HTMLElement>(
        '[data-activity-row="0:call-1"] [data-disclosure-toggle]',
      )!,
    );

    const chronology = screen.getByLabelText('Operation groups').textContent ?? '';
    expect(chronology).not.toContain('FAILED');
    expect(chronology).toContain('the provider closed the stream before the first token');
  });

  // #376: a failed tool call showed its error as plain output, then again in the error box.
  it('shows an error that the presentation repeats only once, in the error box', () => {
    const reason =
      'pytest wrote no report: Failed to fetch: `https://index.example.com/pkg-1.0.whl`\n' +
      '    Caused by: HTTP status client error (404 Not Found)';
    paintStep({
      operation: 'py.run_tests',
      state: 'failed' as const,
      error_summary: `RuntimeError: ${reason}`,
      evidence: [{ kind: 'error' as const, text: `RuntimeError: ${reason}` }],
      presentation: {
        headline: 'Run Python tests',
        summary: 'failed',
        content: [
          { type: 'code', text: 'run_tests(cwd="/Users/me/proj")' },
          { type: 'heading', text: 'Error' },
          { type: 'code', text: reason },
        ],
      },
    });
    fireEvent.click(
      document.querySelector<HTMLElement>(
        '[data-activity-row="0:call-1"] [data-disclosure-toggle]',
      )!,
    );

    const chronology = screen.getByLabelText('Operation groups').textContent ?? '';
    expect(chronology.split('Caused by: HTTP status client error')).toHaveLength(2);
    expect(chronology).toContain('RuntimeError: pytest wrote no report');
    expect(chronology).toContain('run_tests(cwd="/Users/me/proj")');
    expect(chronology).not.toMatch(/Error\s*RuntimeError/);
  });

  it('lets the paths stand for a summary that does nothing but count them', () => {
    paintStep({
      operation: 'cat',
      summary: '2 files',
      fallback: { headline: 'Read', object: '2 files' },
      state: 'succeeded' as const,
      resources: [
        { type: 'file', id: 'src/components/ui.tsx' },
        { type: 'file', id: 'src/index.css' },
      ],
      evidence: [],
    });

    openEverySettledStep();
    const chronology = screen.getByLabelText('Operation groups').textContent ?? '';
    expect(chronology).toContain('Read');
    expect(chronology).not.toContain('2 files');
    expect(document.querySelector('[data-path="src/index.css"]')).toBeInTheDocument();
  });

});

// A chronology inside a live region is re-read from the top on every render, and a
// running step whose time column stands empty reads as a number that went missing.
describe('what the axis does while the work is still moving', () => {
  it('opens retained steps while live and keeps them open across replacements', () => {
    const activity = ACTIVITY_LONG_RUNNING;
    const rows = activity.rows;
    const { rerender } = render(<ActivityPanel activity={activity} />);
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    expect(document.querySelector('[data-activity-row="0:live-4"]')).toBeNull();
    expect(screen.getByRole('button', { name: /Search ×7/ }).textContent).toContain('1 running');
    expect(screen.queryByText(/search-6 · running/)).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: /Search ×7/ }));
    expect(document.querySelector('[data-activity-row="0:live-6"]')).toBeVisible();
    const groupRows = screen.getByRole('list', { name: 'Search ×7 operations' });
    expect(groupRows).not.toHaveTextContent(/Searched|Searching/);
    const step = within(groupRows).getByRole('button', { name: /search-4/ });
    fireEvent.click(step);
    expect(screen.getByText('result-4')).toBeVisible();
    rerender(
      <ActivityPanel
        activity={{
          ...activity,
          rows: rows.map((row) => (row.id === 'live-6' ? { ...row, state: 'succeeded' } : row)),
        }}
      />,
    );
    expect(screen.getByText('result-4')).toBeVisible();
    fireEvent.click(screen.getByRole('button', { name: /Search ×7/ }));
    expect(document.querySelector('[data-activity-row="0:live-4"]')).toBeNull();
    expect(screen.getByRole('button', { name: /Search ×7/ }).getAttribute('aria-expanded')).toBe(
      'false',
    );
  });

  it('never hides failed or cancelled steps behind the retained-step fold', () => {
    const base = activityProjection();
    const rows = Array.from({ length: 6 }, (_, index) => ({
      ...base.rows[0],
      id: `step-${index}`,
      sequence: index,
      summary: `search-${index}`,
      operation: 'grep',
      state: (index === 4 ? 'failed' : index === 5 ? 'cancelled' : 'succeeded') as
        | 'failed'
        | 'cancelled'
        | 'succeeded',
    }));
    render(<ActivityPanel activity={{ ...base, rows }} />);
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    const group = screen.getByRole('button', { name: /Search ×6/ });
    expect(group.textContent).toContain('1 failed');
    expect(group.textContent).toContain('1 cancelled');
    fireEvent.click(group);
    expect(document.querySelector('[data-activity-row="0:step-4"]')).toBeInTheDocument();
    expect(document.querySelector('[data-activity-row="0:step-5"]')).toBeInTheDocument();
    expect(screen.queryByRole('button', { name: /more steps/i })).toBeNull();
  });
});

// Regression: a code block's own writes entered the chronology as unrelated top-level
// rows, and every row's words were read literally, so `probe_1.json` could not be marked
// as code and a group had no head naming the one cause that produced it.
describe('what a code block changed with its own hands', () => {
  it('groups changes from an older receipt and stops at three levels', () => {
    render(<ActivityPanel activity={ACTIVITY_TREE_CHANGES} />);
    openEverySettledStep();

    const chronology = screen.getByLabelText('Operation groups');
    const heads = chronology.querySelectorAll('[data-activity-depth="0"]');
    const children = chronology.querySelectorAll('[data-activity-depth="1"]');

    expect(heads).toHaveLength(1);
    expect(heads[0].querySelector('h4')?.textContent).toContain(
      'change ·13 files and 2 directories',
    );
    expect(children).toHaveLength(5);
    expect(
      Array.from(children, (child) => {
        const head = child.querySelector('p')!;
        const duration = head.querySelector('time')?.textContent ?? '';
        return (head.textContent ?? '').replace(duration, '');
      }),
    ).toEqual([
      'mkdir ·2 directories',
      // A change that carries a diff prints it, and a count already answered by the
      // paths listed under it is not printed a second time.
      'write +4 −2',
      'copy',
      'move ·vis/PLAN.md → docs/PLAN.md',
      'delete ·6 files',
    ]);
    // Three levels, hard stop: the cause, the change, the paths it touched.
    expect(chronology.querySelector('[data-activity-depth="2"]')).toBeNull();
  });
});

// Regression, T120 design review: a step that changed several files hung ONE fold over
// every patch concatenated behind a `--- (path)` line, so the reader found a file by
// reading a header out of the diff and the payload's bound was spent on whichever file
// came first.
describe('a change opens under the file it changed', () => {
  it('gives every changed file its own fold, and opens only that one', () => {
    render(<ActivityPanel activity={ACTIVITY_TREE_CHANGES} />);
    openEverySettledStep();

    const write = document.querySelectorAll('[data-activity-depth="1"]')[1];
    // The change's own headline opened with the group; what is left to fold is
    // one patch per file.
    const folds = write.querySelectorAll('[data-disclosure-toggle][aria-label]');

    expect(Array.from(folds, (fold) => fold.getAttribute('aria-label'))).toEqual([
      'Expand the diff of /Users/dev/vis/apps/vis-companion/src/dev/story-data.ts',
      'Expand the diff of /Users/dev/vis/apps/vis-companion/src/components/ActivityPanel.tsx',
      'Expand the diff of /Users/dev/vis/apps/vis-companion/src/lib/path.ts',
    ]);

    expect(screen.queryByLabelText('Unified diff')).toBeNull();
    fireEvent.click(folds[2]);

    const opened = screen.getAllByLabelText('Unified diff');
    expect(opened).toHaveLength(1);
    expect(opened[0].textContent).toContain('homeifyPath(root)');
    expect(opened[0].textContent).not.toContain('summary_format');
  });
});

// Regression, T120 design review: every row printed the machine's whole
// `/Users/…/vis/` prefix, which is the one part `truncate` never eats.
describe('a path reads short and stays addressable', () => {
  const pathOf = (id: string) => document.querySelector(`[data-path="${id}"]`);
  const written = '/Users/dev/vis/apps/vis-companion/src/lib/path.ts';

  it('shortens against the session root and keeps the absolute id', () => {
    render(
      <SessionRootsContext.Provider value={['/Users/dev/vis']}>
        <ActivityPanel activity={ACTIVITY_TREE_CHANGES} />
      </SessionRootsContext.Provider>,
    );
    openEverySettledStep();

    expect(pathOf(written)?.textContent).toBe('apps/vis-companion/src/lib/path.ts');
  });

  it('falls back to the home form when no root owns the file', () => {
    render(<ActivityPanel activity={ACTIVITY_TREE_CHANGES} />);
    openEverySettledStep();

    expect(pathOf(written)?.textContent).toBe('~/vis/apps/vis-companion/src/lib/path.ts');
  });
});

it('renders symbol content and replaces progress without changing lifecycle', () => {
  const activity = activityProjection();
  activity.rows = [
    {
      ...activity.rows[0],
      state: 'running',
      presentation: {
        headline: 'Verification',
        summary: '1 of 2 checks',
        content: [
          { type: 'markdown', text: '**Prepared** folder' },
          {
            type: 'table',
            columns: ['Suite', 'Result'],
            rows: [['unit', 'passed']],
          },
          { type: 'code', language: 'python', text: 'print(42)' },
          { type: 'diff', text: '+added\n-removed' },
          { type: 'progress', label: 'Checking', value: 1, total: 2 },
          { type: 'image', attachment_id: 'screen', label: 'Screenshot' },
        ],
      },
    },
  ];
  const { rerender } = render(<ActivityPanel activity={activity} />);
  fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
  expect(screen.getByRole('heading', { name: /Verification/ })).toBeVisible();
  // Running work opens shut too; a press shows its live content.
  expect(screen.queryByText('Prepared')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /Verification/ }));
  expect(screen.getByText('Prepared').tagName).toBe('STRONG');
  expect(screen.getByRole('cell', { name: 'passed' })).toBeVisible();
  expect(screen.getByRole('progressbar', { name: 'Checking' }).getAttribute('value')).toBe('1');
  expect(screen.getByText('Attachment unavailable')).toBeVisible();
  const next = {
    ...activity,
    rows: [
      {
        ...activity.rows[0],
        presentation: {
          headline: 'Verification',
          summary: '2 of 2 checks',
          content: [{ type: 'text' as const, text: 'Finished stage' }],
        },
      },
    ],
  };
  rerender(<ActivityPanel activity={next} />);
  expect(screen.queryByRole('progressbar')).toBeNull();
  expect(screen.getByText('Finished stage')).toBeVisible();
});

// Regression #230: long evidence is independent of the primary result disclosure.
it.each(['running', 'succeeded', 'failed', 'cancelled'] as const)(
  'keeps section bodies independently collapsed for a %s activity',
  (state) => {
    const activity = activityProjection();
    activity.rows = [
      {
        ...activity.rows[0],
        state,
        resources: [],
        evidence: [],
        error_summary: undefined,
        presentation: {
          headline: 'Read session',
          summary: 'Three turns',
          content: [{ type: 'text', text: 'Primary overview' }],
          sections: [
            {
              headline: 'Turn details',
              summary: 'Three requests',
              content: [{ type: 'text', text: 'Full request body' }],
            },
            {
              headline: 'Failure details',
              summary: 'One failure',
              content: [{ type: 'code', text: 'Unique failure body' }],
            },
            { headline: 'No further diagnostics', summary: '', content: [] },
          ],
        },
      },
    ];
    paintActivity({ activity });
    const root = screen.getByRole('button', { name: /Read session/ });
    // A closed step is its head line alone: no section, no body.
    expect(root.getAttribute('aria-expanded')).toBe('false');
    expect(document.querySelector('[data-activity-section]')).toBeNull();
    expect(screen.queryByText('Primary overview')).toBeNull();
    fireEvent.click(root);
    // An open step shows each section as one closed line: headline and summary.
    const turns = screen.getByRole('button', { name: /^Turn details/ });
    const failures = screen.getByRole('button', { name: /^Failure details/ });
    expect(turns.getAttribute('aria-expanded')).toBe('false');
    expect(failures.getAttribute('aria-expanded')).toBe('false');
    expect(turns.textContent).toContain('Three requests');
    expect(screen.queryByRole('button', { name: /No further diagnostics/ })).toBeNull();
    expect(screen.getByText('No further diagnostics')).toBeVisible();
    expect(screen.queryByText('Full request body')).toBeNull();
    expect(screen.queryByText('Unique failure body')).toBeNull();
    fireEvent.click(turns);
    expect(screen.getByText('Full request body')).toBeVisible();
    expect(screen.queryByText('Unique failure body')).toBeNull();
    fireEvent.click(failures);
    expect(screen.getAllByText('Unique failure body')).toHaveLength(1);
    fireEvent.click(turns);
    expect(screen.queryByText('Full request body')).toBeNull();
    expect(screen.getByText('Unique failure body')).toBeVisible();
    fireEvent.click(root);
    expect(document.querySelector('[data-activity-section]')).toBeNull();
    expect(screen.queryByText('Unique failure body')).toBeNull();
  },
);

it('sums the time of a finished Shell group in its heading', () => {
  const activity = activityProjection();
  const shell = (id: string, sequence: number, duration_ms?: number) => ({
    ...activity.rows[0], id, sequence, duration_ms, operation: 'bash', presenter: 'shell' as const,
    state: duration_ms === undefined ? 'running' as const : 'succeeded' as const,
    children: undefined, resources: [], evidence: [],
    presentation: { headline: 'cat a.log', summary: '', content: [] },
  });
  activity.rows = [49, 26, 62, 132].map((ms, index) => shell(`s${index}`, index + 1, ms));
  const { rerender } = render(<ActivityPanel activity={activity} inline />);
  const head = () => screen.getByRole('button', { name: /^Shell ×4/ });
  expect(within(head()).getByLabelText('Duration 269ms')).toBeVisible();
  activity.rows = [...activity.rows.slice(0, 3), shell('s3', 4)];
  rerender(<ActivityPanel activity={{ ...activity }} inline />);
  expect(within(head()).queryByLabelText(/^Duration /)).toBeNull();
});

it('draws running as a bare spinner, without a dot or a word before it', () => {
  const { container } = render(
    <ActivityTally parts={[{ text: '3 observations', icon: 'observation', tone: '' }, activityStatePart(1, 'running')]} />,
  );
  const visible = container.cloneNode(true) as HTMLElement;
  visible.querySelectorAll('.sr-only').forEach((node) => node.remove());
  expect(visible.textContent).toBe('3');
  expect(container.querySelector('svg.animate-spin')).not.toBeNull();
});

it('draws cancelled as a struck ring and a number, without the word', () => {
  const { container } = render(
    <ActivityTally parts={[{ icon: 'failure', text: '1 failed', tone: '' }, activityStatePart(1, 'cancelled')]} />,
  );
  const visible = container.cloneNode(true) as HTMLElement;
  visible.querySelectorAll('.sr-only').forEach((node) => node.remove());
  expect(visible.textContent).toBe('11');
  expect(container.querySelector('[title="1 cancelled"] svg.lucide-circle-slash')).not.toBeNull();
});
