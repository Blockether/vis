// @vitest-environment jsdom
import { cleanup, fireEvent, render, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { IterationTrace } from './ChatContent';
import runtimeBlock from '../../../../contract/fixtures/runtime-block.json';
import { renderOpenSteps } from './trace-harness';
import { reduceRunningTurnEvent } from '../lib/running-turn';
import type { SseEvent, TranscriptForm, TranscriptIteration } from '../lib/types';
import type { ActivityProjection } from '../lib/activity';

const activity = (state: ActivityProjection['state'], label: string): ActivityProjection => ({
  state,
  counts: {
    running: +(state === 'running'),
    succeeded: +(state === 'succeeded'),
    failed: +(state === 'failed'),
    cancelled: +(state === 'cancelled'),
  },
  rows: [
    {
      id: 'same-id',
      sequence: 1,
      operation: 'grep',
      presenter: 'observation',
      signal: 'observation',
      state,
      summary: label,
      resources: [],
      evidence: [],
    },
  ],
});
const iterations = (forms: TranscriptForm[]): TranscriptIteration[] => [
  { id: 'one', position: 1, forms },
];
afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
});

describe('execution grouping', () => {
  it('indents the full step panel and keeps tab weights stable when selected', () => {
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([{
      source: 'assert x', error: { message: 'AssertionError: x' },
    }])} />);
    const tabs = view.getAllByRole('tab');
    const weights = () => tabs.map(tab => [...tab.classList].filter(name => name.startsWith('emphasis-')));
    const before = weights();
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    expect(weights()).toEqual(before);
    const group = view.getByRole('tablist').closest('[data-slot="tabs"]');
    expect(group).toHaveClass('pl-(--layout-indent)');
    expect(group).toContainElement(view.getByRole('tabpanel'));
  });

  it('marks failures with the tab icon and matches the collapsed output height', () => {
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([{
      source: 'assert x', error: { message: 'AssertionError: x' },
    }])} />);
    const mark = view.container.querySelector('[title="1 failed"] svg');
    expect(mark?.innerHTML).toBe(view.getByRole('tab', { name: 'Failures' }).querySelector('svg')?.innerHTML);
    expect(view.getByText('AssertionError: x')).toHaveClass('min-h-6', 'mouse:min-h-5');
  });

  it('keeps failures out of code and shows each diagnostic directly in Failures', () => {
    const view = renderOpenSteps(<IterationTrace whole iterations={[{
      id: 'one', thinking: 'Check the file.', forms: [{
        source: 'print(42)\nfail()', stdout: '42', activity: activity('failed', 'Search'),
        error: { message: 'File unavailable', trace: 'private' },
      }],
    }]} />);
    expect(view.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
    const tabs = view.getAllByRole('tab');
    expect(tabs.map((tab) => tab.textContent)).toEqual([
      'Activity', 'Thinking', 'Output', 'Failures',
    ]);
    for (const tab of tabs) {
      expect(tab.querySelector('svg')).toBeTruthy();
      expect(tab).toHaveClass('flex-row');
      expect(tab).not.toHaveClass('flex-col');
    }
    for (const tab of tabs.slice(0, -1)) expect(tab).toHaveClass('after:border-r');
    expect(tabs.at(-1)).not.toHaveClass('after:border-r');
    expect(tabs[2].querySelector('svg.lucide-file-text')).toBeTruthy();
    const results = view.getByRole('tab', { name: 'Output' });
    expect(results).not.toHaveTextContent(/\d/);
    expect(results).not.toHaveAttribute('title');
    expect(view.getByRole('tab', { name: 'Failures' })).toHaveTextContent(/^Failures$/);
    fireEvent.click(results);
    fireEvent.click(view.getByRole('button', { name: 'Expand code' }));
    expect(view.container.querySelector('[data-code-body]')).toHaveTextContent('fail()');
    expect(view.container.querySelector('[data-code-body]')).not.toHaveClass('border-l');
    expect(view.getByRole('tabpanel')).not.toHaveTextContent(/python|2 lines|File unavailable/i);
    expect(view.queryByRole('button', { name: /error details/ })).toBeNull();
    fireEvent.click(view.getByRole('tab', { name: 'Failures' }));
    expect(view.getByText('File unavailable')).toBeVisible();
    expect(view.getByRole('tabpanel')).not.toHaveTextContent(/private|fail\(\)|42/);
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    expect(view.getByText('42')).toBeVisible();
    expect(view.getByText('42').closest('[data-execution-result]')).toHaveClass('border-l', 'border-edge-strong');
    expect(view.queryByText('File unavailable')).toBeNull();
  });

  it('separates output from an error even if the operation has no source', () => {
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([{
      op: 'bash', stdout: 'partial output', error: { message: 'Stopped early' },
    }])} />);
    expect(view.queryByRole('tab', { name: 'Code' })).toBeNull();
    expect(view.getByRole('tab', { name: 'Output', selected: true })).toBeVisible();
    expect(view.getByText('partial output')).toBeVisible();
    fireEvent.click(view.getByRole('tab', { name: 'Failures' }));
    expect(view.getByText('Stopped early')).toBeVisible();
    expect(view.queryByText('partial output')).toBeNull();
  });

  it('puts a caption before the chevron when a completed call has only source and output', () => {
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([{
      source: 'print(message)', stdout: 'publish failed: Review snapshot took too long.', duration_ms: 67000,
    }])} />);
    const row = view.getByRole('button', { name: /Collapse steps/ });
    expect(row).toHaveAttribute('title', 'Code execution');
    expect(row.querySelector('svg')?.nextElementSibling).toHaveTextContent('Code execution');
    expect(row).not.toHaveTextContent(/RAW EXECUTION|publish failed|message/);
    expect(row.parentElement).toHaveTextContent('1m 7s');
  });

  it('labels a running step until a public title arrives or the step fails', () => {
    const trace = (form: TranscriptForm) => <IterationTrace whole live iterations={iterations([form])} />;
    const view = renderOpenSteps(trace({ source: 'wait_for_runner()' }));
    const row = view.getByRole('button', { name: /Running code: 1 running/ });
    expect(row).toHaveTextContent('Running code');
    view.rerender(trace({ source: 'wait_for_runner()', step_title: 'Checking runners' }));
    expect(row).toHaveTextContent('Checking runners');
    view.rerender(trace({ source: '# Step: Waiting for runners\nwait_for_runner()' }));
    expect(row).toHaveTextContent('Waiting for runners');
    view.rerender(trace({ source: 'wait_for_runner()', error: { message: 'private' } }));
    expect(row).toHaveTextContent('Execution failed');
    expect(row).not.toHaveTextContent('private');
  });

  it('names an attach failure before any activity arrived without exposing arguments', () => {
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([{
      source: 'await attach(filename="private.html")',
      error: { message: 'Unexpected keyword filename' },
    }])} />);
    const row = view.getByRole('button', { name: 'Collapse steps: Attaching file: 1 failed' });
    expect(row).toHaveTextContent('Attaching file');
    expect(row).not.toHaveTextContent('private');
    expect(row.querySelector('svg.lucide-image')).toBeTruthy();
    expect(view.queryByText(/private.html/)).toBeNull();
  });

  it.each([
    ['rg --files src', 'folder'],
    ['rg needle src', 'search'],
    ['git grep needle', 'search'],
    ['ripgrep needle src', 'search'],
    ['ripgrep --files src', 'folder'],
    ['cargo build', 'square-terminal'],
  ])('uses the operation icon for %s in the digest, Activity and Output', (command, icon) => {
    const shell = activity('succeeded', command);
    shell.rows[0].presenter = 'shell';
    shell.rows[0].operation = 'bash';
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([
      { source: 'check()', activity: shell, stdout: 'done' },
    ])} />);
    const mark = 'svg.lucide-' + icon;
    expect(view.container.querySelector('[data-step-digest]')?.querySelector(mark)).toBeTruthy();
    expect(view.container.querySelector('[data-activity-chronology]')?.querySelector(mark)).toBeTruthy();
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    expect(view.container.querySelector('[data-execution-result] header')?.querySelector(mark)).toBeTruthy();
  });

  it('names each result before its output and keeps the size toggle in the header', () => {
    const shell = activity('succeeded', 'git status --short');
    shell.rows[0].presenter = 'shell';
    shell.rows[0].operation = 'bash';
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([
      { source: 'check()', activity: shell, stdout: '1\n2\n3\n4\n5\n6' },
      { source: '# Step: Count files\ncount()', stdout: 'seven' },
    ])} />);
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    const heading = view.getByText('Checking Git status');
    expect(view.getAllByRole('button', { name: 'Expand code' })[1]).toHaveTextContent('Count files');
    const more = view.getByRole('button', { name: 'Show more' });
    expect(heading.closest('header')).toContainElement(more);
    expect(more.compareDocumentPosition(view.container.querySelector('[data-code-result]')!))
      .toBe(Node.DOCUMENT_POSITION_FOLLOWING);
    fireEvent.click(more);
    expect(heading.closest('header')).toContainElement(view.getByRole('button', { name: 'Show less' }));
    expect(view.container.querySelector('[data-code-body]')).toBeNull();
  });

  it('limits wrapped output to five visible rows and rechecks streamed text', async () => {
    vi.spyOn(HTMLElement.prototype, 'offsetHeight', 'get').mockImplementation(function (this: HTMLElement) {
      return this.parentElement?.hasAttribute('data-code-result') ? (this.textContent!.length > 100 ? 84 : 70) : 0;
    });
    const trace = (stdout: string) => <IterationTrace whole live iterations={iterations([{ source: 'read()', stdout }])} />;
    const view = renderOpenSteps(trace('x'.repeat(150)));
    const more = await view.findByRole('button', { name: 'Show more' });
    const output = view.container.querySelector('[data-code-result]')!;
    expect(output).toHaveClass('max-h-[5lh]');
    fireEvent.click(more);
    expect(output).not.toHaveClass('max-h-[5lh]');
    fireEvent.click(view.getByRole('button', { name: 'Show less' }));
    expect(output).toHaveClass('max-h-[5lh]');
    view.rerender(trace('short'));
    await waitFor(() => expect(view.queryByRole('button', { name: 'Show more' })).toBeNull());
  });

  it('opens code at its final size without measuring each fold', () => {
    const forms = [{ source: 'first()' }, { source: 'second()' }];
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations(forms)} />);
    const buttons = view.getAllByRole('button', { name: 'Expand code' });
    const bounds = vi.spyOn(HTMLElement.prototype, 'getBoundingClientRect');
    try {
      for (const button of buttons) fireEvent.click(button);
      expect(view.container.querySelectorAll('[data-code-body]')).toHaveLength(2);
      const measured = bounds.mock.contexts.some((node) =>
        node instanceof HTMLElement && node.closest('[data-execution-code]'),
      );
      expect(measured).toBe(false);
    } finally {
      bounds.mockRestore();
    }
  });

  it('opens code and long output independently for each execution', () => {
    const forms = [
      { source: 'first()', stdout: '1\n2\n3\n4\n5\nfirst tail' },
      { source: 'second()', stdout: 'x'.repeat(10000) + 'second tail' },
    ];
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations(forms)} />);
    expect(view.queryByRole('tab', { name: 'Code' })).toBeNull();
    expect(view.container.querySelector('[data-code-body]')).toBeNull();
    expect(view.container.textContent).not.toContain('tail');
    fireEvent.click(view.getAllByRole('button', { name: 'Expand code' })[1]);
    expect(view.container.textContent).toContain('second()');
    expect(view.container.textContent).not.toContain('first()');
    fireEvent.click(view.getAllByRole('button', { name: 'Show more' })[0]);
    expect(view.container.textContent).toContain('first tail');
    expect(view.container.textContent).not.toContain('second tail');
    fireEvent.click(view.getByRole('button', { name: 'Show less' }));
    expect(view.container.textContent).not.toContain('first tail');
    expect(view.container.textContent).toContain('second()');
    fireEvent.click(view.getByRole('button', { name: 'Collapse code' }));
    expect(view.container.querySelector('[data-code-body]')).toBeNull();
  });

  it('opens output without mounting source and omits unavailable tabs', () => {
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([{
      source: 'print(42)', stdout: '42', activity: activity('succeeded', 'Search'),
    }])} />);
    expect(view.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
    expect(view.queryByRole('tab', { name: 'Thinking' })).toBeNull();
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    expect(view.getByText('42')).toBeVisible();
    expect(view.container.querySelector('[data-code-body]')).toBeNull();
    fireEvent.click(view.getByRole('button', { name: 'Expand code' }));
    expect(view.container.querySelector('[data-code-body]')).toHaveTextContent('print(42)');
    expect(view.container.querySelector('[data-code-result]')).toHaveTextContent('42');
  });

  it.each(['Toy', undefined])('renders the gateway runtime block with language label %s', (language) => {
    const source = runtimeBlock.iterations[0].forms[0];
    expect(source.block_kind).toBe('code');
    const form: TranscriptForm = {
      ...source,
      block_kind: source.block_kind as TranscriptForm['block_kind'],
      display_language: language === undefined ? undefined : source.display_language,
    };
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations([form])} />);
    fireEvent.click(view.getByRole('button', { name: 'Expand code' }));
    const code = view.getByRole('group', { name: language ? `${language} code` : 'Code' });
    expect(code).toHaveTextContent('set');
    expect(view.queryByLabelText('python code', { exact: false })).not.toBeInTheDocument();
  });

  // #224: exercise the real event reducer, not only forms with hand-written totals.
  it.each([33, 116])('sums %s streamed executions in a collapsed group', (count) => {
    let turn = reduceRunningTurnEvent(null, { type: 'turn.started' } as SseEvent);
    for (let index = 0; index < count; index++) {
      // The gateway puts all these steps into one run.
      const owner = { iteration: index + 1, form_index: 0, run: { head: 1, kind: 'steps' } };
      turn = reduceRunningTurnEvent(turn, {
        ...owner,
        type: 'block.started',
        code: `read_file_${index + 1}()`,
      } as SseEvent);
      turn = reduceRunningTurnEvent(turn, {
        ...owner,
        type: 'block.activity',
        activity: activity('succeeded', `Read file ${index + 1}`),
      } as SseEvent);
      turn = reduceRunningTurnEvent(turn, {
        ...owner,
        type: 'block.output',
        duration_ms: 100,
      } as SseEvent);
      turn = reduceRunningTurnEvent(turn, {
        ...owner,
        type: 'iteration.completed',
      } as SseEvent);
    }
    turn = reduceRunningTurnEvent(turn, { type: 'turn.completed' } as SseEvent);
    expect(turn?.iterations.flatMap((iteration) => iteration.forms ?? [])).toHaveLength(count);
    const view = renderOpenSteps(<IterationTrace whole iterations={turn!.iterations} />);
    const duration = `${(count / 10).toFixed(1)}s`;
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    const code = view.container.querySelector('[data-execution-code]')!;
    // The digest row totals the time; CODE prints none.
    expect(code).not.toHaveTextContent(duration);
    expect(view.getByRole('button', { name: /Collapse steps/ }).parentElement).toHaveTextContent(duration);
    expect(view.getByRole('tab', { name: 'Output', selected: true })).toBeVisible();
    // The digest row counts the steps; the band under it does not repeat the count.
    expect(
      view.getByRole('button', { name: new RegExp(`Collapse steps:.*${count} observations`) }),
    ).toBeVisible();
    fireEvent.click(view.getByRole('tab', { name: 'Activity' }));
    expect(view.getByRole('tab', { name: 'Activity' })).toHaveTextContent(/^Activity$/);
  });

  // User report: a page of the transcript held a run without its head step, so two
  // digests sat next to each other with nothing between them. They read as one.
  it('joins a run without its head step to the digest before it', () => {
    const step = (position: number, head: number, prose?: string): TranscriptIteration => ({
      id: `s${position}`,
      position,
      assistant_prose: prose,
      run: { head, kind: 'steps' },
      forms: [
        { source: `read(${position})`, duration_ms: 10, activity: activity('succeeded', 'Read') },
      ],
    });
    const view = renderOpenSteps(
      <IterationTrace whole iterations={[step(1, 1, 'A note.'), step(3, 3), step(4, 3)]} />,
    );
    expect(view.getAllByRole('button', { name: /Collapse steps:/ })).toHaveLength(1);
    expect(view.getByRole('button', { name: /Collapse steps:.*3 observations/ })).toBeVisible();
  });

  it('keeps prose outside the digest while live and after completion', () => {
    const rows: TranscriptIteration[] = ['Checking files.', 'Trying again.', 'Checking the worker.'].map(
      (assistant_prose, index) => ({
        position: index + 1, assistant_prose, run: { head: index + 1, kind: 'steps' },
        forms: [{ source: 'ls()', step_title: index === 0 ? 'Check files' : undefined }],
      }),
    );
    const view = render(<IterationTrace whole live iterations={rows} />);
    const check = () => {
      expect(view.getByText('Checking files.')).toBeVisible();
      expect(view.getByText('Trying again.')).toBeVisible();
      expect(view.getByText('Checking the worker.')).toBeVisible();
      fireEvent.click(view.getByRole('button', { name: /Expand steps/ }));
      const output = view.container.querySelectorAll('[data-execution-result]');
      expect(output).toHaveLength(3);
      expect(output[0]).toHaveTextContent('Check files');
      expect(output[1]).not.toHaveTextContent('Trying again.');
      expect(output[2]).not.toHaveTextContent('Checking the worker.');
      expect(view.getByText('Trying again.')).toBeVisible();
      fireEvent.click(view.getByRole('button', { name: /Collapse steps/ }));
    };
    check();
    view.rerender(<IterationTrace whole iterations={rows} />);
    check();
  });

  it('places progress between operations only in Activity', () => {
    const rows: TranscriptIteration[] = [1, 2].map(position => ({
      position, run: { head: position, kind: 'steps' },
      forms: [{ source: 'ls()', activity: activity('succeeded', 'Search'),
        step_title: position === 1 ? 'Check files' : undefined,
        comment: position === 2 ? 'Checking paths.' : undefined }],
    }));
    const view = renderOpenSteps(<IterationTrace whole iterations={rows} />);
    expect(view.getAllByRole('button', { name: /Collapse steps/ })).toHaveLength(1);
    const groups = view.getAllByLabelText('Operation groups');
    const note = view.getByText('Checking paths.');
    expect(groups[0].compareDocumentPosition(note) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    expect(note.compareDocumentPosition(groups[1]) & Node.DOCUMENT_POSITION_FOLLOWING).toBeTruthy();
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    expect(view.queryByText('Checking paths.')).toBeNull();
  });

  it('keeps retries and batches under one public title until the goal changes', () => {
    const rows: TranscriptIteration[] = Array.from({ length: 51 }, (_, index) => ({
      id: String(index + 1), position: index + 1,
      run: { head: index + 1, kind: 'steps' },
      assistant_prose: index === 1 ? 'Retrying the search.' : undefined,
      forms: [{
        source: `read(${index})`,
        step_title: index === 0 ? 'Search logs' : index === 50 ? 'Verify totals' : undefined,
        error: index === 0 ? 'timeout' : undefined,
        duration_ms: 10,
      }],
    }));
    const view = renderOpenSteps(<IterationTrace whole iterations={rows} />);
    const headers = view.getAllByRole('button', { name: /Collapse steps:/ });
    expect(headers).toHaveLength(2);
    expect(headers[0]).toHaveTextContent('Search logs');
    expect(headers[0].parentElement).toHaveTextContent('500ms');
    expect(headers[1]).toHaveTextContent('Verify totals');
    fireEvent.click(view.getAllByRole('tab', { name: 'Output' })[0]);
    expect(view.getByText('Retrying the search.').closest('[data-execution-result]')).toBeNull();
  });

  it('does not label a partially timed group as a measured total', () => {
    // #224: a missing measurement is not a zero-duration execution.
    const view = renderOpenSteps(
      <IterationTrace
        whole
        iterations={iterations([
          { source: 'measured()', duration_ms: 500 },
          { source: 'untimed()' },
        ])}
      />,
    );
    expect(view.container.querySelector('[data-execution-code]')).not.toHaveTextContent(
      /500ms|<1ms/,
    );
  });

  it.each([false, true])(
    'groups consecutive raw outputs in order (across iterations: %s)',
    (split) => {
      const forms = [
        { source: 'first()', stdout: 'first output\nsecond line', duration_ms: 10 },
        { source: 'second()', stdout: 'last output', duration_ms: 20 },
      ];
      const original = JSON.stringify(forms);
      const view = renderOpenSteps(
        <IterationTrace
          whole
          iterations={
            split
              ? forms.map((form, index) => ({
                  id: String(index),
                  position: index + 1,
                  run: { head: 1, kind: 'steps' as const },
                  forms: [form],
                }))
              : iterations(forms)
          }
        />,
      );
      expect(view.getByRole('tab', { name: 'Output', selected: true })).not.toHaveTextContent(/\d/);
      const bodies = view.container.querySelectorAll('[data-code-result]');
      expect([...bodies].map((body) => body.textContent)).toEqual(['first output\nsecond line', 'last output']);
      fireEvent.click(view.getAllByRole('button', { name: 'Expand code' })[1]);
      expect(bodies[1].closest('[data-execution-result]')).toHaveTextContent('second()');
      expect(bodies[0].closest('[data-execution-result]')).not.toHaveTextContent('second()');
      expect(JSON.stringify(forms)).toBe(original);
    },
  );

  it('keeps the same Output tab and open code when the first stdout arrives', () => {
    const trace = (stdout?: string) => (
      <IterationTrace whole live iterations={[{
        id: 'one', thinking: 'Check the result.', forms: [{ source: 'check()', stdout }],
      }]} />
    );
    const view = renderOpenSteps(trace());
    const output = view.getByRole('tab', { name: 'Output' });
    expect(view.queryByRole('tab', { name: 'Code' })).toBeNull();
    fireEvent.click(output);
    fireEvent.click(view.getByRole('button', { name: 'Expand code' }));
    const body = view.container.querySelector('[data-code-body]');
    expect(body).toHaveTextContent('check()');
    view.rerender(trace('done'));
    expect(view.getByRole('tab', { name: 'Output', selected: true })).toBe(output);
    expect(view.container.querySelector('[data-code-body]')).toBe(body);
    expect(view.getByText('done')).toBeVisible();
    expect(view.queryByRole('tab', { name: 'Code' })).toBeNull();
  });

  it('keeps one result open as more stdout arrives', () => {
    const first = { source: 'first()', stdout: 'first output\n', duration_ms: 10 };
    const second = { source: 'second()' };
    const view = renderOpenSteps(<IterationTrace whole live iterations={iterations([first, second])} />);
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    fireEvent.click(view.getAllByRole('button', { name: 'Expand code' })[0]);
    view.rerender(
      <IterationTrace
        whole
        live
        iterations={iterations([first, { ...second, stdout: 'last output\n', duration_ms: 20 }])}
      />,
    );
    expect(view.getByRole('tab', { name: 'Output', selected: true })).not.toHaveTextContent(/\d/);
    expect(view.container.textContent).toContain('first output');
    expect(view.container.textContent).toContain('last output');
    expect(view.container.querySelector('[data-code-body]')).toHaveTextContent('first()');
    expect(view.container.textContent).not.toContain('second()');
  });

  it('pairs stdout without hiding failure status or creating empty cards', () => {
    const view = renderOpenSteps(
      <IterationTrace
        whole
        iterations={iterations([
          { source: 'first()', stdout: 'first output', duration_ms: 10 },
          { source: 'empty()', stdout: '\n', duration_ms: 10 },
          { source: 'fail()', error: { message: 'Operation failed' } },
          { source: 'last()', stdout: 'last output', duration_ms: 10 },
        ])}
      />,
    );
    // Regression #181: the failure count stays visible while reading output.
    const toggle = view.getByRole('tab', { name: 'Failures' });
    expect(toggle).toHaveTextContent(/^Failures$/);
    expect(view.queryByText('Operation failed')).toBeNull();
    expect(view.container.textContent).not.toContain('fail()');
    expect(view.getByRole('tab', { name: 'Output' })).not.toHaveTextContent(/\d/);
    expect(view.container.textContent).toContain('first output');
    expect(view.container.textContent).toContain('last output');
    fireEvent.click(view.getAllByRole('button', { name: 'Expand code' })[2]);
    expect(view.queryByText('Operation failed')).toBeNull();
    fireEvent.click(toggle);
    expect(view.getByText('Operation failed')).toBeVisible();
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    expect(view.queryByText('Operation failed')).toBeNull();
  });

  it('opens source above raw output and switches back to activity', () => {
    const view = renderOpenSteps(
      <IterationTrace
        whole
        iterations={iterations([
          {
            source: 'print(42)\nprint(43)',
            stdout: 'out-42\nout-43',
            duration_ms: 57,
            activity: activity('succeeded', 'first stage'),
          },
        ])}
      />,
    );
    fireEvent.click(view.getByRole('tab', { name: 'Output' }));
    fireEvent.click(view.getByRole('button', { name: 'Expand code' }));
    const band = view.container.querySelector('[data-execution-code]')!;
    expect(band.querySelector('[data-code-node]')).toBeNull();
    expect(band.textContent).toContain('print(42)');
    expect(band.textContent).not.toContain('out-42');
    expect(band.querySelector('summary, details')).toBeNull();
    // User report: CODE carried a time and a copy icon. Only the digest row says the time.
    expect(band.textContent).not.toContain('57ms');
    expect(view.queryByRole('button', { name: 'Copy code' })).toBeNull();
    fireEvent.click(view.getByRole('button', { name: 'Collapse code' }));
    expect(view.container.querySelector('[data-code-result]')?.textContent).toBe('out-42\nout-43');
    expect(view.container.querySelector('[data-code-body]')).toBeNull();
    fireEvent.click(view.getByRole('tab', { name: 'Activity' }));
    expect(view.container.querySelector('[data-code-result]')).toBeNull();
    expect(view.container.textContent).toContain('first stage');
  });

  it.each(['inline', 'history', 'mixed'] as const)(
    'joins every %s receipt into the same Activity band and operation list',
    (mode) => {
      const forms = [2, 2, 3].map((count, index) => {
        const receipt = activity('succeeded', `stage ${index + 1}`);
        receipt.counts.succeeded = count;
        receipt.rows = Array.from({ length: count }, (_, row) => ({
          ...receipt.rows[0],
          id: `call-${row}`,
          sequence: row,
          summary: `stage ${index + 1}, operation ${row + 1}`,
        }));
        if (mode === 'history' || (mode === 'mixed' && index !== 1)) {
          receipt.history = {
            id: `12345678-1234-1234-1234-12345678901${index}`,
            revision: 1,
            total: count,
            after: 0,
            next_after: null,
          };
        }
        return { source: `stage_${index + 1}()`, duration_ms: 10, activity: receipt };
      });
      const original = JSON.stringify(forms);
      const data = forms.map((form, index) => ({
        id: String(index),
        position: index + 1,
        run: { head: 1, kind: 'steps' as const },
        forms: [form],
      }));
      const view = renderOpenSteps(<IterationTrace whole iterations={data} />);
      expect(view.getAllByRole('tab', { name: 'Output' })).toHaveLength(1);
      expect(view.getByRole('button', { name: /Collapse steps:.*7 observations/ })).toBeVisible();
      const toggle = view.getByRole('tab', { name: 'Activity', selected: true });
      expect(toggle).toHaveTextContent(/^Activity$/);
      expect(view.getAllByRole('list', { name: 'Operation groups' })).toHaveLength(1);
      fireEvent.click(view.getByRole('button', { name: /Search ×7/ }));
      const rows = [...view.container.querySelectorAll('[data-activity-row]')];
      expect(rows).toHaveLength(7);
      expect(new Set(rows.map((row) => row.getAttribute('data-activity-row'))).size).toBe(7);
      expect(rows.map((row) => row.textContent)).toEqual(
        forms.flatMap((form) =>
          form.activity.rows.map((row) => expect.stringContaining(row.summary)),
        ),
      );
      view.rerender(<IterationTrace whole iterations={data} />);
      expect(view.getAllByRole('tab', { name: 'Activity', selected: true })).toHaveLength(1);
      expect(view.getByRole('button', { name: /Search ×7/ })).toHaveAttribute(
        'aria-expanded',
        'true',
      );
      expect(JSON.stringify(forms)).toBe(original);
    },
  );

  it('preserves ordered stages and scopes repeated invocation ids without changing wire data', () => {
    const forms = [
      {
        source: 'first()',
        duration_ms: 500,
        activity: activity('succeeded', 'first stage'),
      },
      {
        source: 'second()',
        duration_ms: 700,
        activity: activity('succeeded', 'second stage'),
      },
    ];
    const original = JSON.stringify(forms);
    const view = renderOpenSteps(<IterationTrace whole iterations={iterations(forms)} />);
    expect(view.queryByRole('button', { name: 'Expand execution trace' })).toBeNull();
    fireEvent.click(view.getByRole('button', { name: /Search ×2/ }));
    const rows = [...view.container.querySelectorAll('[data-activity-row]')];
    expect(rows).toHaveLength(2);
    expect(rows.map((row) => row.getAttribute('data-activity-row'))).toEqual([
      '0:same-id',
      '1:same-id',
    ]);
    expect(rows[0].textContent).toContain('first stage');
    expect(rows[1].textContent).toContain('second stage');
    expect(JSON.stringify(forms)).toBe(original);
  });

  it.each([{ comment: 'A separate step' }, { display_language: 'bash' }, { tag: 'user-bash' }])(
    'does not group across a semantic boundary %j',
    (boundary) => {
      const view = renderOpenSteps(
        <IterationTrace
          whole
          iterations={iterations([
            { source: 'first()', duration_ms: 1 },
            { source: 'second()', duration_ms: 1, ...boundary },
          ])}
        />,
      );
      if ('comment' in boundary) fireEvent.click(view.getByRole('tab', { name: 'Output' }));
      expect(view.container.querySelectorAll('[data-execution-code]')).toHaveLength(2);
    },
  );
});

it('separates legacy Astra notes without repeating progress as the step title', () => {
  const view = renderOpenSteps(<IterationTrace whole iterations={[{
    id: 'notes', model: 'gpt-6.3-astra', assistant_prose: 'Sprawdzam harmonogramy.Jeśli się uda, porównam wyniki.',
    forms: [{ source: 'check()', error: 'failure' }],
  }]} />);
  expect(view.getByText('Sprawdzam harmonogramy.', { selector: 'p' })).toBeVisible();
  expect(view.getByText('Jeśli się uda, porównam wyniki.', { selector: 'p' })).toBeVisible();
  expect(view.getByRole('button', { name: /Collapse steps: Execution failed/ })).toBeVisible();
});
