// @vitest-environment jsdom
import { cleanup, fireEvent, render, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import { StepTrace } from './ChatContent';
import { iconSize } from '@/lib/ui/classes';
import runtimeBlock from '../../../../../contract/fixtures/runtime-block.json';
import { renderOpenSteps } from './trace-harness';
import type { ActivityProjection, StepBlock } from '@/lib/wire.generated';
import { storySteps, type StoryStep } from '@/test-data/steps';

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
const titled = (state: 'running' | 'succeeded', headline: string) => {
  const result = activity(state, headline);
  result.rows[0].presentation = { headline, summary: '', content: [] };
  return result;
};
const iterations = (forms: Partial<StepBlock>[]): StoryStep[] => [
  { id: 'one', position: 1, blocks: forms },
];
afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
});

describe('execution grouping', () => {
  it('starts the step panel at the text line and keeps tab weights stable when selected', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{ status: 'failed',
      code: 'assert x', error: 'AssertionError: x',
    }]))} />);
    const tabs = view.getAllByRole('tab');
    const weights = () => tabs.map(tab => [...tab.classList].filter(name => name.startsWith('emphasis-')));
    const before = weights();
    fireEvent.click(view.getByRole('tab', { name: 'Code' }));
    expect(weights()).toEqual(before);
    const group = view.getByRole('tablist').closest('[data-slot="tabs"]');
    expect(group?.className).not.toMatch(/(^| )[mp]l-/);
    expect(group).toContainElement(view.getByRole('tabpanel'));
  });

  it.each([
    { language: 'javascript', code: "a = 'ż'\nb = await show(id=1)\nprint(b)\ndone()", failed: 'await show(id=1)', rows: ['2'], near: 'print(b)', far: 'done()' },
    { language: 'clojure', code: '(def a 1)\n(let [b 0]\n  (/ a b))\n(prn a)\n(done)', failed: '(let [b 0]\n  (/ a b))', rows: ['2', '3'], near: '(prn a)', far: '(done)' },
  ])('shows a $language error under the code that failed', ({ language, code, failed, rows, near, far }) => {
    const size = (text: string) => new TextEncoder().encode(text).length;
    const start = size(code.slice(0, code.indexOf(failed)));
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{ status: 'failed',
      code, display_code: `formatted\n\n${code}`, display_language: language, block_kind: 'code',
      activity: activity('failed', 'Search'), error: 'Error: bad call',
      result_detail: { span: { start, end: start + size(failed) } },
    }]))} />);
    expect(view.queryByRole('tab', { name: 'Failures' })).toBeNull();
    const marks = () => [...view.getByRole('tabpanel').querySelectorAll('[data-code-mark]')];
    const check = () => {
      expect(marks().map((mark) => mark.getAttribute('data-code-mark'))).toEqual(rows);
      // User request: only the failed expression has a background, and the error stands at its right.
      const painted = marks().map((mark) => [...mark.querySelectorAll('.bg-err-surface')].map((part) => part.textContent).join(''));
      expect(painted).toEqual(failed.split('\n').map((line) => line.trim()));
      for (const mark of marks()) expect(mark).not.toHaveClass('bg-err-surface');
      expect(marks().at(-1)?.querySelector('[data-code-note]')).toHaveTextContent('Error: bad call');
      expect(view.getAllByText('Error: bad call')).toHaveLength(1);
      expect(view.getByRole('tabpanel')).toHaveTextContent(near);
      // User request: failed code looks like all other code, without line numbers.
      expect(view.getByRole('tabpanel').querySelector('[data-code-number]')).toBeNull();
    };
    // User request: the error stands in Code only, and a failed step opens there.
    expect(view.getByRole('tab', { name: 'Code', selected: true })).toBeVisible();
    check();
    fireEvent.click(view.getByRole('tab', { name: 'Activity' }));
    expect(marks()).toEqual([]);
    expect(view.queryByText('Error: bad call')).toBeNull();
    fireEvent.click(view.getByRole('tab', { name: 'Code' }));
    check();
    expect(view.getByRole('tabpanel')).toHaveTextContent(far);
    expect(view.getByRole('tabpanel')).not.toHaveTextContent('formatted');
  });

  // User request: show the code where it broke, not only the call in the block.
  it.each([
    { outside: { name: 'inner', path: 'src/lib.py', text: "def inner(row):\n    value = row['a']\n    return value", start_line: 9, line: 10 },
      place: 'in inner, src/lib.py:10', failed: "    value = row['a']" },
    { outside: { name: 'old', text: 'def old(row):\n    return row[0]', start_line: 1, line: 2 },
      place: 'in old', failed: '    return row[0]' },
  ])('shows the code outside the block that failed: $place', ({ outside, place, failed }) => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{ status: 'failed',
      code: 'inner({})', block_kind: 'code', error: "KeyError: 'a'",
      result_detail: { span: { start: 0, end: 9 }, outside },
    }]))} />);
    const code = view.container.querySelector<HTMLElement>('[data-outside-code]')!;
    expect(code.firstElementChild).toHaveTextContent(place);
    expect(code.querySelector('[data-code-number]')).toBeNull();
    const marks = [...code.querySelectorAll('[data-code-mark]')];
    expect(marks.map((mark) => mark.getAttribute('data-code-mark'))).toEqual(['2']);
    expect(marks[0]).toHaveClass('bg-err-surface');
    expect(marks[0].textContent).toContain(failed.trim());
    expect(view.getAllByText("KeyError: 'a'")).toHaveLength(1);
  });

  // User request: code stands on a full-width band, its output on the page below. Both start at the text line.
  it('sets code on a band and its output on the page', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{ code: 'print(42)', stdout: '42' }]))} />);
    const code = view.container.querySelector('[data-execution-code]')!;
    expect(code).toHaveClass('bg-code', 'bleed-band');
    expect(view.container.querySelector('[data-code-result]')?.className).not.toMatch(/(^| )([mp][xl]-|bg-)/);
    // Both boxes clip what leaves them, so they reach the edges of the band.
    expect(code.closest('[data-transcript-part]')).toHaveClass('bleed');
    expect(code.closest('[data-slot="collapsible-content"]')).toHaveClass('bleed');
    for (const row of code.querySelectorAll('code > div')) expect(row.className).not.toMatch(/(^| )p[xl]-/);
  });

  // User report: code scrolled past both sides of the sticky step row and its tabs.
  it('covers the code band with the sticky step row and tabs', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{ code: 'print(42)', stdout: '42' }]))} />);
    expect(view.container.querySelector('[data-digest-row]')).toHaveClass('sticky', 'bg-ink', 'bleed');
    expect(view.getByRole('tablist')).toHaveClass('sticky', 'bg-ink', 'bleed');
  });

  it('shows each diagnostic beside its code', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps([{
      id: 'one', thinking: 'Check the file.', blocks: [{ status: 'failed',
        code: 'print(42)\nfail()', stdout: '42', activity: activity('failed', 'Search'),
        error: 'File unavailable',
      }],
    }])} />);
    expect(view.getByRole('tab', { name: 'Code', selected: true })).toBeVisible();
    const tabs = view.getAllByRole('tab');
    expect(tabs.map((tab) => tab.textContent)).toEqual([
      'Activity', 'Thinking', 'Code',
    ]);
    for (const tab of tabs) {
      expect(tab.querySelector('svg')).toBeTruthy();
      expect(tab).toHaveClass('flex-row');
      expect(tab).not.toHaveClass('flex-col');
    }
    for (const tab of tabs.slice(0, -1)) expect(tab).toHaveClass('after:border-r');
    expect(tabs.at(-1)).not.toHaveClass('after:border-r');
    expect(tabs[2].querySelector('svg.lucide-code-xml')).toBeTruthy();
    const results = view.getByRole('tab', { name: 'Code' });
    expect(results).not.toHaveTextContent(/\d/);
    expect(results).not.toHaveAttribute('title');
    expect(view.getByText('File unavailable')).toBeVisible();
    fireEvent.click(results);
    expect(view.container.querySelector('[data-code-body]')).toHaveTextContent('fail()');
    expect(view.container.querySelector('[data-code-body]')).not.toHaveClass('border-l');
    expect(view.getByRole('tabpanel')).not.toHaveTextContent(/python|2 lines/i);
    expect(view.queryByRole('button', { name: /error details/ })).toBeNull();
    expect(view.getByText('File unavailable')).toBeVisible();
    const printed = view.getByText('42', { selector: '[data-code-result] span' });
    expect(printed).toBeVisible();
    expect(printed.closest('[data-execution-result]')).not.toHaveClass('border-l');
  });

  it('separates output from an error even if the operation has no source', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{ status: 'failed',
      stdout: 'partial output', error: 'Stopped early',
    }]))} />);
    expect(view.getByRole('tab', { name: 'Code', selected: true })).toBeVisible();
    expect(view.getByText('partial output')).toBeVisible();
    expect(view.getByText('Stopped early')).toBeVisible();
  });

  it('puts a caption before the chevron when a completed call has only source and output', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{
      code: 'print(message)', stdout: 'publish failed: Review snapshot took too long.', duration_ms: 67000,
    }]))} />);
    const row = view.getByRole('button', { name: /Collapse steps/ });
    expect(row).toHaveAttribute('title', 'Code execution');
    expect(row.firstElementChild).toHaveTextContent('Code execution');
    expect(row).not.toHaveTextContent(/RAW EXECUTION|publish failed|message/);
    expect(row.parentElement).toHaveTextContent('1m 7s');
  });

  it('labels a running step until an operation starts or the step fails', () => {
    const trace = (form: Partial<StepBlock>) => <StepTrace whole live steps={storySteps(iterations([form]))} />;
    const view = renderOpenSteps(trace({ status: 'running', code: 'wait_for_runner()' }));
    const row = view.getByRole('button', { name: /Running code: 1 running/ });
    expect(row).toHaveTextContent('Running code');
    // User report: no icon and no spinner, the running title shimmers instead.
    expect(row.querySelector('svg:not(.lucide-chevron-right)')).toBeNull();
    expect(view.getByText('Running code')).toHaveClass('shimmer-text');
    view.rerender(trace({ status: 'running', code: 'wait_for_runner()', activity: titled('running', 'Checking runners') }));
    expect(row).toHaveTextContent('Checking runners');
    view.rerender(trace({ status: 'failed', code: 'wait_for_runner()', error: 'private' }));
    expect(row).toHaveTextContent('Execution failed');
    expect(view.getByText('Execution failed')).not.toHaveClass('shimmer-text');
    expect(row).not.toHaveTextContent('private');
  });

  it('names an attach failure before any activity arrived without arguments in its row', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([{ status: 'failed',
      code: 'await attach(filename="private.html")',
      error: 'Unexpected keyword filename',
    }]))} />);
    const row = view.getByRole('button', { name: 'Collapse steps: Attaching file: 1 failed' });
    expect(row).toHaveTextContent('Attaching file');
    expect(row).not.toHaveTextContent('private');
    expect(view.getByRole('tabpanel')).toHaveTextContent('private.html');
  });

  it.each([
    ['rg --files src', 'Listing files', '.lucide-folder'],
    ['grep -n needle src', 'Search needle', '.lucide-search'],
    ['rg -n needle src', 'Search needle', '.lucide-search'],
    ['ripgrep needle src', 'Search needle', '.lucide-search'],
    ['git -C repo grep -n needle', 'Search needle', '.lucide-search'],
    ['git status --short', 'Checking changed files', '.lucide-git-branch'],
    ['xcrun simctl list devices', 'Listing simulators', '.lucide-monitor-smartphone'],
    ['sqlite3 demo.db', 'Using SQLite', '.lucide-database'],
    ['google-chrome --headless --screenshot', 'Taking a screenshot', '.lucide-camera'],
    ['sleep 2; echo done', 'Waiting 2s', '.lucide-clock'],
    ['for f in docs/*; do grep -n needle "$f"; done', 'Search needle', '.lucide-search'],
    ['cargo build -p app', 'Building Rust project', '[data-language-logo=rs]'],
    ['npm run test:layout', 'Testing layout', '.lucide-package'],
    ['npx vite build', 'Building with Vite', '.lucide-package'],
    ['gh run list', 'Listing workflow runs', 'svg[viewBox="0 0 16 16"]'],
    ['node scripts/check.mjs', 'Running check.mjs', '[data-language-logo=js]'],
    ['python3 scripts/check.py', 'Running check.py', '[data-language-logo=py]'],
    ['cua-driver call get_window_state', 'Inspecting a window', '.lucide-mouse-pointer-2'],
    ['vis web --no-open', 'Running Vis web', '.lucide-layout-grid'],
    ['curl -sI https://example.test', 'Checking HTTP headers', '.lucide-globe'],
    ['spel open', 'Running spel', '.lucide-square-terminal'],
  ])('uses the same action and mark for %s in Activity and the digest count', (command, title, mark) => {
    const shell = activity('succeeded', command);
    shell.rows[0].presenter = 'shell';
    shell.rows[0].operation = 'bash';
    shell.rows[0].signal = 'external';
    shell.rows[0].presentation = { headline: 'Shell', summary: '', content: [{ type: 'shell', command: [command], output: [] }] };
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([
      { code: 'check()', activity: shell, stdout: 'done' },
    ]))} />);
    const digest = view.container.querySelector('[data-step-digest]')!;
    expect(digest).toHaveAttribute('title', title);
    expect(digest.querySelector(':scope > svg:not(.lucide-chevron-right)')).toBeNull();
    expect(digest.querySelector('[data-count-pair] ' + mark)).toHaveClass(iconSize.row);
    expect(view.container.querySelector('.activity-icon ' + mark)).toHaveClass(iconSize.row);
    if (command.startsWith('spel')) return;
    const label = view.getByTitle(command);
    if (title.startsWith('Search ')) expect(label.querySelector('code')).toHaveTextContent('needle');
    else if (command.startsWith('node') || command.startsWith('python3')) {
      expect(label.querySelector('code')).toHaveTextContent('check.');
      expect(digest.querySelector('code')).toHaveTextContent('check.');
    }
    else expect(label).toHaveTextContent(title);
  });

  it('keeps every tool in a mixed digest and leads with the command behind its title', () => {
    const trace = (running: number[]) => {
      const state = running.length ? 'running' : 'succeeded';
      const shell = activity(state, '');
      const commands = ['git status --short', 'npm test', 'git log -1', 'osascript -e "display dialog"', 'osascript -e "display dialog"'];
      shell.rows = commands.map((command, i) => ({
        ...shell.rows[0], id: String(i), sequence: i, presenter: 'shell', operation: 'bash', signal: 'external',
        handle_id: i < 3 ? command : 'script', state: running.includes(i) ? 'running' : 'succeeded',
        presentation: { headline: 'Shell', summary: '', content: [{ type: 'shell', command: [command], output: [] }] },
      }));
      shell.counts.running = running.length;
      shell.counts.succeeded = commands.length - running.length;
      return <StepTrace whole live={!!running.length} steps={storySteps(iterations([
        { code: 'check()', activity: shell, status: running.length ? 'running' : 'done' },
      ]))} />;
    };
    const view = render(trace([0, 1]));
    const expectCommand = (title: string, mark: string) => {
      const digest = view.container.querySelector('[data-step-digest]')!;
      expect(digest).toHaveAttribute('title', title);
      const counts = digest.querySelectorAll('[data-count-pair]');
      expect(counts).toHaveLength(3);
      for (const pair of counts) expect(pair).toHaveClass('type-activity-meta');
      expect(counts[0].querySelector(mark)).toHaveClass(iconSize.row);
      for (const [label, icon, n] of [
        ['2 Git commands', '.lucide-git-branch', '2'],
        ['1 npm command', '.lucide-package', '1'],
        ['1 macOS command', '.lucide-layout-grid', '1'],
      ]) {
        expect(digest.getAttribute('aria-label')).toContain(label);
        const pair = digest.querySelector(`[data-count-pair][title="${label}"]`)!;
        expect(pair.querySelector(icon)).toHaveClass(iconSize.row);
        expect(pair.querySelector('[data-count-digits]')).toHaveTextContent(n);
      }
    };
    expectCommand('Checking changed files', '.lucide-git-branch');
    view.rerender(trace([1]));
    expectCommand('Running tests', '.lucide-package');
    view.rerender(trace([]));
    expectCommand('Running AppleScript', '.lucide-layout-grid');
    fireEvent.click(view.container.querySelector('[data-step-digest]')!);
    expectCommand('Running AppleScript', '.lucide-layout-grid');
  });

  it('keeps four counters and previews extra tools independently of the step disclosure', async () => {
    const shell = activity('succeeded', '');
    const commands = ['node -v', 'gh pr list', 'git log', 'npm test', 'git status', 'npm test', 'git diff', 'osascript -e "display dialog"'];
    shell.rows = commands.map((summary, i) => ({
      ...shell.rows[0], id: String(i), sequence: i, presenter: 'shell', operation: 'bash', signal: 'external', summary,
    }));
    shell.counts.succeeded = commands.length;
    const view = render(<StepTrace whole steps={storySteps(iterations([{ code: 'check()', activity: shell }]))} />);
    const digest = view.container.querySelector('[data-step-digest]')!;
    const labels = () => [...digest.querySelectorAll('[data-count-pair]')].map(pair => pair.getAttribute('title'));
    const visible = ['1 macOS command', '3 Git commands', '2 npm commands', '1 Node.js command'];
    expect(labels()).toEqual(visible);
    expect(digest.getAttribute('aria-label')).toContain('1 GitHub command');
    const more = view.getByRole('button', { name: 'More activity counts' });
    expect(more).toHaveTextContent('+1');
    // The extra tools are a disclosure, separate from the last tool's count.
    expect(more).toHaveClass('underline', 'decoration-dotted', 'underline-offset-2');
    expect(more).not.toHaveClass('border-l');
    // The row already gives the disclosure the same gap as the other counts.
    expect(more.closest('[data-digest-row]')).toHaveClass('gap-x-(--layout-gap)');
    expect(more.className).not.toMatch(/\bm[lsx]?-/);
    expect(digest).not.toContainElement(more);
    const details = () => view.queryByRole('dialog', { name: 'More activity counts' });
    fireEvent.pointerEnter(more, { pointerType: 'mouse' });
    await waitFor(() => expect(details()).toHaveTextContent('1 GitHub command'));
    const pair = details()!.querySelector('[data-count-pair]')!;
    expect(pair.querySelector('[data-count-digits]')).toHaveTextContent('1');
    expect(pair.querySelector('.sr-only')).toHaveTextContent('GitHub command');
    expect(details()).not.toHaveTextContent('npm');
    expect(digest).toHaveAttribute('aria-expanded', 'false');
    fireEvent.pointerLeave(more, { pointerType: 'mouse' });
    await waitFor(() => expect(details()).toBeNull());
    fireEvent.click(digest);
    expect(digest).toHaveAttribute('aria-expanded', 'true');
    expect(details()).toBeNull();
    expect(labels()).toEqual(visible);
    fireEvent.click(more);
    expect(details()).toHaveTextContent('1 GitHub command');
    fireEvent.keyDown(details()!, { key: 'Escape' });
    expect(details()).toBeNull();
    expect(digest).toHaveAttribute('aria-expanded', 'true');
    expect(labels()).toEqual(visible);
    // Exactly four tools need no extra control, even when the previous preview was pinned.
    fireEvent.click(more);
    const four = { ...shell, rows: shell.rows.filter(row => row.summary !== 'gh pr list') };
    view.rerender(<StepTrace whole steps={storySteps(iterations([{ code: 'check()', activity: four }]))} />);
    expect(digest.querySelectorAll('[data-count-pair]')).toHaveLength(4);
    expect(details()).toBeNull();
    expect(view.queryByRole('button', { name: 'More activity counts' })).toBeNull();
  });

  it('shows code and output together without a label or a code toggle', () => {
    const shell = activity('succeeded', 'git status --short');
    shell.rows[0].presenter = 'shell';
    shell.rows[0].operation = 'bash';
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([
      { code: 'check()', activity: shell, stdout: '1\n2\n3\n4\n5\n6' },
      { code: 'count()', stdout: 'seven' },
    ]))} />);
    fireEvent.click(view.getByRole('tab', { name: 'Code' }));
    const blocks = view.container.querySelectorAll('[data-execution-result]');
    expect([...blocks].map((block) => block.textContent)).toEqual(['check()1\n2\n3\n4\n5Show more', 'count()seven']);
    expect(blocks[0].querySelector('header')).toBeNull();
    expect(view.queryByRole('button', { name: /(?:Expand|Collapse) code/ })).toBeNull();
    fireEvent.click(view.getByRole('button', { name: 'Show more' }));
    expect(blocks[0]).toHaveTextContent('6');
    expect(view.getByRole('button', { name: 'Show less' })).toBeVisible();
  });

  it('limits wrapped output to five visible rows and rechecks streamed text', async () => {
    vi.spyOn(HTMLElement.prototype, 'offsetHeight', 'get').mockImplementation(function (this: HTMLElement) {
      return this.parentElement?.hasAttribute('data-code-result') ? (this.textContent!.length > 100 ? 84 : 70) : 0;
    });
    const trace = (stdout: string) => <StepTrace whole live steps={storySteps(iterations([{ code: 'read()', stdout }]))} />;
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

  it('opens long output independently for each execution', () => {
    const forms = [
      { code: 'first()', stdout: '1\n2\n3\n4\n5\nfirst tail' },
      { code: 'second()', stdout: 'x'.repeat(10000) + 'second tail' },
    ];
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations(forms))} />);
    expect(view.container.querySelectorAll('[data-code-body]')).toHaveLength(2);
    expect(view.container.textContent).not.toContain('tail');
    fireEvent.click(view.getAllByRole('button', { name: 'Show more' })[0]);
    expect(view.container.textContent).toContain('first tail');
    expect(view.container.textContent).not.toContain('second tail');
    fireEvent.click(view.getByRole('button', { name: 'Show less' }));
    expect(view.container.textContent).not.toContain('first tail');
    expect(view.container.querySelectorAll('[data-code-body]')).toHaveLength(2);
  });

  it.each(['Toy', undefined])('renders the gateway runtime block with language label %s', (language) => {
    const source = runtimeBlock.steps[0].blocks[0];
    expect(source.block_kind).toBe('code');
    const form: Partial<StepBlock> = {
      ...source,
      block_kind: source.block_kind as Partial<StepBlock>['block_kind'],
      display_language: language === undefined ? undefined : source.display_language,
    };
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations([form]))} />);
    const code = view.getByRole('group', { name: language ? `${language} code` : 'Code' });
    expect(code).toHaveTextContent('set');
    expect(view.queryByLabelText('python code', { exact: false })).not.toBeInTheDocument();
  });

  // #224: the group total comes from the recorded block durations.
  it.each([33, 116])('sums %s executions in a collapsed group', (count) => {
    const steps = storySteps(Array.from({ length: count }, (_, index) => ({
      // The gateway puts all these steps into one run.
      run: { head: 1, kind: 'steps' as const },
      blocks: [{
        code: `read_file_${index + 1}()`,
        duration_ms: 100,
        activity: activity('succeeded', `Read file ${index + 1}`),
      }],
    })));
    const view = renderOpenSteps(<StepTrace whole steps={steps} />);
    const duration = `${(count / 10).toFixed(1)}s`;
    fireEvent.click(view.getByRole('tab', { name: 'Code' }));
    const code = view.container.querySelector('[data-execution-code]')!;
    // The digest row totals the time; CODE prints none.
    expect(code).not.toHaveTextContent(duration);
    expect(view.getByRole('button', { name: /Collapse steps/ }).parentElement).toHaveTextContent(duration);
    expect(view.getByRole('tab', { name: 'Code', selected: true })).toBeVisible();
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
    const step = (position: number, head: number, prose?: string): StoryStep => ({
      id: `s${position}`,
      position,
      assistant_prose: prose,
      run: { head, kind: 'steps' },
      blocks: [
        { code: `read(${position})`, duration_ms: 10, activity: activity('succeeded', 'Read') },
      ],
    });
    const view = renderOpenSteps(
      <StepTrace whole steps={storySteps([step(1, 1, 'A note.'), step(3, 3), step(4, 3)])} />,
    );
    expect(view.getAllByRole('button', { name: /Collapse steps:/ })).toHaveLength(1);
    expect(view.getByRole('button', { name: /Collapse steps:.*3 observations/ })).toBeVisible();
  });

  it('opens a digest under each prose note, live and after completion', () => {
    const rows: StoryStep[] = [1, 2, 3, 4].map((position) => ({
      position,
      assistant_prose: position === 1 ? 'Checking files.' : position === 3 ? 'Now the worker.' : undefined,
      run: { head: position < 3 ? 1 : 3, kind: 'steps' },
      blocks: [{ code: `read(${position})`, activity: titled('succeeded', `Reads part ${position}`) }],
    }));
    const view = render(<StepTrace whole live steps={storySteps(rows)} />);
    const check = () => {
      const digests = view.getAllByRole('button', { name: /Expand steps/ });
      expect(digests).toHaveLength(2);
      expect(digests[0]).toHaveTextContent('Reads part 2');
      expect(digests[1]).toHaveTextContent('Reads part 4');
      const prose = view.getByText('Now the worker.');
      expect(prose).toBeVisible();
      expect(digests[0].compareDocumentPosition(prose)).toBe(Node.DOCUMENT_POSITION_FOLLOWING);
      expect(prose.compareDocumentPosition(digests[1])).toBe(Node.DOCUMENT_POSITION_FOLLOWING);
    };
    check();
    view.rerender(<StepTrace whole steps={storySteps(rows)} />);
    check();
  });

  it('names a digest by its tools before a thinking heading', () => {
    const view = renderOpenSteps(<StepTrace whole steps={storySteps([{
      thinking: '**Planning the search**',
      blocks: [{ code: 'ls()', activity: titled('succeeded', 'Search files') }],
    }])} />);
    expect(view.getByRole('button', { name: /Collapse steps: Search files/ })).toBeVisible();
  });

  it.each([false, true])(
    'groups consecutive raw outputs in order (across iterations: %s)',
    (split) => {
      const forms = [
        { code: 'first()', stdout: 'first output\nsecond line', duration_ms: 10 },
        { code: 'second()', stdout: 'last output', duration_ms: 20 },
      ];
      const original = JSON.stringify(forms);
      const view = renderOpenSteps(
        <StepTrace
          whole
          steps={
            storySteps(split
              ? forms.map((form, index) => ({
                  id: String(index),
                  position: index + 1,
                  run: { head: 1, kind: 'steps' as const },
                  blocks: [form],
                }))
              : iterations(forms))
          }
        />,
      );
      expect(view.getByRole('tab', { name: 'Code', selected: true })).not.toHaveTextContent(/\d/);
      const bodies = view.container.querySelectorAll('[data-code-result]');
      expect([...bodies].map((body) => body.textContent)).toEqual(['first output\nsecond line', 'last output']);
      expect(bodies[1].closest('[data-execution-result]')).toHaveTextContent('second()');
      expect(bodies[0].closest('[data-execution-result]')).not.toHaveTextContent('second()');
      expect(JSON.stringify(forms)).toBe(original);
    },
  );

  it('keeps the same Code tab and open code when the first stdout arrives', () => {
    const trace = (stdout?: string) => (
      <StepTrace whole live steps={storySteps([{
        id: 'one', thinking: 'Check the result.', blocks: [{ code: 'check()', stdout }],
      }])} />
    );
    const view = renderOpenSteps(trace());
    const output = view.getByRole('tab', { name: 'Code' });
    fireEvent.click(output);
    const body = view.container.querySelector('[data-code-body]');
    expect(body).toHaveTextContent('check()');
    view.rerender(trace('done'));
    expect(view.getByRole('tab', { name: 'Code', selected: true })).toBe(output);
    expect(view.container.querySelector('[data-code-body]')).toBe(body);
    expect(view.getByText('done')).toBeVisible();
  });

  it('keeps one result open as more stdout arrives', () => {
    const first = { code: 'first()', stdout: 'first output\n', duration_ms: 10 };
    const second = { code: 'second()' };
    const view = renderOpenSteps(<StepTrace whole live steps={storySteps(iterations([first, second]))} />);
    fireEvent.click(view.getByRole('tab', { name: 'Code' }));
    view.rerender(
      <StepTrace
        whole
        live
        steps={storySteps(iterations([first, { ...second, stdout: 'last output\n', duration_ms: 20 }]))}
      />,
    );
    expect(view.getByRole('tab', { name: 'Code', selected: true })).not.toHaveTextContent(/\d/);
    expect(view.container.textContent).toContain('first output');
    expect(view.container.textContent).toContain('last output');
    expect(view.container.querySelector('[data-code-body]')).toHaveTextContent('first()');
  });

  it('pairs stdout without hiding failure status or creating empty cards', () => {
    const view = renderOpenSteps(
      <StepTrace
        whole
        steps={storySteps(iterations([
          { code: 'first()', stdout: 'first output', duration_ms: 10 },
          { code: 'empty()', stdout: '\n', duration_ms: 10 },
          { status: 'failed', code: 'fail()', error: 'Operation failed' },
          { code: 'last()', stdout: 'last output', duration_ms: 10 },
        ]))}
      />,
    );
    // Regression #181: the failure count stays visible while reading output.
    expect(view.getByText('Operation failed')).toBeVisible();
    expect(view.getByRole('tab', { name: 'Code' })).not.toHaveTextContent(/\d/);
    expect(view.container.textContent).toContain('first output');
    expect(view.container.textContent).toContain('last output');
  });

  it('opens source above raw output and switches back to activity', () => {
    const view = renderOpenSteps(
      <StepTrace
        whole
        steps={storySteps(iterations([
          {
            code: 'print(42)\nprint(43)',
            stdout: 'out-42\nout-43',
            duration_ms: 57,
            activity: activity('succeeded', 'first stage'),
          },
        ]))}
      />,
    );
    fireEvent.click(view.getByRole('tab', { name: 'Code' }));
    const band = view.container.querySelector('[data-execution-code]')!;
    expect(band.querySelector('[data-code-node]')).toBeNull();
    expect(band.textContent).toContain('print(42)');
    expect(band.textContent).not.toContain('out-42');
    expect(band.querySelector('summary, details')).toBeNull();
    // User report: CODE carried a time and a copy icon. Only the digest row says the time.
    expect(band.textContent).not.toContain('57ms');
    expect(view.queryByRole('button', { name: 'Copy code' })).toBeNull();
    expect(view.container.querySelector('[data-code-result]')?.textContent).toBe('out-42\nout-43');
    fireEvent.click(view.getByRole('tab', { name: 'Activity' }));
    expect(view.container.querySelector('[data-code-result]')).toBeNull();
    expect(view.container.textContent).toContain('first stage');
  });

  it('joins the receipts of several blocks into one Activity band and operation list', () => {
    const forms = [2, 2, 3].map((count, index) => {
      const receipt = activity('succeeded', `stage ${index + 1}`);
      receipt.rows[0].operation = 'ls';
      receipt.counts.succeeded = count;
      receipt.rows = Array.from({ length: count }, (_, row) => ({
        ...receipt.rows[0],
        id: `call-${row}`,
        sequence: row,
        summary: `stage ${index + 1}, operation ${row + 1}`,
      }));
      return { code: `stage_${index + 1}()`, duration_ms: 10, activity: receipt };
    });
    const original = JSON.stringify(forms);
    const data = forms.map((form, index) => ({
      id: String(index),
      position: index + 1,
      run: { head: 1, kind: 'steps' as const },
      blocks: [form],
    }));
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(data)} />);
    expect(view.getAllByRole('tab', { name: 'Code' })).toHaveLength(1);
    expect(view.getByRole('button', { name: /Collapse steps:.*7 observations/ })).toBeVisible();
    const toggle = view.getByRole('tab', { name: 'Activity', selected: true });
    expect(toggle).toHaveTextContent(/^Activity$/);
    expect(view.getAllByRole('list', { name: 'Operation groups' })).toHaveLength(1);
    fireEvent.click(view.getByRole('button', { name: /^List/ }));
    const rows = [...view.container.querySelectorAll('[data-activity-row]')];
    expect(rows).toHaveLength(7);
    expect(new Set(rows.map((row) => row.getAttribute('data-activity-row'))).size).toBe(7);
    expect(rows.map((row) => row.textContent)).toEqual(
      forms.flatMap((form) =>
        form.activity.rows.map((row) => expect.stringContaining(row.summary)),
      ),
    );
    view.rerender(<StepTrace whole steps={storySteps(data)} />);
    expect(view.getAllByRole('tab', { name: 'Activity', selected: true })).toHaveLength(1);
    expect(view.getByRole('button', { name: /^List/ })).toHaveAttribute(
      'aria-expanded',
      'true',
    );
    expect(JSON.stringify(forms)).toBe(original);
  });

  it('preserves ordered stages and scopes repeated invocation ids without changing wire data', () => {
    const forms = [
      {
        code: 'first()',
        duration_ms: 500,
        activity: activity('succeeded', 'first stage'),
      },
      {
        code: 'second()',
        duration_ms: 700,
        activity: activity('succeeded', 'second stage'),
      },
    ];
    for (const form of forms) form.activity.rows[0].operation = 'ls';
    const original = JSON.stringify(forms);
    const view = renderOpenSteps(<StepTrace whole steps={storySteps(iterations(forms))} />);
    expect(view.queryByRole('button', { name: 'Expand execution trace' })).toBeNull();
    fireEvent.click(view.getByRole('button', { name: /^List/ }));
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

  it.each([{ display_language: 'bash' }, { tag: 'user-bash' }])(
    'does not group across a semantic boundary %j',
    (boundary) => {
      const view = renderOpenSteps(
        <StepTrace
          whole
          steps={storySteps(iterations([
            { code: 'first()', duration_ms: 1 },
            { code: 'second()', duration_ms: 1, ...boundary },
          ]))}
        />,
      );
      expect(view.container.querySelectorAll('[data-execution-code]')).toHaveLength(2);
    },
  );
});
