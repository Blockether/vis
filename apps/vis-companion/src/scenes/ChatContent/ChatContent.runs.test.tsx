// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, renderHook } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import runs from '../../../../../contract/fixtures/trace-runs.json';
import { useTranscriptFold } from '@/lib/transcript-fold';
import { AgentTeam } from '@/components/AgentTeam/AgentTeam';
import { StepTrace } from './ChatContent';
import { renderOpenSteps } from './trace-harness';
import { storySteps, type StoryStep } from '@/test-data/steps';
import { iterationAttachment } from '@/test-wire';

afterEach(cleanup);

// The gateway owns the runs of a turn (`contract/fixtures/trace-runs.json`). The Companion
// paints one digest per run and has no grouping rule of its own.
describe('gateway runs', () => {
  const steps = (name: string, withRuns: boolean): StoryStep[] => {
    const found = runs.cases.find((item) => item.name === name)!;
    return found.steps.map((step, index) => ({
      ...(step as StoryStep),
      ...(withRuns ? { run: found.runs[index] as StoryStep['run'] } : {}),
    }));
  };
  const digests = (root: HTMLElement) => root.querySelectorAll('button[data-step-digest]').length;

  it('mounts visible steps first and cancels queued steps on close or unmount', () => {
    vi.useFakeTimers();
    const view = render(<StepTrace whole steps={storySteps(Array.from({ length: 8 }, (_, index) => ({
      id: String(index), assistant_prose: `Note ${index}`, thinking: `Details ${index}`,
    })))} />);
    try {
      const buttons = [...view.container.querySelectorAll<HTMLButtonElement>('button[data-step-digest]')];
      expect(buttons).toHaveLength(8);
      const positions = [2000, 10, 2200, 60, 110, 150, 180, 210];
      buttons.forEach((button, index) => {
        button.getBoundingClientRect = () => new DOMRect(0, positions[index], 160, 24);
      });
      const mounted = () => buttons.flatMap((button, i) =>
        button.closest('[data-transcript-part]')?.querySelector('[data-slot="tabs"]') ? [i] : []);
      act(() => buttons.forEach(button => button.click()));
      expect(mounted()).toEqual([1]);
      fireEvent.click(buttons[3]);
      positions[2] = 50;
      act(() => vi.advanceTimersToNextFrame());
      expect(mounted()).toEqual([1, 2, 4, 5, 6]);
      act(() => vi.advanceTimersToNextFrame());
      expect(mounted()).toEqual([0, 1, 2, 4, 5, 6, 7]);
      act(() => mounted().forEach(index => buttons[index].click()));
      act(() => buttons.forEach(button => button.click()));
      expect(view.container.querySelector('[data-search-wait]')).not.toBeNull();
      view.unmount();
      expect(vi.getTimerCount()).toBe(0);
      act(() => vi.advanceTimersToNextFrame());
    } finally {
      view.unmount();
      vi.useRealTimers();
    }
  });

  // A closed row trims the gap to a row that begins with its digest. The row carries the trim:
  // a CSS rule that looked for the next row made WebKit match every row again at each insert,
  // and 600 steps took 5.6 s to mount instead of 0.5 s.
  it('trims the gap between a closed step and a step without prose', () => {
    const step = (id: string, extra: StoryStep = {}): StoryStep => ({ id, thinking: `Details ${id}`, ...extra });
    const trace = (steps: StoryStep[]) => <StepTrace whole steps={storySteps(steps)} />;
    const trimmed = (root: HTMLElement) =>
      [...root.querySelectorAll('[data-transcript-part]')].map((part) => part.classList.contains('-mb-(--layout-xs)'));
    const steps = [step('a'), step('b', { assistant_prose: 'A note.' }), step('c')];
    const view = render(trace(steps));
    expect(trimmed(view.container)).toEqual([false, true, false]);
    view.rerender(trace([...steps, step('d')]));
    expect(trimmed(view.container)).toEqual([false, true, true, false]);
    fireEvent.click(view.container.querySelectorAll<HTMLButtonElement>('button[data-step-digest]')[1]);
    expect(trimmed(view.container)).toEqual([false, false, true, false]);
  });

  it('keeps the row and the tabs of an open step at the top of the view', () => {
    const view = render(<StepTrace whole steps={storySteps([{
      id: 'long', assistant_prose: 'Read files.', thinking: 'Plan', blocks: [{ code: 'read()', stdout: 'text' }],
    }])} />);
    const button = view.container.querySelector<HTMLButtonElement>('button[data-step-digest]')!;
    const row = button.closest('[data-digest-row]')!;
    expect(row).not.toHaveClass('sticky');
    fireEvent.click(button);
    expect(row).toHaveClass('sticky', 'min-h-(--step-row-min-height)');
    const tabs = view.getByRole('tablist', { name: 'Step view' });
    expect(tabs).toHaveClass('sticky');
    // Both leave with the step that they name.
    expect(row.parentElement).toContainElement(tabs);
  });

  it('keeps clipped top padding out of view when opening a digest', () => {
    const view = render(<div data-keeps-reading-position>
      <StepTrace whole steps={storySteps([{ id: 'one', blocks: [{ code: 'check()' }] }])} />
    </div>);
    const viewport = view.container.firstElementChild!;
    const button = view.container.querySelector<HTMLButtonElement>('[data-step-digest]')!;
    const fold = button.closest<HTMLElement>('[data-step-fold]')!;
    let top = 29;
    viewport.getBoundingClientRect = () => new DOMRect(0, 32, 618, 741);
    fold.getBoundingClientRect = () => new DOMRect(12, top, 594, 38);
    button.getBoundingClientRect = () => new DOMRect(12, top + 7, 504, 24);
    fireEvent.click(button);
    expect(fold.style.getPropertyValue('--step-row-top')).toBe('-3px');
    fireEvent.click(button);
    // At most the padding can stay hidden, never the button itself.
    top = 21;
    fireEvent.click(button);
    expect(fold.style.getPropertyValue('--step-row-top')).toBe('-7px');
    fireEvent.click(button);
    top = 120;
    fireEvent.click(button);
    expect(fold.style.getPropertyValue('--step-row-top')).toBe('');
  });

  it('keeps the original space when a slide reverses before opening finishes', () => {
    const { result } = renderHook(() => useTranscriptFold());
    const viewport = document.createElement('div');
    viewport.dataset.keepsReadingPosition = '';
    const feed = viewport.appendChild(document.createElement('div'));
    feed.setAttribute('role', 'feed');
    const body = feed.appendChild(document.createElement('div'));
    result.current.fold.current = body;
    vi.spyOn(body, 'getBoundingClientRect')
      .mockReturnValueOnce(new DOMRect(0, 0, 300, 80))
      .mockReturnValueOnce(new DOMRect(0, 0, 300, 25));
    result.current.hold();
    result.current.hold();
    expect(feed.style.getPropertyValue('--team-fold-space')).toBe('80px');
  });

  // User report: a closed step left an empty space above the composer.
  it.each([false, true])('gives the space of a closed body back (reduced motion: %s)', (isReduced) => {
    const frames: FrameRequestCallback[] = [];
    vi.stubGlobal('requestAnimationFrame', (run: FrameRequestCallback) => frames.push(run));
    vi.stubGlobal('matchMedia', () => ({ matches: isReduced }));
    try {
      const { result } = renderHook(() => useTranscriptFold());
      const viewport = document.createElement('div');
      viewport.dataset.keepsReadingPosition = '';
      const feed = viewport.appendChild(document.createElement('div'));
      feed.setAttribute('role', 'feed');
      const body = feed.appendChild(document.createElement('div'));
      result.current.fold.current = body;
      vi.spyOn(body, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 300, 80));
      vi.spyOn(feed, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 300, 700));
      const minimum = () => Number.parseFloat(feed.style.getPropertyValue('--team-fold-min'));
      result.current.closeBody();
      expect(minimum()).toBe(700);
      if (!isReduced) {
        frames.shift()!(1000);
        frames.shift()!(1100);
        expect(minimum()).toBeGreaterThan(620);
        expect(minimum()).toBeLessThan(700);
      }
      frames.shift()!(1200);
      expect(feed).not.toHaveAttribute('data-team-fold');
      expect(frames).toEqual([]);
    } finally {
      vi.unstubAllGlobals();
    }
  });

  it('keeps the tabs in place when the next panel is shorter at the end of the transcript', () => {
    const view = render(<div data-keeps-reading-position><div role="feed">
      <StepTrace whole steps={storySteps([{
        id: 'tabs', assistant_prose: 'Read files.', thinking: 'Plan', blocks: [{ code: 'read()', stdout: 'text' }],
      }])} />
    </div></div>);
    const feed = view.getByRole('feed');
    const viewport = feed.parentElement!;
    Object.defineProperties(viewport, { clientHeight: { value: 500 }, scrollHeight: { value: 700 } });
    viewport.scrollTop = 200;
    vi.spyOn(feed, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, -200, 300, 700));
    const step = view.container.querySelector<HTMLButtonElement>('button[data-step-digest]')!;
    fireEvent.click(step);
    const body = document.getElementById(step.getAttribute('aria-controls')!)!;
    const tab = (name: string) => view.getByRole('tab', { name });
    vi.spyOn(body, 'getBoundingClientRect').mockImplementation(() =>
      new DOMRect(0, 0, 300, tab('Thinking').getAttribute('aria-selected') === 'true' ? 80 : 200));
    fireEvent.click(tab('Code'));
    fireEvent.click(tab('Thinking'));
    // The feed still reaches the end of the screen, so the browser does not move it.
    expect(feed.style.getPropertyValue('--team-fold-min')).toBe('700px');
    expect(feed.style.getPropertyValue('--team-fold-space')).toBe('120px');
    fireEvent.click(tab('Code'));
    expect(feed).not.toHaveAttribute('data-team-fold');
  });

  it('opens a step in one frame', () => {
    const animate = vi.fn(() => Object.assign(new EventTarget(), { cancel: vi.fn() }));
    vi.stubGlobal('ResizeObserver', class { observe() {} disconnect() {} });
    Object.defineProperty(Element.prototype, 'animate', { configurable: true, value: animate });
    vi.spyOn(Element.prototype, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 300, 80));
    try {
      const view = render(<StepTrace whole steps={storySteps([{ id: 'one', blocks: [{ code: 'check()' }] }])} />);
      const step = view.container.querySelector<HTMLButtonElement>('button[data-step-digest]')!;
      const body = document.getElementById(step.getAttribute('aria-controls')!)!;
      fireEvent.click(step);
      expect(body).not.toHaveClass('h-0');
      fireEvent.click(step);
      expect(body).toHaveClass('h-0');
      expect(animate).not.toHaveBeenCalled();
    } finally {
      Reflect.deleteProperty(Element.prototype, 'animate');
      vi.unstubAllGlobals();
      vi.restoreAllMocks();
    }
  });

  it('folds steps and Team without dropping space held by the other fold', () => {
    const view = render(<div data-keeps-reading-position><div role="feed">
      <StepTrace whole steps={storySteps([{ id: 'one', blocks: [{ code: 'check()' }] }])} />
      <AgentTeam agents={[{ session_id: 'a', team_id: 'one', parent_id: 'lead', leader_id: 'lead',
        status: 'completed', task: 'Review', title: 'Review', iterations_used: 1 }]} onOpen={vi.fn()} />
    </div></div>);
    const feed = view.getByRole('feed');
    const viewport = feed.parentElement!;
    Object.defineProperties(viewport, { clientHeight: { value: 500 }, scrollHeight: { value: 700 } });
    viewport.scrollTop = 200;
    vi.spyOn(feed, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, -200, 300, 700));
    const steps = view.getByRole('button', { name: /Expand steps/ });
    const team = view.getByRole('button', { name: /^team/i });
    for (const button of [steps, team]) {
      fireEvent.click(button);
      const body = document.getElementById(button.getAttribute('aria-controls')!);
      expect(body).toHaveAttribute('data-slot', 'collapsible-content');
      vi.spyOn(body!, 'getBoundingClientRect').mockReturnValue(new DOMRect(0, 0, 300, 80));
    }
    fireEvent.click(team);
    fireEvent.click(steps);
    expect(feed.style.getPropertyValue('--team-fold-space')).toBe('160px');
    fireEvent.click(team);
    expect(feed.style.getPropertyValue('--team-fold-space')).toBe('80px');
    fireEvent.click(steps);
    expect(feed).not.toHaveAttribute('data-team-fold');
  });

  it.each([false, true])('names steps by their tools beside the counts, not by a summary heading (live: %s)', (live) => {
    const trace = (thinking: string) => (
      <StepTrace whole live={live} steps={storySteps([{
        id: 'step', thinking, blocks: [{ code: 'check()', duration_ms: 49, activity: {
          state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
          rows: [{ id: 'a', sequence: 1, operation: 'bash', presenter: 'shell', signal: 'external',
            state: 'succeeded', summary: 'git status', resources: [], evidence: [] }],
        } }],
      }])} />
    );
    const first = '**Checking the SDK**\n\nRead the package file.';
    const view = render(trace('Plain prose stays folded.'));
    expect(view.getByRole('button', { name: /Checking Git status.*1 command/ })).toBeVisible();
    view.rerender(trace(first + '\n\n**Bumping'));
    const digest = view.getByRole('button', { name: /Expand steps: Checking Git status.*1 command/ });
    expect(digest.closest('[data-digest-row]')).toHaveClass('py-(--layout-fixed-7)', 'mouse:py-(--layout-fixed-5)');
    expect(digest.querySelector(':scope > svg:not(.lucide-chevron-right)')).toBeNull();
    expect(digest.parentElement).toHaveTextContent('49ms');
    expect(digest.nextElementSibling?.firstElementChild).toHaveAttribute('data-slot', 'separator');
    expect(digest.nextElementSibling?.querySelector('svg.lucide-clock')).toBeTruthy();
    expect(digest.nextElementSibling).toHaveClass('type-activity-meta');
    view.rerender(trace(first + '\n\n**Bumping the SDK version**\n\nCheck the release.'));
    expect(digest).toHaveTextContent('Checking Git status');
    expect(digest.querySelector('[data-count-pair] .lucide-git-branch')).toBeTruthy();
    expect(view.container).not.toHaveTextContent('Check the release.');
    fireEvent.click(digest);
    expect(view.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
    fireEvent.click(view.getByRole('tab', { name: 'Thinking' }));
    expect(view.container).toHaveTextContent('Check the release.');
    fireEvent.click(digest);
    fireEvent.click(digest);
    expect(view.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
  });

  it('names the command even without a summary heading', () => {
    const step: StoryStep = {
      id: 'check', thinking: 'Plain text stays folded.', blocks: [{ code: 'run()', activity: {
        state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{ id: 's', sequence: 1, operation: 'bash', presenter: 'shell', signal: 'external',
          state: 'succeeded', summary: 'git status', resources: [], evidence: [],
          presentation: { headline: 'cd ~/vis && git status --short && git log -1', summary: '', content: [] } }],
      } }],
    };
    const view = render(<StepTrace whole steps={storySteps([step])} />);
    expect(view.getByRole('button', { name: /Checking changed files.*1 command/ })).not.toHaveTextContent('cd ~/vis');
  });

  it('names Git commands without showing arguments or the generic shell caption', () => {
    const step: StoryStep = {
      id: 'git', blocks: [{ code: 'run()', activity: {
        state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{ id: 'g', sequence: 1, operation: 'bash', presenter: 'shell', signal: 'external',
          state: 'succeeded', summary: 'cd ~/vis && git add file && git commit -m private && git push',
          resources: [], evidence: [] }],
      } }],
    };
    const view = render(<StepTrace whole steps={storySteps([step])} />);
    const digest = view.getByRole('button', { name: /Committing and pushing changes.*1 command/ });
    expect(digest).not.toHaveTextContent('private');
  });

  it('uses the gateway edit label without a model heading and switches to the attached image', () => {
    const step: StoryStep = {
      id: 'edit', thinking: 'Ordinary prose stays folded.', blocks: [{ code: 'edit()', activity: {
        state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{ id: 'b', sequence: 1, operation: 'patch', presenter: 'generic', signal: 'mutation',
          state: 'succeeded', summary: 'lib.rs', fallback: { headline: 'Edited', object: 'lib.rs' },
          resources: [], evidence: [] }],
      } }],
    };
    const view = render(<StepTrace whole steps={storySteps([step])} />);
    const digest = view.getByRole('button', { name: /Patch lib.rs.*1 mutation/ });
    expect(digest.querySelector(':scope > svg:not(.lucide-chevron-right)')).toBeNull();
    expect(view.container).not.toHaveTextContent('Ordinary prose');
    const attachments = [iterationAttachment({ media_type: 'image/png', filename: 'preview.png' })];
    view.rerender(<StepTrace whole steps={storySteps([{ ...step, attachments }])} />);
    const updated = view.getByRole('button', { name: /Attached preview.png.*1 mutation/ });
    expect(updated.querySelector(':scope > svg:not(.lucide-chevron-right)')).toBeNull();
  });

  it('paints one digest per run of the gateway', () => {
    const name = 'a note opens a run and later steps join it';
    const grouped = renderOpenSteps(<StepTrace whole steps={storySteps(steps(name, true))} />);
    expect(digests(grouped.container)).toBe(2);
    cleanup();
    // Without the gateway's runs, each step is a run of its own.
    const alone = renderOpenSteps(<StepTrace whole steps={storySteps(steps(name, false))} />);
    expect(digests(alone.container)).toBeGreaterThan(2);
  });
});
