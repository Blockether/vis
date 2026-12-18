// @vitest-environment jsdom
import { cleanup, fireEvent, render } from '@testing-library/react';
import { afterEach, describe, expect, it } from 'vitest';
import runs from '../../../../contract/fixtures/trace-runs.json';
import { IterationTrace } from './ChatContent';
import { renderOpenSteps } from './trace-harness';
import { reduceRunningTurnEvent } from '../lib/running-turn';
import type { SseEvent, TranscriptIteration } from '../lib/types';

afterEach(cleanup);

// The gateway owns the runs of a turn (`contract/fixtures/trace-runs.json`). The Companion
// paints one digest per run and has no grouping rule of its own.
describe('gateway runs', () => {
  const steps = (name: string, withRuns: boolean): TranscriptIteration[] => {
    const found = runs.cases.find((item) => item.name === name)!;
    return found.steps.map((step, index) => ({
      ...(step as TranscriptIteration),
      forms: ((step as { forms?: Array<{ src?: string }> }).forms ?? []).map((form) => ({
        ...form,
        source: form.src,
      })),
      ...(withRuns ? { run: found.runs[index] as TranscriptIteration['run'] } : {}),
    }));
  };
  const digests = (root: HTMLElement) => root.querySelectorAll('button[data-step-digest]').length;

  it.each([false, true])('keeps the last complete summary heading beside the counts (live: %s)', (live) => {
    const trace = (thinking: string) => (
      <IterationTrace whole live={live} iterations={[{
        id: 'step', thinking, forms: [{ source: 'check()', duration_ms: 49, activity: {
          state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
          rows: [{ id: 'a', sequence: 1, operation: 'bash', presenter: 'shell', signal: 'external',
            state: 'succeeded', summary: 'git status', resources: [], evidence: [] }],
        } }],
      }]} />
    );
    const first = '**Checking the SDK**\n\nRead the package file.';
    const view = render(trace('Plain prose stays folded.'));
    expect(view.getByRole('button', { name: /Checking Git status.*1 command/ })).toBeVisible();
    view.rerender(trace(first + '\n\n**Bumping'));
    const digest = view.getByRole('button', { name: /Expand steps: Checking the SDK.*1 command/ });
    expect(digest.querySelector('svg.lucide-square-terminal')).toBeTruthy();
    expect(digest.parentElement).toHaveTextContent('49ms');
    expect(digest.nextElementSibling).toHaveClass('border-l');
    expect(digest.nextElementSibling?.querySelector('svg.lucide-clock')).toBeTruthy();
    view.rerender(trace(first + '\n\n**Bumping the SDK version**\n\nCheck the release.'));
    expect(digest).toHaveTextContent('Bumping the SDK version');
    expect(view.container).not.toHaveTextContent('Check the release.');
    fireEvent.click(digest);
    expect(view.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
    fireEvent.click(view.getByRole('tab', { name: 'Details' }));
    expect(view.container).not.toHaveTextContent('Check the release.');
    fireEvent.click(view.getByRole('button', { name: 'Expand thinking' }));
    expect(view.container).toHaveTextContent('Check the release.');
    fireEvent.click(digest);
    fireEvent.click(digest);
    expect(view.getByRole('tab', { name: 'Activity', selected: true })).toBeVisible();
  });

  it.each(['#', '//'])('uses a public %s Step title even without a summary heading', (prefix) => {
    const source = `${prefix} Step: Sprawdzanie stanu repozytorium\nrun()`;
    const step: TranscriptIteration = {
      id: 'check', thinking: 'Plain text stays folded.', forms: [{ source, activity: {
        state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{ id: 's', sequence: 1, operation: 'bash', presenter: 'shell', signal: 'external',
          state: 'succeeded', summary: 'git status', resources: [], evidence: [],
          presentation: { headline: 'cd ~/vis && git status --short && git log -1', summary: '', content: [] } }],
      } }],
    };
    const view = render(<IterationTrace whole iterations={[step]} />);
    const digest = view.getByRole('button', { name: /Sprawdzanie stanu repozytorium.*1 command/ });
    expect(digest).not.toHaveTextContent('git status');
    view.rerender(<IterationTrace whole iterations={[{ ...step, forms: [{ ...step.forms![0], source: 'run()' }] }]} />);
    expect(view.getByRole('button', { name: /Checking Git status/ })).not.toHaveTextContent('cd ~/vis');
  });

  it('names Git commands without showing arguments or the generic shell caption', () => {
    const step: TranscriptIteration = {
      id: 'git', forms: [{ source: 'run()', activity: {
        state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{ id: 'g', sequence: 1, operation: 'bash', presenter: 'shell', signal: 'external',
          state: 'succeeded', summary: 'cd ~/vis && git add file && git commit -m private && git push',
          resources: [], evidence: [] }],
      } }],
    };
    const view = render(<IterationTrace whole iterations={[step]} />);
    const digest = view.getByRole('button', { name: /Committing and pushing changes.*1 command/ });
    expect(digest).not.toHaveTextContent('private');
  });

  it('uses the gateway edit label without a model heading and switches to the attached image', () => {
    const step: TranscriptIteration = {
      id: 'edit', thinking: 'Ordinary prose stays folded.', forms: [{ source: 'edit()', activity: {
        state: 'succeeded', counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
        rows: [{ id: 'b', sequence: 1, operation: 'patch', presenter: 'generic', signal: 'mutation',
          state: 'succeeded', summary: 'lib.rs', fallback: { headline: 'Edited', object: 'lib.rs' },
          resources: [], evidence: [] }],
      } }],
    };
    const view = render(<IterationTrace whole iterations={[step]} />);
    const digest = view.getByRole('button', { name: /Edited lib.rs.*1 mutation/ });
    expect(digest.querySelector('svg.lucide-pencil')).toBeTruthy();
    expect(view.container).not.toHaveTextContent('Ordinary prose');
    const attachments = [{ index: 0, media_type: 'image/png', filename: 'preview.png' }];
    view.rerender(<IterationTrace whole iterations={[{ ...step, attachments }]} />);
    const updated = view.getByRole('button', { name: /Attached preview.png.*1 mutation/ });
    expect(updated.querySelector('svg.lucide-image')).toBeTruthy();
  });

  it('paints one digest per run of the gateway', () => {
    const name = 'a note opens a run and later steps join it';
    const grouped = renderOpenSteps(<IterationTrace whole iterations={steps(name, true)} />);
    expect(digests(grouped.container)).toBe(2);
    cleanup();
    // Without the gateway's runs, each step is a run of its own.
    const alone = renderOpenSteps(<IterationTrace whole iterations={steps(name, false)} />);
    expect(digests(alone.container)).toBeGreaterThan(2);
  });

  it('keeps the run that a live event gives to its step', () => {
    const [live] = runs.live;
    let turn = reduceRunningTurnEvent(null, { type: 'turn.started', turn_id: 't1' } as SseEvent);
    for (const event of live.events) {
      turn = reduceRunningTurnEvent(turn, {
        ...event.payload,
        type: event.type,
        run: event.run,
      } as SseEvent);
      const step = turn!.iterations.find(
        (iteration) => iteration.position === event.payload.iteration,
      );
      expect(step?.run).toEqual(event.run);
    }
  });
});
