// @vitest-environment jsdom
import { cleanup } from '@testing-library/react';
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
