/** Gateway steps for stories, look scenes and component tests (`step` in the contract). */
import type { StepRevision, TranscriptBlock, TranscriptStep } from '../lib/types';

export type StoryStep = Partial<Omit<TranscriptStep, 'blocks'>> & { blocks?: Partial<TranscriptBlock>[] };

/**
 * A step with its identity. A step and a block are `done` unless the spec says otherwise;
 * nothing is derived from their content.
 */
export function storyStep(spec: StoryStep = {}, at = 0): TranscriptStep {
  const position = spec.position ?? at + 1;
  const id = spec.id ?? `step-${position}`;
  return {
    revision: 1,
    status: 'done',
    ...spec,
    id,
    position,
    blocks: (spec.blocks ?? []).map((block, index) => ({ id: `${id}:${index}`, index, status: 'done', ...block })),
  };
}

export const storySteps = (specs: readonly StoryStep[]): TranscriptStep[] => specs.map(storyStep);

export const stepRevisions = (steps: readonly TranscriptStep[]): StepRevision[] =>
  steps.map(({ id, position, revision, status }) => ({ id, position, revision, status }));

/** The trace fields of a turn that holds all its steps. */
export function storyTrace(specs: readonly StoryStep[] = []) {
  const steps = storySteps(specs);
  return { steps, revisions: stepRevisions(steps) };
}
