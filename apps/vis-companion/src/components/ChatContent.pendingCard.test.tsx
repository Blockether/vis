// @vitest-environment jsdom
import { cleanup, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { StepTrace } from './ChatContent';
import { renderOpenSteps } from './trace-harness';
import { storySteps } from '../dev/story-steps';

afterEach(cleanup);

it('draws no empty result frame for a step that has no code and no output yet', () => {
  renderOpenSteps(<StepTrace whole live steps={storySteps([{
    id: 'step', status: 'running', thinking: 'Testing.', blocks: [{ status: 'running', scope: 'python' }],
  }])} />);
  expect(screen.queryByLabelText('1 result')).toBeNull();
});

it('keeps the result frame once the step has an outcome', () => {
  renderOpenSteps(<StepTrace whole steps={storySteps([{
    id: 'step', thinking: 'Testing.', blocks: [{ scope: 'python', duration_ms: 100 }],
  }])} />);
  expect(screen.getByLabelText('1 result')).toBeInTheDocument();
});
