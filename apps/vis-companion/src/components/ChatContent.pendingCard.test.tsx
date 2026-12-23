// @vitest-environment jsdom
import { cleanup, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { IterationTrace } from './ChatContent';
import { renderOpenSteps } from './trace-harness';

afterEach(cleanup);

it('draws no empty result frame for a step that has no code and no output yet', () => {
  renderOpenSteps(<IterationTrace whole live iterations={[{
    id: 'step', thinking: 'Testing.', forms: [{ scope: 'python' }],
  }]} />);
  expect(screen.queryByLabelText('1 result')).toBeNull();
});

it('keeps the result frame once the step has an outcome', () => {
  renderOpenSteps(<IterationTrace whole iterations={[{
    id: 'step', thinking: 'Testing.', forms: [{ scope: 'python', duration_ms: 100 }],
  }]} />);
  expect(screen.getByLabelText('1 result')).toBeInTheDocument();
});
