// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { AssistantMessage } from './ChatContent';

afterEach(cleanup);

const turn = { turn_id: 'live', position: 1, created_at: 1, status: 'running' };

// User report: "Vis" and a time stood over an empty reply until the first step arrived.
it.each([
  ['no step', []],
  ['a step with no output', [{ position: 1 }]],
])('draws no reply heading for %s', (_name, iterations) => {
  const { container } = render(<AssistantMessage turn={{ ...turn, iterations }} streaming phaseInFooter />);
  expect(container).toHaveTextContent(/^$/);
});

it.each([
  ['thinking', { iterations: [{ position: 1, thinking: 'Reading the log.' }] }],
  ['a tool call in preparation', { iterations: [{ position: 1, forms: [{}] }] }],
  ['an answer', { content: [{ id: 'a', type: 'prose' as const, markdown: 'Done.' }] }],
])('draws the reply heading with %s', (_name, output) => {
  render(<AssistantMessage turn={{ ...turn, ...output }} streaming phaseInFooter />);
  expect(screen.getByText('Vis')).toBeInTheDocument();
});

it('keeps the heading over a phase line in the reply', () => {
  render(<AssistantMessage turn={turn} streaming />);
  expect(screen.getByText('Vis')).toBeInTheDocument();
});
