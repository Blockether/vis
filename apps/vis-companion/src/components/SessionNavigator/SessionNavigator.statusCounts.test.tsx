// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { ProjectStatusCounts } from './SessionNavigator';

// Regression, user report (project status values ran together and only LIVE was
// summarized): live, human demand and finished unread work are separate states.
describe('ProjectStatusCounts', () => {
  it('separates all actionable states and does not double-count waiting as live', () => {
    const { container } = render(<ProjectStatusCounts live={5} awaiting={2} unread={3} />);

    expect(container).toHaveTextContent('2 HITL');
    expect(container).toHaveTextContent('3 LIVE');
    expect(container).toHaveTextContent('3 NEW');
    expect(Array.from(container.querySelectorAll('[aria-hidden]'), (node) => node.textContent)).toEqual(['·', '·']);
    expect(container.querySelector('.animate-pulse')).toBeNull();
  });

  // Regression, user report (paraphrased: STOPPED is missing from the group and project
  // headers): a stopped conversation was counted as NEW.
  it('paints STOPPED as the part of NEW whose newest turn stopped', () => {
    const { container, rerender } = render(
      <ProjectStatusCounts live={2} stopped={1} unread={3} isAfterTotal />,
    );

    expect(container.textContent).toBe('·2 LIVE·1 STOPPED·2 NEW');

    rerender(<ProjectStatusCounts live={0} stopped={2} unread={2} isAfterTotal />);
    expect(container.textContent).toBe('·2 STOPPED');
  });
});

// Regression, user report (a two-line confirmation took the whole glass): the
// question replaces the row it is about, and the refusal comes first.
