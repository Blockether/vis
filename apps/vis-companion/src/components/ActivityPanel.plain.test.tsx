// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import { describe, expect, it } from 'vitest';
import { ActivityPanel } from './ActivityPanel';
import { activityProjectionFromWire } from '../lib/activity';

// A quiet row: counted in the digest, drawn as one line of verb and object.
const quiet = activityProjectionFromWire({
  state: 'succeeded',
  counts: { running: 0, succeeded: 1, failed: 0, cancelled: 0 },
  rows: [
    {
      id: 'read-1',
      sequence: 1,
      operation: 'cat',
      presenter: 'generic',
      signal: 'observation',
      state: 'succeeded',
      summary: 'src/queue.rs',
      resources: [],
      evidence: [],
      fallback: { headline: 'Read', object: 'src/queue.rs' },
    },
  ],
})!;

describe('a row without a presentation', () => {
  it('puts a dot between its verb and its object, and draws no mark', () => {
    render(<ActivityPanel activity={[quiet]} />);
    fireEvent.click(screen.getByRole('button', { name: 'Expand Activity' }));
    const row = document.querySelector<HTMLElement>('[data-activity-row$="read-1"]')!;
    expect(row.textContent).toContain('Read ·src/queue.rs');
    expect(row.querySelector('svg')).toBeNull();
  });
});
