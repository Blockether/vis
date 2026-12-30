// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { TallyBar } from '@/components/TallyBar/TallyBar';

afterEach(cleanup);

it('keeps tally shares, zero counts and the unfilled part of the track separate', () => {
  const segments = [
    { label: 'passed', count: 37, tone: 'ok' },
    { label: 'failed', count: 1, tone: 'error' },
    { label: 'skipped', count: 0, tone: 'idle' },
  ] as const;
  const { container, rerender } = render(<TallyBar segments={[...segments]} total={120} />);
  const track = container.querySelector<HTMLElement>('[data-tally-track]')!;
  expect(track.style.gridTemplateColumns).toEqual('minmax(1px, 37fr) minmax(1px, 1fr) minmax(0px, 82fr)');
  expect(track.querySelector('[data-tally-remainder]')).not.toBeNull();
  expect([...track.querySelectorAll('[data-tally-segment]')].map((item) => item.getAttribute('data-tally-segment'))).toEqual(['passed', 'failed']);
  expect(screen.getByText('38 / 120')).toBeVisible();
  expect(screen.getByText('37')).toHaveClass('text-ok');
  expect(screen.getByText('1')).toHaveClass('text-err');
  expect(screen.queryByText('skipped')).toBeNull();

  rerender(<TallyBar segments={segments.map((segment) => ({ ...segment, count: 0 }))} />);
  expect(track.children).toHaveLength(0);
  expect(screen.getByText('passed')).toHaveTextContent('0 passed');
  expect(screen.queryByText('failed')).toBeNull();
});
