// @vitest-environment jsdom
import { act, render, screen } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';
import { MachineTab } from '@/components/MachineSwitcher/MachineSwitcher';

describe('machine selection', () => {
  // The tab counts the news; how long ago the machine last moved is in its tooltip only.
  it('counts unread conversations in a chip and keeps the age of the newest activity off the tab', () => {
    vi.useFakeTimers();
    try {
      const now = Date.parse('2024-05-02T12:00:00Z');
      vi.setSystemTime(now);
      const { rerender } = render(
        <MachineTab isOn={false} unread={4} lastActivityAt={now - 2 * 60_000} onClick={() => {}}>
          tower
        </MachineTab>,
      );
      const tab = screen.getByRole('button', { name: /^tower\s*4 unread$/ });
      expect(screen.getByText('4')).toHaveAttribute('aria-hidden', 'true');
      expect(screen.queryByText('2 min')).toBeNull();
      expect(tab).toHaveAttribute('aria-description', 'Last activity 2 min ago');
      expect(tab).toHaveAttribute('title', 'Last activity 2 min ago');

      act(() => {
        vi.advanceTimersByTime(60 * 60_000);
      });
      expect(tab).toHaveAttribute('title', 'Last activity 1 h ago');

      rerender(
        <MachineTab isOn={false} lastActivityAt={Date.now()} onClick={() => {}}>
          tower
        </MachineTab>,
      );
      const idle = screen.getByRole('button', { name: 'tower' });
      expect(idle).toHaveAttribute('aria-description', 'Active now');
      expect(idle).toHaveAttribute('title', 'Active now');

      rerender(
        <MachineTab isOn={false} unread={4} lastActivityAt={Date.now()} isDown onClick={() => {}}>
          tower
        </MachineTab>,
      );
      expect(screen.queryByText(/now|min/)).toBeNull();
      expect(screen.queryByText('4')).toBeNull();
    } finally {
      vi.useRealTimers();
    }
  });
});
