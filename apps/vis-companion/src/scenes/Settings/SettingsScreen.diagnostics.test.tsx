// @vitest-environment jsdom
import { render, screen, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { useState } from 'react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { installPerfProbes } from '@/lib/perf';
import { DiagnosticsPanel } from '@/components/DiagnosticsPanel/DiagnosticsPanel';

/** The dialog owns the fold's state, so the harness owns it the same way. */
function Harness({
  initialOpen = false,
  onReload,
}: {
  initialOpen?: boolean;
  onReload?: () => void;
}) {
  const [isOpen, setOpen] = useState(initialOpen);
  return (
    <DiagnosticsPanel
      isOpen={isOpen}
      onToggle={() => setOpen((open) => !open)}
      onReload={onReload}
    />
  );
}

afterEach(() => vi.unstubAllEnvs());

it('shows a complete diagnostics table without log export or memory controls by default', () => {
  vi.stubEnv('VITE_VIS_MEMORY_OVERLAY', '');
  render(<Harness initialOpen />);
  const table = within(screen.getByRole('table', { name: 'Application diagnostics' }));
  expect(table.getAllByRole('rowheader').map((header) => header.textContent)).toEqual([
    'Version', 'Build', 'Commit', 'Gateway protocol', 'Client protocol', 'Retention',
  ]);
  for (const header of table.getAllByRole('rowheader')) {
    expect(header).toHaveClass('emphasis-strong');
  }
  expect(table.getAllByRole('cell')).toHaveLength(6);
  expect(screen.queryByText(/memory overlay/i)).toBeNull();
  expect(screen.queryByText(/export app logs/i)).toBeNull();
});

describe('memory overlay setting', () => {
  beforeEach(() => {
    vi.stubEnv('VITE_VIS_MEMORY_OVERLAY', '1');
  });
  let undoProbes: (() => void) | null = null;

  afterEach(() => {
    undoProbes?.();
    undoProbes = null;
    localStorage.clear();
  });

  it('turns the overlay on for the next page load', async () => {
    const onReload = vi.fn();
    render(<Harness initialOpen onReload={onReload} />);

    await userEvent.click(screen.getByRole('button', { name: 'Show memory overlay' }));

    expect(localStorage.getItem('vis.perf')).toBe('1');
    expect(onReload).toHaveBeenCalledOnce();
  });

  it('turns a running overlay off', async () => {
    localStorage.setItem('vis.perf', '1');
    undoProbes = installPerfProbes();
    const onReload = vi.fn();
    render(<Harness initialOpen onReload={onReload} />);

    await userEvent.click(screen.getByRole('button', { name: 'Hide memory overlay' }));

    expect(localStorage.getItem('vis.perf')).toBeNull();
    expect(onReload).toHaveBeenCalledOnce();
  });

  it('stays on the page when the device does not save the choice', async () => {
    const setItem = vi.spyOn(localStorage, 'setItem').mockImplementation(() => {
      throw new DOMException('Storage is full.', 'QuotaExceededError');
    });
    const onReload = vi.fn();
    try {
      render(<Harness initialOpen onReload={onReload} />);

      await userEvent.click(screen.getByRole('button', { name: 'Show memory overlay' }));

      expect(onReload).not.toHaveBeenCalled();
    } finally {
      setItem.mockRestore();
    }
  });
});
