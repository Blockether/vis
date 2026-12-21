// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import { describe, expect, it } from 'vitest';

import type { GatewayConn } from '../lib/types';
import { MachineRows } from './Machines';

const tower: GatewayConn = { url: 'http://192.168.0.241:7890', label: 'tower' };

/** The settings column's list, read the way settings renders it. */
function rows(props: Partial<Parameters<typeof MachineRows>[0]> = {}) {
  return render(
    <MachineRows
      conns={[tower]}
      selectedUrl={tower.url}
      health={{}}
      onPick={() => {}}
      {...props}
    />,
  );
}

/** Everything one machine's row says, in the order it says it. */
const lineOf = (machine: string) => screen.getByText(machine).closest('button')?.textContent ?? '';

describe('what a machine row says about its rank', () => {
  it('says nothing about rank when there is one machine to rank', () => {
    rows({ conns: [{ ...tower, pinned: true }] });

    expect(screen.queryByText('(primary)')).toBeNull();
    expect(screen.queryByText('Current')).toBeNull();
    // The pin stays: it is the only mark here that can vary, and it is why this
    // device is on THIS address instead of the most durable one.
    expect(screen.getByText('(pinned)')).toBeVisible();
    expect(lineOf('tower')).toContain('tower');
  });

  it('shows address pins without ranking machines', () => {
    const other: GatewayConn = { url: 'http://192.168.0.7:7890', label: 'laptop' };
    rows({ conns: [{ ...tower, pinned: true }, { ...other, pinned: true }] });

    expect(lineOf('tower')).not.toContain('(primary)');
    expect(lineOf('tower')).toContain('(pinned)');
    expect(lineOf('laptop')).toContain('(pinned)');
  });
});
