// @vitest-environment jsdom
import { cleanup, render, screen, waitFor, within } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, describe, expect, it, vi } from 'vitest';

// Nothing here is about the network — except the one address that answers nothing,
// which is what the menu has to be able to SAY.
vi.mock('../lib/gateway', async (importOriginal) => ({
  ...(await importOriginal<typeof import('../lib/gateway')>()),
  GatewayClient: class {
    url: string;
    constructor(conn: { url: string }) {
      this.url = conn.url;
    }
    ping() {
      return Promise.resolve(!this.url.includes('127.0.0.1') && !this.url.includes('100.64.0.11'));
    }
  },
}));

import { MachineIdentity } from './Machines';
import type { GatewayConn } from '../lib/types';

const TAILSCALE = 'http://100.64.0.10:7890';
const LAN = 'http://192.168.0.5:7890';
const LOOPBACK = 'http://127.0.0.1:7890';
const DEAD_TAILSCALE = 'http://100.64.0.11:7890';

/** A machine this device can reach three ways, currently bound to the LAN one. */
const tower: GatewayConn = {
  url: LAN,
  token: 't',
  label: 'tower',
  alts: [TAILSCALE, LOOPBACK],
};

/** A machine with one address and no pin: nothing to choose between. */
const nas: GatewayConn = { url: 'http://10.0.0.9:7890', token: 't', label: 'nas' };

// An open menu is a PORTAL on `document.body`: unmount it through React, never by
// wiping the body out from under it.
afterEach(cleanup);

function fleet(conns: GatewayConn[] = [tower, nas]) {
  const bound: Array<[string, string, boolean]> = [];
  for (const conn of conns) {
    render(
      <div role="group" aria-label={conn.label}>
        <MachineIdentity conn={conn} onSelectAddress={(machine, url, pinned) => {
          bound.push([machine.url, url, pinned]);
        }} />
      </div>,
    );
  }
  return bound;
}

async function openAddresses(machine: string) {
  const user = userEvent.setup();
  await user.click(within(screen.getByRole('group', { name: machine })).getByRole('button', {
    name: 'Bind to another address',
  }));
  return { menu: within(await screen.findByRole('dialog')), user };
}

/** What one menu row offers: its title, its consequence, and any badge. */
const rowsOf = (menu: ReturnType<typeof within>) =>
  menu
    .getAllByRole('button')
    .map((item: HTMLElement) => (item.textContent ?? '').trim())
    .filter(Boolean);

describe('binding a machine to one of its addresses', () => {
  it('shows the current address and offers a menu only when there is a choice', () => {
    fleet();
    expect(screen.getByRole('button', { name: 'Bind to another address' })).toHaveTextContent('192.168.0.5:7890');
    const single = within(screen.getByRole('group', { name: 'nas' }));
    expect(single.queryByRole('button')).toBeNull();
    expect(single.getByText('10.0.0.9:7890')).toBeVisible();
  });

  it('offers every address this device knows, most durable first', async () => {
    fleet();
    const { menu } = await openAddresses('tower');

    expect(screen.getByRole('dialog').getAttribute('aria-label')).toBe('Addresses on tower');
    expect(menu.getByText('Bind tower to…')).toBeVisible();
    // Each row NAMES the address and says what makes it durable; the one this
    // device is talking to wears the only mark on the list, and every one of them
    // is probed from HERE while the menu is open, so an address that answers
    // nothing says so before it is chosen.
    await waitFor(() =>
      expect(rowsOf(menu)).toEqual([
        '100.64.0.10:7890Works from anywhere your tailnet reaches',
        '192.168.0.5:7890Only while on the same Wi-Fiin use',
        '127.0.0.1:7890Only on the machine running visno answer',
      ]),
    );
  });

  it('binds the machine the line belongs to, and pins what was asked for by name', async () => {
    const bound = fleet();
    const { menu, user } = await openAddresses('tower');

    await user.click(menu.getByRole('button', { name: /100\.64\.0\.10/ }));
    // The row's own machine, the address picked, and the rank that freezes it:
    // asking for a route by name outranks the durability order.
    expect(bound).toEqual([[LAN, TAILSCALE, true]]);
    expect(screen.queryByRole('menu')).toBeNull();
  });

  it('offers Automatic only to a machine that is pinned, and hands the rank back', async () => {
    const unpinned = fleet();
    const { menu, user } = await openAddresses('tower');
    expect(rowsOf(menu).some((row: string) => row.startsWith('Automatic'))).toBe(false);
    await user.keyboard('{Escape}');
    expect(unpinned).toEqual([]);
    cleanup();

    const bound = fleet([{ ...tower, pinned: true }]);
    // A pinned machine says so on its own row, beside `Primary` and `Current`, and
    // the last row of its menu is the way back to letting this device follow the
    // durability order.
    expect(screen.getByText('(pinned)')).toBeVisible();
    const pinned = await openAddresses('tower');
    expect(rowsOf(pinned.menu).at(-1)).toBe(
      'AutomaticFollow the most durable address that answers',
    );

    await pinned.user.click(pinned.menu.getByRole('button', { name: /^Automatic/ }));
    expect(bound).toEqual([[LAN, TAILSCALE, false]]);
  });

  // Regression, user report (paraphrased: an address could not be chosen for a
  // non-primary machine, and Automatic did not take on the first attempt after
  // making it primary): Automatic ranked an address that its own open menu had
  // already proved did not answer, so the saved machine moved onto a dead route.
  it('makes Automatic follow the best address that answers', async () => {
    const pinned: GatewayConn = {
      ...tower,
      pinned: true,
      alts: [DEAD_TAILSCALE],
    };
    const bound = fleet([pinned, nas]);
    const { menu, user } = await openAddresses('tower');

    await waitFor(() =>
      expect(rowsOf(menu)).toContain(
        '100.64.0.11:7890Works from anywhere your tailnet reachesno answer',
      ),
    );
    await user.click(menu.getByRole('button', { name: /^Automatic/ }));

    expect(bound).toEqual([[LAN, LAN, false]]);
  });
});
