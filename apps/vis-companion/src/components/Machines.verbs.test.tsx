// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';

import type { GatewayConn } from '../lib/types';
import { MachineIdentity, MachineRows } from './Machines';
const tower: GatewayConn = { url: 'http://10.0.0.5:7890', label: 'tower' };
const laptop: GatewayConn = { url: 'http://10.0.0.6:7890', label: 'laptop' };

describe('machine rows', () => {
  it('offers no swipe actions for paired machines', () => {
    render(<MachineRows conns={[tower, laptop]} health={{}} />);
    expect(screen.queryByRole('group', { name: /actions$/ })).toBeNull();
  });

  it('does not repeat the host as a custom name in General', () => {
    render(<MachineIdentity conn={{ url: tower.url }} onRename={vi.fn()} onSelectAddress={vi.fn()} />);
    expect(screen.getByText('Automatic')).toBeVisible();
    expect(screen.getAllByText('10.0.0.5:7890')).toHaveLength(1);
  });

  it('renames in the row, and an empty name gives the machine its host back', async () => {
    const user = userEvent.setup();
    const onRename = vi.fn();
    render(<MachineIdentity conn={laptop} onRename={onRename} />);

    await user.click(screen.getByRole('button', { name: 'Rename laptop' }));
    const field = screen.getByRole('textbox', { name: 'Rename laptop' });
    expect(field).toHaveValue('laptop');
    // The row it replaced is gone while it is being typed in — strip and all: the
    // name is edited where it stands, not in a dialog opened over the list.
    expect(screen.queryByRole('button', { name: 'Rename laptop' })).toBeNull();

    await user.clear(field);
    await user.type(field, 'workshop');
    await user.tab();
    expect(onRename).toHaveBeenCalledWith(laptop, 'workshop');

    // The list is the caller's state, so the row still reads `laptop` here:
    // clearing the field is what says "no name of its own".
    await user.click(screen.getByRole('button', { name: 'Rename laptop' }));
    await user.clear(screen.getByRole('textbox', { name: 'Rename laptop' }));
    await user.tab();
    expect(onRename).toHaveBeenLastCalledWith(laptop, undefined);
  });

  // A gateway on AWS Lambda showed as its long address host. The row now shows
  // the name that the gateway reports, and that name is not a label of this device.
  it('shows the reported name, and offers it only as the placeholder of the label', async () => {
    const user = userEvent.setup();
    const onRename = vi.fn();
    const lambda: GatewayConn = {
      url: 'https://us3yvah.lambda-url.eu-central-1.on.aws',
      label: 'us3yvah.lambda-url.eu-central-1.on.aws',
      name: 'Studio',
    };
    render(<MachineIdentity conn={lambda} onRename={onRename} />);

    await user.click(screen.getByRole('button', { name: 'Rename Studio' }));
    const field = screen.getByRole('textbox', { name: 'Rename Studio' });
    expect(field).toHaveValue('');
    expect(field).toHaveAttribute('placeholder', 'Studio');
    await user.tab();
    expect(onRename).not.toHaveBeenCalled();

    await user.click(screen.getByRole('button', { name: 'Rename Studio' }));
    await user.type(screen.getByRole('textbox', { name: 'Rename Studio' }), 'my lambda');
    await user.tab();
    expect(onRename).toHaveBeenCalledExactlyOnceWith(lambda, 'my lambda');
  });

});
