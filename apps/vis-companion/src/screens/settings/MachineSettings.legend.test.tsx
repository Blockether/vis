// @vitest-environment jsdom
import { fireEvent, render, screen, within } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import type { Setting } from '../../lib/wire.generated';
import { ValueSetting } from './MachineSettings';

// Regression: the row and the list editor both showed the label and the description.
it.each(['list', 'paths'] as const)('shows the label and description of a %s setting once', (editor) => {
  const toggle: Setting = {
    id: 'jail_deny_exec',
    label: 'Denied executables',
    description: 'These programs are off.',
    type: 'array',
    editor,
    value: [],
  };
  render(<ValueSetting toggle={toggle} busy={false} onSave={vi.fn()} />);
  expect(screen.getAllByText('Denied executables')).toHaveLength(1);
  expect(screen.queryByText('These programs are off.')).toBeNull();
  fireEvent.click(screen.getByRole('button', { name: /^About / }));
  expect(screen.getAllByText('These programs are off.')).toHaveLength(1);
});

// Regression: the name of an access editor looked like one more list legend under it.
// User request: its lists stay folded until the person opens the editor.
it.each([
  ['filesystem', 'Filesystem access', 'Allowed paths'],
  ['network', 'Network access', 'Allowed domains'],
] as const)('names the %s editor as the folded group of its lists', (editor, label, list) => {
  const toggle: Setting = { id: `jail_${editor}`, label, type: 'object', editor, value: {} };
  render(<ValueSetting toggle={toggle} busy={false} onSave={vi.fn()} />);
  const group = screen.getByRole('group', { name: label });
  expect(within(group).queryByRole('group', { name: new RegExp(`^${list}`) })).toBeNull();
  fireEvent.click(within(group).getByRole('button', { name: label, expanded: false }));
  expect(within(group).getByRole('group', { name: new RegExp(`^${list}`) })).toBeTruthy();
  expect(screen.getAllByText(label)).toHaveLength(1);
});
