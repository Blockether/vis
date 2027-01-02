// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { useState } from 'react';
import { expect, it, vi } from 'vitest';
import { ItemGroup } from './ItemGroup';

const options = [
  { value: 'app', label: 'Companion' },
  { value: 'host', label: 'Gateway', disabled: true },
  { value: 'schema', label: 'Contract' },
];

it('gives a single choice one tab stop and skips unavailable rows with the arrows', async () => {
  const user = userEvent.setup();
  function Projects() {
    const [value, setValue] = useState('host');
    return <ItemGroup type="single" aria-label="Project" options={options} value={value} onValueChange={setValue} />;
  }
  render(<><Projects /><button>Next</button></>);
  const first = screen.getByRole('radio', { name: 'Companion' });
  const last = screen.getByRole('radio', { name: 'Contract' });
  expect(screen.getByRole('radio', { name: 'Gateway' })).toBeDisabled();
  await user.tab();
  expect(first).toHaveFocus();
  await user.keyboard('{ArrowDown}');
  expect(last).toHaveFocus();
  expect(last).toBeChecked();
  await user.keyboard('{ArrowRight}');
  expect(first).toHaveFocus();
  expect(first).toBeChecked();
  await user.keyboard('{End}');
  expect(last).toBeChecked();
  await user.tab();
  expect(screen.getByRole('button', { name: 'Next' })).toHaveFocus();
  await user.tab({ shift: true });
  expect(last).toHaveFocus();
});

it('keeps multiple choices in option order and toggles only the pressed row', async () => {
  const user = userEvent.setup();
  const change = vi.fn();
  const view = render(<ItemGroup type="multiple" options={options} position="trailing" aria-label="Projects"
    value={['schema']} onValueChange={change} />);
  expect(screen.getByRole('group', { name: 'Projects' })).toHaveAttribute('data-slot', 'item-group');
  await user.click(screen.getByText('Companion'));
  expect(change.mock.calls).toEqual([[['app', 'schema']]]);
  await user.click(screen.getByText('Gateway'));
  await user.click(screen.getByText('Contract'));
  expect(change.mock.calls).toEqual([[['app', 'schema']], [[]]]);
  view.rerender(<ItemGroup type="multiple" options={options} disabled aria-label="Projects" value={[]} onValueChange={change} />);
  for (const box of screen.getAllByRole('checkbox')) expect(box).toBeDisabled();
});

it('uses the same multiple selection and disabled rows with switches on either side', async () => {
  const user = userEvent.setup();
  const change = vi.fn();
  const shared = { options, value: ['schema'], onValueChange: change, 'aria-label': 'Projects' };
  const view = render(<ItemGroup type="multiple" control="switch" {...shared} />);
  expect(screen.getByRole('switch', { name: 'Contract: on' })).toBeChecked();
  await user.click(screen.getByText('Gateway'));
  await user.click(screen.getByText('Companion'));
  expect(change.mock.calls).toEqual([[['app', 'schema']]]);
  view.rerender(<ItemGroup type="multiple" control="switch" position="trailing" {...shared} />);
  await user.click(screen.getByRole('switch', { name: 'Contract: on' }));
  expect(change.mock.calls).toEqual([[['app', 'schema']], [[]]]);
  view.rerender(<ItemGroup type="multiple" control="switch" disabled {...shared} />);
  for (const toggle of screen.getAllByRole('switch')) expect(toggle).toBeDisabled();
});
