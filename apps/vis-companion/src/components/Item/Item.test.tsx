// @vitest-environment jsdom
import { fireEvent, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { describe, expect, it, vi } from 'vitest';
import { Checkbox } from '@/components/Checkbox';
import { Switch } from '@/components/Switch';
import { Radio } from '@/components/Radio';
import { ItemGroup } from '@/components/ItemGroup';
import { Item, ItemConfirm } from './Item';

describe('ItemConfirm', () => {

  // #412: Enter answers yes, as in a dialog, while the focus stays on the safe answer.
  it('answers yes on Enter while the refusal holds the focus', async () => {
    const user = userEvent.setup();
    const onKeep = vi.fn();
    const onConfirm = vi.fn();
    render(<ItemConfirm question="Delete alpha?" confirmLabel="Yes, delete" onKeep={onKeep} onConfirm={onConfirm} />);

    expect(screen.getByRole('button', { name: 'No, keep' })).toHaveFocus();
    await user.keyboard('{Enter}');
    expect(onConfirm).toHaveBeenCalledTimes(1);
    expect(onKeep).not.toHaveBeenCalled();
  });

  it('ignores a held Enter, a busy answer and Enter with a modifier', () => {
    const onConfirm = vi.fn();
    const { rerender } = render(
      <ItemConfirm question="Delete alpha?" confirmLabel="Yes, delete" onKeep={() => {}} onConfirm={onConfirm} />,
    );
    const keep = screen.getByRole('button', { name: 'No, keep' });
    // The repeat of the key that opened the question must not answer it.
    fireEvent.keyDown(keep, { key: 'Enter', repeat: true });
    fireEvent.keyDown(keep, { key: 'Enter', metaKey: true });
    rerender(
      <ItemConfirm question="Delete alpha?" confirmLabel="Deleting..." isBusy onKeep={() => {}} onConfirm={onConfirm} />,
    );
    fireEvent.keyDown(keep, { key: 'Enter' });
    expect(onConfirm).not.toHaveBeenCalled();
  });

  it('keeps on Enter after the keyboard chooses the refusal', async () => {
    const user = userEvent.setup();
    const onKeep = vi.fn();
    const onConfirm = vi.fn();
    render(<ItemConfirm question="Delete alpha?" confirmLabel="Yes, delete" onKeep={onKeep} onConfirm={onConfirm} />);

    await user.tab();
    expect(screen.getByRole('button', { name: 'Yes, delete' })).toHaveFocus();
    await user.tab({ shift: true });
    await user.keyboard('{Enter}');
    expect(onKeep).toHaveBeenCalledTimes(1);
    expect(onConfirm).not.toHaveBeenCalled();
  });

});

it('frames regular rows like choices only inside a group', () => {
  render(<>
    <Item>Outside</Item>
    <ItemGroup>
      <Item>Project</Item>
      <Item leading={<Radio checked={false} />}>Companion</Item>
    </ItemGroup>
  </>);
  const header = screen.getByRole('button', { name: 'Project' });
  expect(header).toHaveClass('border', 'border-field-edge');
  expect(header.className).toEqual(screen.getByRole('radio').className);
  expect(screen.getByRole('button', { name: 'Outside' })).not.toHaveClass('border');
});

it('keeps the radio mark and accessible state in sync', () => {
  render(
    <ItemGroup role="radiogroup" aria-label="Project">
      <Item leading={<Radio checked />}>Companion</Item>
      <Item leading={<Radio checked={false} />}>Gateway</Item>
    </ItemGroup>,
  );
  const selected = screen.getByRole('radio', { name: 'Companion' });
  const other = screen.getByRole('radio', { name: 'Gateway' });
  expect(selected).toBeChecked();
  expect(selected).toHaveTextContent('●');
  expect(other).not.toBeChecked();
  expect(other).toHaveTextContent('○');
});

it('uses one control for the whole item and ignores clicks on auxiliary actions', async () => {
  const user = userEvent.setup();
  const change = vi.fn();
  const view = render(<Item leading={<Checkbox checked="indeterminate" onCheckedChange={change} />}>Files</Item>);
  const box = screen.getByRole('checkbox', { name: 'Files' });
  expect(box).toBePartiallyChecked();
  expect(view.container.querySelectorAll('button')).toHaveLength(1);
  await user.click(screen.getByText('Files'));
  expect(change.mock.calls).toEqual([[true]]);
  await user.click(box);
  expect(change).toHaveBeenCalledTimes(2);
  view.rerender(<Item trailing={<Switch label="Audio" checked={false} onCheckedChange={change} />}>
    Audio<button type="button">Info</button>
  </Item>);
  await user.click(screen.getByRole('button', { name: 'Info' }));
  expect(change).toHaveBeenCalledTimes(2);
  await user.click(screen.getByText('Audio'));
  await user.click(screen.getByRole('switch'));
  expect(change).toHaveBeenCalledTimes(4);
  view.rerender(<Item trailing={<Checkbox disabled checked={false} onCheckedChange={change} />}>Locked</Item>);
  await user.click(screen.getByText('Locked'));
  expect(change).toHaveBeenCalledTimes(4);
});

it('keeps controls on opposite sides independent', async () => {
  const user = userEvent.setup();
  const select = vi.fn();
  const toggle = vi.fn();
  render(<Item leading={<Checkbox aria-label="Select" checked={false} onCheckedChange={select} />}
    trailing={<Switch label="Audio" checked={false} onCheckedChange={toggle} />}>Audio</Item>);
  await user.click(screen.getByRole('switch'));
  expect(select).not.toHaveBeenCalled();
  await user.click(screen.getByRole('checkbox'));
  expect(select).toHaveBeenCalledOnce();
  expect(toggle).toHaveBeenCalledOnce();
});
