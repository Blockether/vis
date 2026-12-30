// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { expect, it, vi } from 'vitest';
import { ToggleGroup, ToggleGroupItem } from './ToggleGroup';

it('reserves the selected width for each picker label without duplicating its text', () => {
  render(
    <ToggleGroup variant="picker" type="single" aria-label="Layout" value="list" onValueChange={vi.fn()}>
      <ToggleGroupItem value="list">List</ToggleGroupItem>
      <ToggleGroupItem value="grid">Grid view</ToggleGroupItem>
    </ToggleGroup>,
  );
  for (const name of ['List', 'Grid view']) {
    const button = screen.getByRole('radio', { name });
    expect(button.textContent).toBe(name);
    expect(button.querySelector('[aria-hidden="true"]')).toHaveAttribute('data-label', name);
  }
});

it('moves single-toggle focus without selecting until Space or Enter', async () => {
  const user = userEvent.setup();
  const onToggle = vi.fn();
  render(<><ToggleGroup type="single" aria-label="Layout" value="list" onValueChange={onToggle}><ToggleGroupItem value="list">List</ToggleGroupItem><ToggleGroupItem value="grid">Grid</ToggleGroupItem></ToggleGroup><button>Next field</button></>);
  const list = screen.getByRole('radio', { name: 'List' });
  const grid = screen.getByRole('radio', { name: 'Grid' });
  await user.tab();
  expect(list).toHaveFocus();
  await user.keyboard('{ArrowRight}');
  expect(grid).toHaveFocus();
  expect(list).toBeChecked();
  expect(onToggle).not.toHaveBeenCalled();
  await user.tab();
  expect(screen.getByRole('button', { name: 'Next field' })).toHaveFocus();
  await user.tab({ shift: true });
  expect(grid).toHaveFocus();
  await user.keyboard(' {ArrowLeft}{Enter}');
  expect(onToggle.mock.calls).toEqual([['grid'], ['list']]);
});
