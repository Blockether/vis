// @vitest-environment jsdom
import { globSync, readFileSync } from 'node:fs';
import { fireEvent, render } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { Button, CloseButton, InlineButton } from './button';
import { Item } from './item';
import { Toggle } from './toggle';

it('keeps the cursor on the control, including over its icon', () => {
  const { container } = render(<>
    <Button>Save</Button>
    <Button size="icon" aria-label="Refresh"><svg /></Button>
    <CloseButton aria-label="Close" disabled />
    <Button asChild><a href="#link">Link</a></Button>
    <InlineButton onPress={() => {}}>Path</InlineButton>
    <Toggle>Wrap</Toggle>
    <Item aria-disabled>Unavailable</Item>
  </>);
  for (const control of container.children) {
    expect(control).toHaveClass('cursor-pointer', 'disabled:cursor-not-allowed', 'aria-disabled:cursor-not-allowed', '[&_svg]:pointer-events-none');
  }
});

// Chromium needs a non-focusable text surface for drag selection.
it('keeps the inline label selectable and delegates activation to a native button', () => {
  const press = vi.fn();
  const view = render(<InlineButton onPress={press}>Pasted #1</InlineButton>);
  const button = view.getByRole('button', { name: 'Pasted #1' });
  const chip = view.getByText('Pasted #1');
  expect(button.tagName).toBe('BUTTON');
  expect(button.tabIndex).toBe(0);
  expect(chip).toHaveClass('select-text');
  expect(chip).not.toHaveAttribute('tabindex');
  const selection = window.getSelection()!;
  selection.selectAllChildren(chip);
  fireEvent.click(chip, { detail: 1 });
  expect(press).not.toHaveBeenCalled();
  selection.removeAllRanges();
  fireEvent.click(chip);
  expect(press).toHaveBeenCalledTimes(1);
});

it('keeps native and inline buttons in the shared button component', () => {
  const raw = globSync('src/**/*.tsx', { exclude: ['**/*.test.tsx', 'src/components/ui/button.tsx'] })
    .filter((file) => /<button\b|\srole=['"]button['"]|[?:] ['"]button['"](?=;| :)/.test(readFileSync(file, 'utf8')));
  expect(raw).toEqual([]);
});

it.each(['composer', 'composer-starting', 'composer-recording', 'composer-send', 'composer-stop'] as const)(
  'keeps %s on the same 16px grid as the status bar',
  (variant) => {
    const { getByRole } = render(<Button variant={variant} aria-label="Action"><svg /></Button>);
    expect(getByRole('button')).toHaveClass('size-4', '[&>svg]:size-4', 'after:size-11', 'mouse:after:size-8');
  },
);

it('does not pass the touch click to the next row after removal', () => {
  const remove = vi.fn();
  const row = (id: string) => (
    <Button key={id} size="icon" variant="remove" onClick={() => remove(id)}>{id}</Button>
  );
  const view = render(<>{row('First')}{row('Second')}</>);
  const first = view.getByText('First');
  const second = view.getByText('Second');
  const tap = { pointerType: 'touch', button: 0 };
  fireEvent.pointerDown(first, tap);
  fireEvent.pointerUp(first, tap);
  expect(remove).toHaveBeenCalledWith('First');
  view.rerender(<>{row('Second')}</>);
  fireEvent.click(second, { detail: 1 });
  expect(remove).toHaveBeenCalledTimes(1);

  fireEvent.click(second, { detail: 0 });
  expect(remove).toHaveBeenLastCalledWith('Second');
  expect(remove).toHaveBeenCalledTimes(2);
});

it('allows the next tap when WebKit skips the previous click', () => {
  const press = vi.fn();
  const view = render(<><Button size="icon">First</Button><CloseButton aria-label="Close" onClick={press} /></>);
  const first = view.getByText('First');
  const close = view.getByRole('button', { name: 'Close' });
  const tap = { pointerType: 'touch', button: 0 };
  fireEvent.pointerDown(first, tap);
  fireEvent.pointerUp(first, tap);
  fireEvent.pointerDown(close, tap);
  fireEvent.pointerUp(close, tap);
  fireEvent.click(close, { detail: 1 });
  expect(press).toHaveBeenCalledTimes(1);
});
