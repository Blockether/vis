// @vitest-environment jsdom
import { globSync, readFileSync } from 'node:fs';
import { fireEvent, render } from '@testing-library/react';
import { expect, it, vi } from 'vitest';
import { Button, InlineButton } from './Button';

// Chromium needs a non-focusable text surface for drag selection.
it('keeps the inline label selectable and delegates activation to a native button', () => {
  const press = vi.fn();
  const view = render(<InlineButton onPress={press}>Pasted</InlineButton>);
  const button = view.getByRole('button', { name: 'Pasted' });
  const chip = view.getByText('Pasted');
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
  const raw = globSync('src/**/*.tsx', { exclude: ['**/*.test.tsx', 'src/components/Button/Button.tsx'] })
    .filter((file) => /<button\b|\srole=['"]button['"]|[?:] ['"]button['"](?=;| :)/.test(readFileSync(file, 'utf8')));
  expect(raw).toEqual([]);
});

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
  const view = render(<><Button size="icon">First</Button><Button variant="close" aria-label="Close" onClick={press} /></>);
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

// User report: on a phone, the header icons were as small as the ones for a mouse.
it('gives the sidebar glyph the action size', () => {
  const view = render(<Button variant="sidebar" aria-label="Show the session list" aria-expanded={false} />);
  expect(view.getByRole('button').querySelector('svg')).toHaveClass('size-(--icon-action)');
});

// An action can disable its button and enable it again before the browser sends the click of the same press.
it('presses once when the button is disabled for a moment during the press', () => {
  const press = vi.fn();
  const button = (isDisabled: boolean) => <Button disabled={isDisabled} onClick={press}>Steer</Button>;
  const view = render(button(false));
  const control = view.getByRole('button', { name: 'Steer' });
  fireEvent.pointerDown(control, { button: 0, pointerType: 'mouse' });
  fireEvent.pointerUp(control, { button: 0, pointerType: 'mouse' });
  view.rerender(button(true));
  view.rerender(button(false));
  fireEvent.click(control, { detail: 1 });
  expect(press).toHaveBeenCalledOnce();
  // A key press has no detail, and it is a press of its own.
  fireEvent.pointerDown(control, { button: 0, pointerType: 'mouse' });
  fireEvent.pointerUp(control, { button: 0, pointerType: 'mouse' });
  view.rerender(button(true));
  view.rerender(button(false));
  fireEvent.click(control, { detail: 0 });
  expect(press).toHaveBeenCalledTimes(3);
});

it('keeps both icons inside one named action', () => {
  const press = vi.fn();
  const view = render(<Button leadingIcon={<span>first</span>} trailingIcon={<span>last</span>} onClick={press}>Save</Button>);
  const button = view.getByRole('button', { name: 'Save' });
  expect(button).toHaveTextContent('firstSavelast');
  fireEvent.click(view.getByText('last'));
  expect(press).toHaveBeenCalledOnce();
});

it('keeps the link as the only target when both icons are slotted', () => {
  const view = render(<Button asChild leadingIcon={<span>first</span>} trailingIcon={<span>last</span>}>
    <a href="#details">Details</a>
  </Button>);
  expect(view.getByRole('link', { name: 'Details' })).toHaveTextContent('firstDetailslast');
  expect(view.queryByRole('button')).toBeNull();
});

it('keeps the trailing action separate with or without a leading icon', () => {
  const open = vi.fn();
  const close = vi.fn();
  const action = { 'aria-label': 'Remove image', onClick: close };
  const view = render(<Button variant="outline" onClick={open} trailingAction={action}>Image</Button>);
  const remove = view.getByRole('button', { name: 'Remove image' });
  expect(remove.previousElementSibling).toBe(view.getByRole('button', { name: 'Image' }));
  expect(remove).toHaveAttribute('type', 'button');
  fireEvent.click(remove);
  expect(close).toHaveBeenCalledOnce();
  expect(open).not.toHaveBeenCalled();
  view.rerender(<Button variant="outline" leadingIcon={<span>first</span>} onClick={open} trailingAction={action}>Image</Button>);
  fireEvent.click(view.getByRole('button', { name: 'Image' }));
  expect(open).toHaveBeenCalledOnce();
  expect(close).toHaveBeenCalledOnce();
  expect(view.container.querySelector('button button')).toBeNull();
});

it('keeps task-specific buttons in the shared Button gallery entry', () => {
  expect(globSync('src/components/*Button/*.example.tsx')).toEqual(['src/components/Button/Button.example.tsx']);
});
