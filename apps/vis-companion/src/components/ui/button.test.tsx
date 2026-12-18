// @vitest-environment jsdom
import { globSync, readFileSync } from 'node:fs';
import { fireEvent, render } from '@testing-library/react';
import { expect, it } from 'vitest';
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

// Regression: Chromium starts no text selection on a focusable element, so a drag
// that began on a paste chip in a message selected nothing.
it('drops the inline button tab stop during a mouse press, so a drag selects text', () => {
  const view = render(<InlineButton onPress={() => {}}>Pasted #1</InlineButton>);
  const chip = view.getByRole('button');
  expect(chip).toHaveClass('select-text');
  fireEvent.pointerDown(chip, { pointerType: 'mouse', button: 0 });
  expect(chip).not.toHaveAttribute('tabindex');
  fireEvent.pointerUp(window);
  expect(chip).toHaveAttribute('tabindex', '0');
  fireEvent.pointerDown(chip, { pointerType: 'touch', button: 0 });
  expect(chip).toHaveAttribute('tabindex', '0');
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
