// @vitest-environment jsdom
import { globSync, readFileSync } from 'node:fs';
import { render } from '@testing-library/react';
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

it('keeps native and inline buttons in the shared button component', () => {
  const raw = globSync('src/**/*.tsx', { exclude: ['**/*.test.tsx', 'src/components/ui/button.tsx'] })
    .filter((file) => /<button\b|\srole=['"]button['"]|[?:] ['"]button['"](?=;| :)/.test(readFileSync(file, 'utf8')));
  expect(raw).toEqual([]);
});
