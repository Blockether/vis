// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { expect, it } from 'vitest';
import { Markdown } from './ChatContent';

it.each([false, true])('separates Markdown sections with spacing alone (compact: %s)', (compact) => {
  const view = render(<Markdown compact={compact}>{'# Plan\n\n- First\n\n---\n\n## Model\n\nDetails'}</Markdown>);
  for (const level of [1, 2]) {
    const heading = view.getByRole('heading', { level });
    expect(heading).not.toHaveClass('border-b');
    expect(heading.className).toContain('mt-');
  }
  expect(view.queryByRole('separator')).toBeNull();
  expect(view.getByText('Details')).toBeVisible();
  view.unmount();
});
