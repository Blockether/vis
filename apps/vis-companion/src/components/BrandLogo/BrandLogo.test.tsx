// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { expect, it } from 'vitest';
import { BrandLogo } from './BrandLogo';

// User report 2026-12-17: on a light app theme with a dark system theme, the empty
// session showed a white wordmark on the light page. The mark must take the text color.
it('draws the Vis wordmark in the text color of the app theme', () => {
  const { container } = render(<BrandLogo className="h-14" />);
  const mark = container.querySelector('svg[data-brand-wordmark]');
  expect(mark).toHaveAttribute('fill', 'currentColor');
  expect(mark).toHaveClass('text-dialog-foreground', 'h-14');
  expect(container.querySelector('img')).toBeNull();
});
