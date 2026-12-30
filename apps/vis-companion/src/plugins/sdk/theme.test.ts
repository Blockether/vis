import { expect, expectTypeOf, it } from 'vitest';
import { theme, type ThemeRole } from './theme';

it('inherits the host palette, density and optional component overrides', () => {
  expect(theme('color-fg')).toBe('var(--vis-color-fg)');
  expect(theme('space-sm')).toBe('var(--vis-space-sm)');
  expect(theme('button-radius', 'control-radius')).toBe('var(--vis-button-radius, var(--vis-control-radius))');
  expectTypeOf<'layout-sm' | 'unknown'>().not.toExtend<ThemeRole>();
});
