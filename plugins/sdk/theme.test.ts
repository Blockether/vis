import { expect, expectTypeOf, it } from 'vitest';
import { theme, themeBindings, type ThemeRole } from './theme';

it('inherits the host palette, density and shared fallbacks', () => {
  expect(theme('palette-fg')).toBe('var(--palette-fg)');
  expect(theme('space-sm')).toBe('var(--space-sm)');
  expect(theme('edge', 'space-md')).toBe('var(--edge, var(--space-md))');
  expectTypeOf<'button-radius'>().not.toExtend<ThemeRole>();
  expectTypeOf<'layout-sm' | 'unknown'>().not.toExtend<ThemeRole>();
});

it('keeps transport keys unique and stable for installed plugins', () => {
  expect(new Set(themeBindings.map(item => item.key)).size).toBe(themeBindings.length);
  expect(themeBindings).toContainEqual({ name: '--palette-fg', key: '--vis-color-fg' });
  expect(themeBindings).toContainEqual({ name: '--space-md', key: '--vis-space-md' });
});

it('exposes only the three shared heights', () => {
  expect(theme('height-md')).toBe('var(--height-md)');
  expect(themeBindings.map(item => item.name).filter(name => name.includes('height')).sort())
    .toEqual(['--height-lg', '--height-md', '--height-sm']);
});

it('exports 150 to 200 shared properties and keeps host overrides out of plugin frames', () => {
  expect(themeBindings.length).toBeGreaterThanOrEqual(150);
  expect(themeBindings.length).toBeLessThanOrEqual(200);
  for (const binding of themeBindings) {
    expect(binding.name).not.toMatch(/^--(?:button|header|transcript|menu|dialog|field)-/);
  }
});
