import { describe, expect, it } from 'vitest';

import {
  DEFAULT_SPACE_COLOR,
  spaceColor,
  spaceSwatch,
} from './space-colors';

describe('the closed group palette', () => {
  // A band with no swatch reads as a band with no group, which is the one thing it
  // is not: a colour this app has never heard of still has to paint something.
  it('reads an unknown, empty or absent colour as the default token', () => {
    expect(spaceColor('chartreuse')).toBe(DEFAULT_SPACE_COLOR);
    expect(spaceColor('')).toBe(DEFAULT_SPACE_COLOR);
    expect(spaceColor(null)).toBe(DEFAULT_SPACE_COLOR);
    expect(spaceColor(undefined)).toBe(DEFAULT_SPACE_COLOR);
    expect(spaceSwatch('#ff0000')).toBe('bg-space-slate');
  });
});
