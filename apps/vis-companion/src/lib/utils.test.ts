import { describe, expect, it } from 'vitest';

import { cn } from './utils';

describe('cn', () => {
  it('keeps a text step and a text colour together', () => {
    expect(cn('type-detail', 'text-white')).toBe('type-detail text-white');
  });

  it('keeps the later class when two set the same property', () => {
    expect(cn('type-detail px-2', false && 'hidden', 'type-caption px-3')).toBe('type-caption px-3');
    expect(cn('shadow-float', 'shadow-none')).toBe('shadow-none');
  });
});
