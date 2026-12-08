import { describe, expect, it } from 'vitest';

import { cn } from './utils';

describe('cn', () => {
  it('keeps a text step and a text colour together', () => {
    expect(cn('text-ui', 'text-white')).toBe('text-ui text-white');
  });

  it('keeps the later class when two set the same property', () => {
    expect(cn('text-ui px-2', false && 'hidden', 'text-meta px-3')).toBe('text-meta px-3');
    expect(cn('shadow-float', 'shadow-none')).toBe('shadow-none');
  });
});
