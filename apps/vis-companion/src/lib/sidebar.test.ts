// @vitest-environment jsdom
import { act, renderHook } from '@testing-library/react';
import { beforeEach, describe, expect, it, vi } from 'vitest';

import { readSidebarShown, useSidebar } from './sidebar';

beforeEach(() => {
  localStorage.clear();
});

describe('the sidebar preference', () => {
  it('writes each toggle once even when React repeats an updater', () => {
    const write = vi.fn();
    vi.stubGlobal('localStorage', { getItem: () => null, setItem: write });
    const { result } = renderHook(useSidebar, { reactStrictMode: true });
    try {
      act(() => {
        result.current[1]();
        result.current[1]();
      });
      expect(result.current[0]).toBe(true);
      expect(write.mock.calls).toEqual([['vis.sidebar', 'hidden'], ['vis.sidebar', 'shown']]);
    } finally {
      vi.unstubAllGlobals();
    }
  });

  it('survives a store holding something else entirely', () => {
    localStorage.setItem('vis.sidebar', 'not a state');
    expect(readSidebarShown()).toBe(true);
  });
});
