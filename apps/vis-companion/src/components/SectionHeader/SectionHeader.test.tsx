// @vitest-environment jsdom
import { render } from '@testing-library/react';
import { describe, expect, it, vi } from 'vitest';
import { SectionHeader } from '@/components/SectionHeader/SectionHeader';

describe('project heading height', () => {
  it('updates the sticky offset when counts wrap and releases the observer on unmount', () => {
    const height = vi.spyOn(HTMLElement.prototype, 'offsetHeight', 'get').mockReturnValue(62);
    const observe = vi.fn();
    const disconnect = vi.fn();
    let resize = () => {};
    vi.stubGlobal('ResizeObserver', class {
      constructor(callback: () => void) { resize = callback; }
      observe = observe;
      disconnect = disconnect;
    });
    try {
      const { container, unmount } = render(
        <section data-project-root="/project"><SectionHeader>Project</SectionHeader></section>,
      );
      const section = container.querySelector('section')!;
      expect(section.style.getPropertyValue('--project-header-height')).toBe('62px');
      expect(observe).toHaveBeenCalledWith(section.querySelector('header'));
      height.mockReturnValue(80);
      resize();
      expect(section.style.getPropertyValue('--project-header-height')).toBe('80px');
      unmount();
      expect(disconnect).toHaveBeenCalledOnce();
      expect(section.style.getPropertyValue('--project-header-height')).toBe('');
    } finally {
      height.mockRestore();
      vi.unstubAllGlobals();
    }
  });
});
