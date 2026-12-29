// @vitest-environment jsdom
import { render, screen } from '@testing-library/react';
import { afterEach, beforeEach, describe, expect, it, vi } from 'vitest';

import { DropdownMenu, DropdownMenuContent } from '@/components/ui/dropdown-menu';

const keyboard = vi.hoisted(() => ({ inset: 0 }));
vi.mock('../../lib/viewport', async (original) => ({
  ...await original<typeof import('../../lib/viewport')>(), useKeyboardInset: () => keyboard.inset }));

const height = window.innerHeight;
beforeEach(() => {
  window.innerHeight = 844;
  keyboard.inset = 0;
});
afterEach(() => {
  window.innerHeight = height;
});

function panel(at: { left: number; top?: number; bottom?: number }) {
  const content = () => <DropdownMenu open onOpenChange={() => {}}><DropdownMenuContent label="Groups in vis" at={at}>Group name</DropdownMenuContent></DropdownMenu>;
  const view = render(content());
  const dialog = screen.getByRole('dialog', { name: 'Groups in vis' });
  return { dialog, update: () => view.rerender(content()) };
}

describe('a menu above the phone keyboard', () => {
  it('uses the visible viewport when the browser toolbar is open', () => {
    const { dialog } = panel({ top: 50, left: 12 });
    expect(dialog.className).toContain('70dvh');
    expect(dialog.className).toContain('100dvh');
  });

  // Regression, user report: the new-group form jumped from the Groups heading
  // to the keyboard even though there was ample room beneath the heading.
  it('stays beside its heading when the form fits between it and the keyboard', () => {
    const { dialog, update } = panel({ top: 224, left: 12 });
    expect(dialog).toHaveClass('bg-menu', 'border', 'border-edge', 'rounded-none');
    keyboard.inset = 300;
    update();
    expect(dialog).toHaveStyle({ '--menu-top': '224px' });
    expect(dialog.style.getPropertyValue('--menu-bottom')).toBe('');
    keyboard.inset = 0;
    update();
    expect(dialog).toHaveStyle({ '--menu-top': '224px' });
  });

  it.each([
    ['covers its heading', 600],
    ['leaves too little room below its heading', 490],
  ])('lifts a panel when the keyboard %s', (_reason, top) => {
    const { dialog, update } = panel({ top, left: 12 });
    keyboard.inset = 300;
    update();
    expect(dialog).toHaveStyle({ '--menu-bottom': '312px' });
    expect(dialog.style.getPropertyValue('--menu-top')).toBe('');
  });

  it('keeps a panel flipped above its heading there if the keyboard is lower', () => {
    const { dialog, update } = panel({ bottom: 550, left: 12 });
    keyboard.inset = 300;
    update();
    expect(dialog).toHaveStyle({ '--menu-bottom': '550px' });
  });
});
