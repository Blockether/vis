// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { useEditorBoundary } from './use-editor-boundary';

afterEach(cleanup);

function Editor({ leave, cancel, enabled }: { enabled?: boolean; leave: () => void; cancel: () => void }) {
  const boundary = useEditorBoundary({ onLeave: leave, onCancel: cancel, enabled });
  return <div {...boundary}><input aria-label="First" /><input aria-label="Second" /></div>;
}

function open() {
  const leave = vi.fn();
  const cancel = vi.fn();
  const view = render(<Editor leave={leave} cancel={cancel} />);
  const [first, second] = screen.getAllByRole('textbox');
  first.focus();
  return { leave, cancel, first, second, ...view };
}

it('commits once when a pointer press outside also blurs the field', () => {
  const { leave, second, unmount } = open();
  second.focus();
  expect(leave).not.toHaveBeenCalled();
  fireEvent.pointerDown(document.body);
  second.blur();
  unmount();
  expect(leave).toHaveBeenCalledTimes(1);
});

it('keeps focus changes in a picker inside the edit', () => {
  const { leave, first } = open();
  const popup = document.createElement('div');
  popup.setAttribute('role', 'listbox');
  fireEvent.pointerDown(popup);
  fireEvent.blur(first, { relatedTarget: popup });
  expect(leave).not.toHaveBeenCalled();
});

it('discards on Escape even when the editor unmounts', () => {
  const { leave, cancel, first, unmount } = open();
  fireEvent.keyDown(first, { key: 'Escape' });
  unmount();
  expect(cancel).toHaveBeenCalledOnce();
  expect(leave).not.toHaveBeenCalled();
});

it('commits on keyboard blur and again after a new edit', () => {
  const { leave, first } = open();
  first.blur();
  first.focus();
  first.blur();
  expect(leave).toHaveBeenCalledTimes(2);
});

it('commits a focused editor removed during navigation', () => {
  const { unmount, leave } = open();
  unmount();
  expect(leave).toHaveBeenCalledOnce();
});

it('does not save the previous value when typing restores the original', () => {
  const { leave, cancel, rerender, first } = open();
  rerender(<Editor leave={leave} cancel={cancel} enabled={false} />);
  first.blur();
  expect(leave).not.toHaveBeenCalled();
});
