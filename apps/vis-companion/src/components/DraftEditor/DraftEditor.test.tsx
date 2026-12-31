// @vitest-environment jsdom
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { afterEach, expect, it, vi } from 'vitest';
import { DraftEditor } from '@/components/DraftEditor/DraftEditor';

afterEach(() => vi.unstubAllGlobals());

function draft(fine: boolean) {
  vi.stubGlobal('matchMedia', (query: string) => ({ matches: fine && query.includes('pointer: fine') }));
  const save = vi.fn(async () => ({status: 'saved' as const}));
  render(<DraftEditor label="Note" memoryId="test" saved="" onSave={save} onClose={vi.fn()} />);
  return {field: screen.getByRole('textbox'), save};
}

it('saves on desktop Enter and keeps Shift+Enter in the draft', async () => {
  const {field, save} = draft(true);
  const user = userEvent.setup();
  await user.type(field, 'One{Shift>}{Enter}{/Shift}Two');
  expect(field).toHaveValue('One\nTwo');
  for (const modifiers of [{isComposing: true}, {keyCode: 229}, {altKey: true}, {shiftKey: true, ctrlKey: true}]) {
    expect(fireEvent.keyDown(field, {key: 'Enter', ...modifiers})).toBe(true);
  }
  expect(save).not.toHaveBeenCalled();
  await user.keyboard('{Enter}');
  expect(save).toHaveBeenCalledWith('One\nTwo');
});

it.each(['ctrlKey', 'metaKey'])('keeps phone Return and saves on %s+Enter', async (modifier) => {
  const {field, save} = draft(false);
  await userEvent.setup().type(field, 'One{Enter}Two');
  expect(field).toHaveValue('One\nTwo');
  expect(save).not.toHaveBeenCalled();
  fireEvent.keyDown(field, {key: 'Enter', [modifier]: true});
  await waitFor(() => expect(save).toHaveBeenCalledWith('One\nTwo'));
});

it('dismisses only on a click outside the inline editor, not on a scroll gesture', async () => {
  const close = vi.fn();
  const save = vi.fn();
  render(<DraftEditor label="Note" memoryId="outside" saved="Keep" onSave={save} onClose={close} />);
  const field = screen.getByRole('textbox');
  expect(field.closest('form')).toHaveClass('draft-row', 'icon-row', 'draft-frame');
  expect(field).toHaveClass('type-field');
  const user = userEvent.setup();
  await user.type(field, ' draft');
  fireEvent.pointerDown(document.body);
  fireEvent.pointerCancel(document.body);
  expect(close).not.toHaveBeenCalled();
  await user.click(document.body);
  expect(close).toHaveBeenCalledOnce();
  expect(save).not.toHaveBeenCalled();
  expect(field).toHaveValue('Keep');
});
