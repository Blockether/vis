// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { VisualizationPrompt } from '@/lib/visualization-prompt';
import { saveNote } from './feedback';
import { BrowserComments } from './BrowserComments';

afterEach(cleanup);

const selected = {
  id: 'target', label: 'Save', path: 'form > button#save', url: 'https://example.org/form?token=hidden#state', comment: 'Shorten this',
};
const button = (name: string) => screen.getByRole('button', { name });

function setup(edit: typeof selected | null = null, expanded = false) {
  const prepare = vi.fn();
  const close = vi.fn();
  const change = vi.fn();
  const select = vi.fn();
  const review = vi.fn();
  const toggle = vi.fn();
  const notes = [selected, { ...selected, id: 'next', label: 'Logo', path: 'img', comment: 'Move this up' }];
  render(<VisualizationPrompt.Provider value={prepare}>
    <BrowserComments notes={notes} edit={edit} onEdit={select} onChange={change} onClose={close}
      expanded={expanded} onReview={review} onToggleMarkers={toggle} />
  </VisualizationPrompt.Provider>);
  return { prepare, close, change, select, review, toggle };
}

it('keeps only the annotation controls and the count between selections', () => {
  const { review, toggle } = setup();
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(screen.queryByText(/Shorten this/)).toBeNull();
  fireEvent.click(button('Review 2 annotations'));
  expect(review).toHaveBeenCalledOnce();
  fireEvent.click(button('Hide markers'));
  expect(toggle).toHaveBeenCalledOnce();
  expect(screen.queryByRole('button', { name: 'Clear all' })).toBeNull();
});

it('keeps bulk deletion in the expanded list', () => {
  const { change } = setup(null, true);
  fireEvent.click(button('Clear all'));
  expect(change).toHaveBeenCalledWith([]);
});

it('adds an independent chat chip per target without URL secrets or CSS', () => {
  const { prepare, close, change } = setup();
  fireEvent.click(button('Accept'));
  expect(prepare.mock.calls).toEqual([
    ['Browser feedback\n- "https://example.org/form" "Save" "form > button#save"\n  Comment: "Shorten this"', 'Save', 'Browser'],
    ['Browser feedback\n- "https://example.org/form" "Logo" "img"\n  Comment: "Move this up"', 'Logo', 'Browser'],
  ]);
  expect(change).toHaveBeenCalledWith([]);
  expect(close).toHaveBeenCalledOnce();
});

it('discards unsaved edits on Escape and returns to the page', () => {
  const { change, select } = setup(selected);
  expect(screen.getByText('<button>')).toHaveAttribute('title', selected.path);
  expect(screen.queryByRole('button', { name: 'Edit styles' })).toBeNull();
  fireEvent.keyDown(screen.getByLabelText('Comment'), { key: 'Escape' });
  expect(change).not.toHaveBeenCalled();
  expect(select).toHaveBeenCalledWith(null);
});

it('never saves empty targets and updates existing annotations in place', () => {
  const notes = [selected];
  expect(saveNote(notes, { ...selected, id: 'other', comment: '  ' })).toBe(notes);
  expect(saveNote(notes, { ...selected, comment: '  New  ' })).toEqual([{ ...selected, comment: 'New' }]);
  setup({ ...selected, comment: '' });
  expect(button('Save comment')).toBeDisabled();
});

it.each([['new', '3'], ['next', '2']])('shows just the marker number for area %s', (id, number) => {
  setup({ ...selected, id, label: 'Area 203 × 94', path: 'viewport(x=10, y=12, width=203, height=94)' });
  expect(screen.queryByText(/viewport\(|HTML unavailable|Area 203/)).toBeNull();
  expect(screen.getByRole('textbox').closest('form')).toHaveTextContent(number);
});

it('keeps the annotation bar while editing and adds the current text when accepted', () => {
  const { prepare, change } = setup({ ...selected, comment: 'Updated' });
  expect(button('Stop annotating')).toBeVisible();
  const add = button('Accept');
  expect(add).toHaveAttribute('title', 'Accept');
  expect(add.querySelector('svg')).not.toBeNull();
  expect(add.textContent).toBe('');
  fireEvent.click(add);
  expect(change).toHaveBeenCalledExactlyOnceWith([]);
  expect(prepare.mock.calls[0][0]).toContain('Updated');
});
