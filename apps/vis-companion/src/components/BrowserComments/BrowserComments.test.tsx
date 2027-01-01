// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { describe, saveNote } from './feedback';
import { BrowserComments, type BrowserComment } from './BrowserComments';

afterEach(cleanup);

const selected = {
  id: 'target', label: 'Save', path: 'form > button#save', url: 'https://example.org/form?token=hidden#state', comment: 'Shorten this',
};
const button = (name: string) => screen.getByRole('button', { name });

function setup(edit: BrowserComment | null = null, floating = false) {
  const change = vi.fn();
  const select = vi.fn();
  const parent = vi.fn();
  const notes = [selected, { ...selected, id: 'next', label: 'Logo', path: 'img', comment: 'Move this up' }];
  const view = render(<BrowserComments notes={notes} edit={edit} onEdit={select} onChange={change}
    floating={floating} onParent={parent} />);
  return { view, change, select, parent, notes };
}

it('leaves the page clear between selections even when notes exist', () => {
  expect(setup(null, true).view.container).toBeEmptyDOMElement();
});

it('previews the parent on hover, restores the child on leave, and selects once on click', () => {
  const { parent } = setup({ ...selected, parent: true, target: 'button.primary' }, true);
  expect(screen.getByText('button.primary')).toHaveAttribute('title', selected.path);
  expect(screen.queryByLabelText('Move annotation editor')).toBeNull();
  expect(screen.getByLabelText('Comment').parentElement).toContainElement(button('Cancel comment'));
  expect(screen.queryByRole('button', { name: 'Accept' })).toBeNull();
  const arrow = button('Select parent element');
  fireEvent.pointerEnter(arrow, { pointerType: 'mouse' });
  fireEvent.pointerLeave(arrow, { pointerType: 'mouse' });
  fireEvent.pointerEnter(arrow, { pointerType: 'mouse' });
  fireEvent.click(arrow);
  fireEvent.pointerLeave(arrow, { pointerType: 'mouse' });
  expect(parent.mock.calls).toEqual([['preview'], [undefined], ['preview'], ['select']]);
});

it('adds a new comment directly and keeps earlier notes', () => {
  const fresh = { ...selected, id: 'new', comment: '  Adjust  ' };
  const { change, select, notes } = setup(fresh);
  expect(screen.queryByRole('button', { name: 'Delete comment' })).toBeNull();
  expect(button('Add comment').querySelector('.lucide-plus')).toBeNull();
  fireEvent.click(button('Add comment'));
  expect(change).toHaveBeenCalledExactlyOnceWith([...notes, { ...fresh, comment: 'Adjust' }]);
  expect(select).toHaveBeenCalledExactlyOnceWith(null);
  expect(describe(selected)).toBe('Browser feedback\n- "https://example.org/form" "Save" "form > button#save"\n  Comment: "Shorten this"');
});

it('discards unsaved edits on Escape and returns to the page', () => {
  const { change, select } = setup(selected);
  expect(screen.getByText('button')).toHaveAttribute('title', selected.path);
  expect(screen.queryByRole('button', { name: 'Select parent element' })).toBeNull();
  fireEvent.keyDown(screen.getByLabelText('Comment'), { key: 'Escape' });
  expect(change).not.toHaveBeenCalled();
  expect(select).toHaveBeenCalledWith(null);
});

it('never saves empty targets and updates existing annotations in place', () => {
  const notes = [selected];
  expect(saveNote(notes, { ...selected, id: 'other', comment: '  ' })).toBe(notes);
  expect(saveNote(notes, { ...selected, comment: '  New  ' })).toEqual([{ ...selected, comment: 'New' }]);
  setup({ ...selected, comment: '' });
  expect(screen.queryByLabelText('Save comment')).toBeNull();
});

it.each([['new', '3'], ['next', '2']])('shows just the marker number for area %s', (id, number) => {
  setup({ ...selected, id, label: 'Area 203 × 94', path: 'viewport(x=10, y=12, width=203, height=94)' });
  expect(screen.queryByText(/viewport\(|HTML unavailable|Area 203/)).toBeNull();
  expect(screen.getByRole('textbox').closest('form')).toHaveTextContent(number);
});

it('removes just the current annotation', () => {
  const { change, select, notes } = setup(selected);
  fireEvent.click(button('Delete comment'));
  expect(change).toHaveBeenCalledExactlyOnceWith([notes[1]]);
  expect(select).toHaveBeenCalledExactlyOnceWith(null);
});

it('keeps the assigned area number after earlier comments are removed', () => {
  setup({ ...selected, number: 7, path: 'viewport(x=10, y=12, width=203, height=94)' });
  expect(screen.getByRole('textbox').closest('form')).toHaveTextContent('7');
});
