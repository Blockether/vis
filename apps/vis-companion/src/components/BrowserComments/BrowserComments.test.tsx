// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { VisualizationPrompt } from '@/lib/visualization-prompt';
import { BrowserComments } from './BrowserComments';

afterEach(cleanup);

function setup() {
  const prepare = vi.fn();
  const close = vi.fn();
  render(<VisualizationPrompt.Provider value={prepare}>
    <BrowserComments notes={[]} edit={null} onEdit={vi.fn()} onChange={vi.fn()} onClose={close} />
  </VisualizationPrompt.Provider>);
  return { prepare, close, field: screen.getByRole('textbox', { name: 'Selected text' }) };
}

it('reviews plain text from a page before adding a quote to the session draft', () => {
  const { field, prepare, close } = setup();
  const getData = vi.fn(() => '  Artykuł\n"test"\u202e ');
  fireEvent.drop(field, { dataTransfer: { getData } });
  expect(getData).toHaveBeenCalledWith('text/plain');
  expect(field).toHaveValue('Artykuł\n"test"');
  expect(prepare).not.toHaveBeenCalled();
  fireEvent.click(screen.getByRole('button', { name: 'Add selection to chat' }));
  expect(prepare).toHaveBeenCalledWith('Browser quote\n' + JSON.stringify('Artykuł\n"test"'), 'Artykuł "test"', 'Browser');
  expect(close).toHaveBeenCalledOnce();
});

it('ignores blank input and lets the user edit pasted text', () => {
  const { field, prepare } = setup();
  const add = screen.getByRole('button', { name: 'Add selection to chat' });
  fireEvent.change(field, { target: { value: '  ' } });
  expect(add).toBeDisabled();
  fireEvent.change(field, { target: { value: 'Łódź' } });
  fireEvent.click(add);
  expect(prepare).toHaveBeenCalledWith('Browser quote\n"Łódź"', 'Łódź', 'Browser');
});

const selected = {
  id: 'target', label: 'Save', path: 'form > button#save', url: 'https://example.org/form?token=hidden#state', comment: '',
  styles: {
    width: '120px', height: '48px', paddingTop: '0px', paddingRight: '8px', paddingBottom: '0px', paddingLeft: '8px',
    borderWidth: '1px', borderRadius: '4px', borderColor: 'rgb(27, 35, 40)', color: 'rgb(33, 39, 43)',
    backgroundColor: 'transparent', fontSize: '14px', fontWeight: '400',
  },
};
const button = (name: string) => screen.getByRole('button', { name });

it('keeps only the annotation controls and the count between selections', () => {
  const review = vi.fn();
  const toggle = vi.fn();
  const prepare = vi.fn();
  const close = vi.fn();
  const notes = [{ ...selected, comment: 'Shorten this' }, { ...selected, id: 'next', comment: 'Move this up' }];
  render(<VisualizationPrompt.Provider value={prepare}>
    <BrowserComments compact notes={notes} edit={null} onEdit={vi.fn()} onChange={vi.fn()} onClose={close}
      onReview={review} onToggleMarkers={toggle} />
  </VisualizationPrompt.Provider>);
  expect(screen.queryByRole('textbox')).toBeNull();
  expect(screen.queryByText(/Shorten this/)).toBeNull();
  fireEvent.click(button('Review 2 comments'));
  expect(review).toHaveBeenCalledOnce();
  fireEvent.click(button('Hide markers'));
  expect(toggle).toHaveBeenCalledOnce();
  fireEvent.click(button('Add to chat'));
  expect(prepare).toHaveBeenCalledWith(expect.stringContaining('Shorten this'), 'Save, Save', 'Browser');
  expect(close).toHaveBeenCalledOnce();
});

it('links width and height, saves without a comment and shares only requested CSS changes', () => {
  const changed = vi.fn();
  const resume = vi.fn();
  const prepare = vi.fn();
  const view = render(<BrowserComments notes={[]} edit={selected} onChange={changed} onEdit={vi.fn()} onClose={vi.fn()} onResume={resume} />);
  expect(screen.getByText('form > button#save')).toBeVisible();
  expect(button('Save comment')).toBeDisabled();
  fireEvent.click(button('Edit styles'));
  fireEvent.click(screen.getByRole('switch', { name: /Lock aspect ratio/ }));
  fireEvent.change(screen.getByLabelText('Width'), { target: { value: '150' } });
  expect(screen.getByLabelText('Height')).toHaveValue('60');
  fireEvent.change(screen.getByLabelText('Padding top'), { target: { value: '12' } });
  fireEvent.click(button('Save comment'));
  const changes = { width: '150px', height: '60px', paddingTop: '12px' };
  expect(changed).toHaveBeenCalledWith([{ ...selected, changes }]);
  expect(resume).toHaveBeenCalledOnce();
  view.rerender(<VisualizationPrompt.Provider value={prepare}>
    <BrowserComments notes={[{ ...selected, changes }]} edit={null} onChange={changed} onEdit={vi.fn()} onClose={vi.fn()} />
  </VisualizationPrompt.Provider>);
  fireEvent.click(button('Add to chat'));
  const [message] = prepare.mock.calls[0];
  expect(message).toContain('form > button#save');
  expect(message).toContain('width: 150px');
  expect(message).toContain('padding-top: 12px');
  expect(message).not.toMatch(/hidden|#state|border|font-weight/);
});

it('discards unsaved edits on Escape and returns to the page', () => {
  const resume = vi.fn();
  const onChange = vi.fn();
  render(<BrowserComments edit={selected} notes={[]} onChange={onChange} onEdit={vi.fn()} onClose={vi.fn()} onResume={resume} />);
  fireEvent.click(button('Edit styles'));
  const size = screen.getByLabelText('Font size');
  fireEvent.change(size, { target: { value: '20' } });
  fireEvent.keyDown(size, { key: 'Escape' });
  expect(onChange).not.toHaveBeenCalled();
  expect(resume).toHaveBeenCalledOnce();
});

it('rejects unsupported style values and submits a corrected change once', () => {
  const change = vi.fn();
  render(<BrowserComments edit={selected} notes={[]} onChange={change} onEdit={vi.fn()} onClose={vi.fn()} />);
  fireEvent.click(button('Edit styles'));
  const color = screen.getByLabelText('Text color');
  fireEvent.change(color, { target: { value: 'url(example)' } });
  expect(screen.getByRole('alert')).toHaveTextContent('Text color');
  expect(button('Save comment')).toBeDisabled();
  fireEvent.change(color, { target: { value: 'transparent' } });
  fireEvent.keyDown(color, { key: 'Enter', ctrlKey: true });
  expect(change).toHaveBeenCalledExactlyOnceWith([{ ...selected, changes: { color: 'transparent' } }]);
});

it('previews valid changes and rolls them back on reset without saving', () => {
  const change = vi.fn();
  const preview = vi.fn();
  render(<BrowserComments edit={selected} notes={[]} onChange={change} onEdit={vi.fn()} onClose={vi.fn()} onPreview={preview} />);
  fireEvent.click(button('Edit styles'));
  fireEvent.change(screen.getByLabelText('Border radius'), { target: { value: '6' } });
  expect(preview).toHaveBeenLastCalledWith({ borderRadius: '6px' });
  fireEvent.click(button('Reset styles'));
  expect(preview).toHaveBeenLastCalledWith({});
  expect(change).not.toHaveBeenCalled();
});

it('keeps one draft while selections change and never moves CSS to a new primary', () => {
  const change = vi.fn();
  const edit = vi.fn();
  const preview = vi.fn();
  const other = { label: 'Cancel', path: 'form > button#cancel' };
  const props = { notes: [], onEdit: edit, onChange: change, onClose: vi.fn(), onPreview: preview };
  const view = render(<BrowserComments {...props} edit={selected} />);
  fireEvent.change(screen.getByLabelText('Comment'), { target: { value: 'Move both' } });
  fireEvent.click(button('Edit styles'));
  fireEvent.change(screen.getByLabelText('Width'), { target: { value: '90' } });
  view.rerender(<BrowserComments {...props} edit={{ ...selected, extra: [other] }} />);
  expect(screen.getByLabelText('Comment')).toHaveValue('Move both');
  fireEvent.click(button('Unselect Save'));
  expect(preview).toHaveBeenLastCalledWith({});
  expect(edit).toHaveBeenCalledWith(expect.objectContaining({ id: selected.id, path: other.path, label: other.label, styles: undefined }));
  view.rerender(<BrowserComments {...props} edit={edit.mock.calls[0][0]} />);
  fireEvent.click(button('Save comment'));
  expect(change).toHaveBeenCalledWith([expect.objectContaining({ comment: 'Move both', changes: undefined, path: other.path })]);
});

it('includes every selected DOM path once in one comment, keeping notes until explicitly cleared', () => {
  const prepare = vi.fn();
  const change = vi.fn();
  const notes = [{ ...selected, comment: 'Align them', extra: [{ label: 'Name', path: 'form > input#name' }] }];
  render(<VisualizationPrompt.Provider value={prepare}>
    <BrowserComments compact notes={notes} edit={null} onEdit={vi.fn()} onChange={change} onClose={vi.fn()} />
  </VisualizationPrompt.Provider>);
  fireEvent.click(button('Add to chat'));
  const [message] = prepare.mock.calls[0];
  expect(message).toContain('form > input#name');
  expect(message).toContain('form > button#save');
  expect(message.match(/Align them/g)).toHaveLength(1);
  expect(change).not.toHaveBeenCalled();
  fireEvent.click(button('Clear all'));
  expect(change).toHaveBeenCalledExactlyOnceWith([]);
});

it('explains the area fallback without showing raw viewport coordinates', () => {
  const edit = { ...selected, label: 'Selected area', path: 'viewport(x=10, y=12, width=0, height=0)', styles: undefined };
  render(<BrowserComments notes={[]} edit={edit} onChange={vi.fn()} onEdit={vi.fn()} onClose={vi.fn()} />);
  expect(screen.queryByText(/viewport\(/)).toBeNull();
  expect(screen.getByText('HTML unavailable')).toBeVisible();
});
