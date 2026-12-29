// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { VisualizationPrompt } from '../lib/visualization-prompt';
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
