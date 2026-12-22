// @vitest-environment jsdom
import { act, cleanup, fireEvent, render, screen } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { PersonalNotes, type NoteAccess } from './PersonalNotes';

afterEach(cleanup);

function access(): NoteAccess {
  return {
    personal: 'home',
    save: vi.fn().mockResolvedValue('result.txt'),
    shared: { project: 'shared', name: 'Analytics', path: 'report' },
    preview: vi.fn().mockResolvedValue('private result'),
  };
}

const note = () => screen.getByRole('textbox') as HTMLTextAreaElement;
const click = (name: string) => fireEvent.click(screen.getByRole('button', { name }));

it('drops drafts, file names and late replies on login replacement', async () => {
  const first = access();
  let resolve!: (value: string) => void;
  first.preview = () => new Promise(done => { resolve = done; });
  const view = render(<PersonalNotes access={first} />);
  fireEvent.change(note(), { target: { value: 'draft' } });
  click('Save note');
  await screen.findByText('Note saved');
  fireEvent.change(note(), { target: { value: 'secret' } });
  click('Analytics / report');
  view.rerender(<PersonalNotes access={{ ...access(), shared: undefined }} />);
  await act(async () => resolve('old report'));
  expect(note().value).toBe('');
  expect(screen.queryByText('old report')).toBeNull();
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(screen.queryByText('Open saved note')).toBeNull();
});

it('keeps Personal usable after a shared preview is denied', async () => {
  const host = access();
  vi.mocked(host.preview).mockRejectedValueOnce(new Error('/private/path'));
  render(<PersonalNotes access={host} />);
  fireEvent.change(note(), { target: { value: 'result' } });
  click('Save note');
  await screen.findByText('Note saved');
  click('Analytics / report');
  await screen.findByText('Project unavailable');
  expect(screen.queryByText('Analytics / report')).toBeNull();
  expect(screen.queryByText('/private/path')).toBeNull();
  click('Open saved note');
  await screen.findByText('private result');
  expect(host.preview).toHaveBeenLastCalledWith('home', 'result.txt');
});
