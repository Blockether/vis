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

it('requires a fresh review after cancellation, edits and a denied send', async () => {
  const council = {
    recipient: 'Alice',
    review: vi.fn().mockResolvedValue({ ticket: 'once', text: 'Saved bytes' }),
    cancel: vi.fn().mockResolvedValue(undefined),
    send: vi.fn().mockRejectedValueOnce(new Error('/private/path')).mockResolvedValue(undefined),
  };
  const view = render(<PersonalNotes access={{ ...access(), council }} />);
  fireEvent.change(note(), { target: { value: 'draft' } });
  click('Save note');
  await screen.findByText('Note saved');
  const review = async () => {
    click('Review for Alice');
    await screen.findByText('Saved bytes');
    expect(council.review).toHaveBeenCalledWith('result.txt');
  };
  await review();
  expect(note().disabled).toBe(true);
  click('Cancel');
  expect(screen.queryByText('Saved bytes')).toBeNull();
  expect(council.cancel).toHaveBeenCalledWith('once');
  await act(async () => {});
  fireEvent.change(note(), { target: { value: 'new draft' } });
  expect(screen.queryByText('Send to Alice')).toBeNull();
  fireEvent.change(note(), { target: { value: '' } });
  await review();
  expect(council.send).not.toHaveBeenCalled();
  click('Send to Alice');
  await screen.findByText('Sharing unavailable');
  expect(screen.queryByText('Send to Alice')).toBeNull();
  expect(council.send).toHaveBeenCalledWith('once');
  await review();
  const confirm = screen.getByRole('button', { name: 'Send to Alice' });
  fireEvent.click(confirm);
  fireEvent.click(confirm);
  await screen.findByText('Sent to Alice');
  expect(council.send).toHaveBeenCalledTimes(2);
  await review();
  view.rerender(<PersonalNotes access={{ ...access(), council }} />);
  expect(screen.queryByText('Saved bytes')).toBeNull();
  expect(screen.queryByText('Send to Alice')).toBeNull();
});
