// @vitest-environment jsdom
import { fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { PasteEditor } from './PasteEditor';
import { DraftEditor } from '@/components/DraftEditor/DraftEditor';
import { startWavRecording } from '@/lib/voice';
import { DraftVoiceContext } from '@/lib/draft-voice';
import { dismissTopLayer } from '@/lib/edge-back';

vi.mock('@/lib/voice', () => ({startWavRecording: vi.fn()}));
afterEach(() => {
  vi.clearAllMocks();
  vi.unstubAllGlobals();
});

const paste = {id: 'aaaaaaaaaaaa', content: 'one two', token: '[Pasted:aaaaaaaaaaaa: 1 line, 7B]'};

it('takes the platform back action before the conversation', () => {
  const close = vi.fn();
  render(<PasteEditor paste={paste} onSave={vi.fn()} onDismiss={close} />);
  expect(dismissTopLayer()).toBe(true);
  expect(close).toHaveBeenCalledOnce();
});

it('keeps focus inside and returns it to the opener', () => {
  const opener = document.body.appendChild(document.createElement('button'));
  opener.focus();
  const view = render(<PasteEditor paste={paste} onSave={vi.fn()} onDismiss={vi.fn()} />);
  const save = screen.getByRole('button', { name: 'Save' });
  save.focus();
  expect(fireEvent.keyDown(save, { key: 'Tab' })).toBe(false);
  expect(screen.getByRole('dialog')).toContainElement(document.activeElement as HTMLElement);
  view.unmount();
  expect(opener).toHaveFocus();
  opener.remove();
});

it('shows only the text and icon actions in the paste editor', () => {
  const close = vi.fn();
  const save = vi.fn();
  render(<PasteEditor paste={paste} onSave={save} onDismiss={close} />);
  const field = screen.getByRole('textbox');
  expect(screen.getByRole('dialog')).not.toHaveTextContent(/Pasted #|Esc cancels|Save|Cancel/);
  expect(field.parentElement).toHaveClass('draft-frame');
  const footer = field.nextElementSibling!;
  expect(footer).toHaveClass('border-t');
  expect(footer).toContainElement(screen.getByRole('button', {name: 'Close paste editor'}));
  fireEvent.keyDown(field, {key: 'Enter'});
  expect(save).not.toHaveBeenCalled();
  fireEvent.click(screen.getByRole('button', {name: 'Save'}));
  expect(save).toHaveBeenCalledWith(paste.content);
  fireEvent.keyDown(field, {key: 'Escape'});
  expect(close).toHaveBeenCalledOnce();
});

it.each(['paste', 'comment'])('dictates into the selected range of the %s', async mode => {
  vi.stubGlobal('isSecureContext', true);
  const transcribeVoice = vi.fn().mockResolvedValue({text: 'three'});
  vi.mocked(startWavRecording).mockResolvedValue({
    stop: async () => new Blob(), cancel: async () => {}, isCapturing: () => true,
  });
  const save = vi.fn().mockResolvedValue({status: 'saved'});
  render(<DraftVoiceContext.Provider value={{sid: 's', client: {transcribeVoice}}}>
    {mode === 'paste' ? <PasteEditor paste={paste} onSave={save} onDismiss={vi.fn()} />
      : <DraftEditor label="Note" memoryId="test" saved={paste.content} onSave={save} onClose={vi.fn()} />}
  </DraftVoiceContext.Provider>);
  const field = screen.getByRole('textbox') as HTMLTextAreaElement;
  field.setSelectionRange(4, 7);
  const mic = screen.getByRole('button', {name: 'Dictate'});
  fireEvent.pointerDown(mic, {button: 0, clientX: 0, clientY: 0});
  fireEvent.pointerUp(mic, {button: 0, clientX: 0, clientY: 0});
  expect(startWavRecording).not.toHaveBeenCalled();
  fireEvent.click(mic);
  const stop = await screen.findByRole('button', {name: 'Finish dictation'});
  expect(stop).toHaveAttribute('aria-pressed', 'true');
  const submit = screen.getByRole('button', {name: 'Save'});
  expect(submit).toBeDisabled();
  fireEvent.keyDown(field, {key: 'Enter', ctrlKey: true});
  expect(save).not.toHaveBeenCalled();
  fireEvent.click(stop);
  await waitFor(() => expect(field).toHaveValue('one three'));
  expect(field.selectionStart).toBe(9);
  expect(transcribeVoice).toHaveBeenCalledWith('s', expect.any(Blob), { signal: expect.any(AbortSignal) });
  expect(submit).toBeEnabled();
  fireEvent.click(submit);
  expect(save).toHaveBeenCalledWith('one three');
});

it('opens a native dialog inside the session and leaves dismissal to its owner', () => {
  const close = vi.fn();
  render(<PasteEditor paste={paste} onSave={vi.fn()} onDismiss={close} />);
  const dialog = screen.getByRole('dialog');
  expect(dialog).toBeInstanceOf(HTMLDialogElement);
  expect(dialog).toHaveAttribute('open');
  const field = screen.getByRole('textbox');
  expect(field).toHaveFocus();
  fireEvent.mouseDown(field);
  expect(close).not.toHaveBeenCalled();
  fireEvent.keyDown(field, { key: 'Escape' });
  expect(close).toHaveBeenCalledOnce();
  expect(dialog).toHaveAttribute('open');
  fireEvent.click(screen.getByRole('button', { name: 'Dismiss paste editor' }));
  expect(close).toHaveBeenCalledTimes(2);
});
