// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';

import { attachmentCapabilities, attachmentFeature } from '../lib/attachment-fixtures';
import { clearDraftMessage, draftMessageKey } from '../lib/draft-messages';
import { renderSessionScreen, sessionFixture } from '../screens/session-screen-harness';
import { ComposerAttachmentPicker } from './ComposerAttachmentPicker';

afterEach(() => {
  cleanup();
  vi.unstubAllGlobals();
  for (const sid of ['s1', 's2']) clearDraftMessage(draftMessageKey('http://gateway.example.com', sid));
});

describe('composer attachment picker', () => {
  it('starts screen capture from the plus menu and closes it', () => {
    vi.stubGlobal('navigator', { mediaDevices: { getDisplayMedia: vi.fn() } });
    const record = vi.fn();
    render(<ComposerAttachmentPicker accept="video/*" disabled={false} isNative
      commands={{ addBrowserFiles: vi.fn(), pickNative: vi.fn(), record, recordVideo: true }} />);
    fireEvent.click(screen.getByRole('button', { name: /Attach a photo/ }));
    expect(screen.queryByText('Markdown')).toBeNull();
    expect(screen.getByText('Take a photo')).toBeTruthy();
    expect(screen.getByText('Record video')).toBeTruthy();
    fireEvent.click(screen.getByText('Record screen'));
    expect(record).toHaveBeenCalledWith('screen');
    expect(screen.queryByRole('dialog')).toBeNull();
  });

  it('owns the browser file input and clears it after delivery', () => {
    const addBrowserFiles = vi.fn();
    const commands = { addBrowserFiles, pickNative: vi.fn() };
    const { container } = render(
      <ComposerAttachmentPicker
        accept="image/*,video/*"
        disabled={false}
        commands={commands}
        isNative={false}
      />,
    );
    const input = container.querySelector('input[type="file"]') as HTMLInputElement;
    const file = new File(['bytes'], 'release.txt', { type: 'text/plain' });

    fireEvent.change(input, { target: { files: [file] } });

    expect(addBrowserFiles).toHaveBeenCalledWith([file]);
    expect(input.value).toBe('');
    expect(screen.queryByRole('dialog', { name: 'Attach' })).toBeNull();
  });
});

it('stages Markdown in the active session without sending a turn', async () => {
  const stageTurnAttachment = vi.fn();
  const submitTurn = vi.fn();
  const { rerenderSession } = renderSessionScreen({
    client: { stageTurnAttachment, submitTurn },
    subscriptions: {
      subscribeConnection: (listen: (live: boolean) => void) => { listen(true); return () => {}; },
    },
  });
  const open = async () => {
    fireEvent.click(await screen.findByRole('button', { name: /Choose photos/ }));
    fireEvent.click(screen.getByText('Markdown'));
    return screen.getByRole('textbox', { name: 'Markdown' });
  };
  fireEvent.change(await open(), { target: { value: 'Private' } });
  rerenderSession('s2');
  expect(screen.queryByDisplayValue('Private')).toBeNull();
  const editor = await open();
  expect((editor as HTMLTextAreaElement).value).toBe('');
  fireEvent.change(editor, { target: { value: '# Hello' } });
  fireEvent.click(screen.getByRole('button', { name: 'Attach Markdown' }));
  await screen.findByRole('button', { name: 'Remove attachment.md' });
  expect(stageTurnAttachment).toHaveBeenCalledWith('s2', expect.objectContaining({
    filename: 'attachment.md', media_type: 'text/markdown', size: 7, base64: 'data:text/markdown;base64,IyBIZWxsbw==',
  }));
  expect(submitTurn).not.toHaveBeenCalled();
});

it('checks UTF-8 bytes and keeps the native Markdown draft on refusal', async () => {
  const stage = vi.fn().mockImplementationOnce(() => { throw new Error('No room'); });
  const limits = { maxFileBytes: 4, maxFiles: 1, mediaTypes: ['text/markdown'] };
  render(<ComposerAttachmentPicker accept="text/markdown" disabled={false} isNative
    commands={{ addBrowserFiles: vi.fn(), pickNative: vi.fn(), markdown: { limits, stage, generation: () => 1 } }} />);
  fireEvent.click(screen.getByRole('button', { name: /Attach a photo/ }));
  fireEvent.click(screen.getByText('Markdown'));
  const editor = screen.getByRole('textbox', { name: 'Markdown' });
  const attach = screen.getByRole('button', { name: 'Attach Markdown' }) as HTMLButtonElement;
  expect(attach.disabled).toBe(true);
  fireEvent.change(editor, { target: { value: 'ąąą' } });
  expect(attach.disabled).toBe(true);
  fireEvent.change(editor, { target: { value: 'ąą' } });
  fireEvent.click(attach);
  await screen.findByText('No room');
  expect(screen.getByDisplayValue('ąą')).toBe(editor);
  expect(stage).toHaveBeenCalledWith(expect.objectContaining({ size: 4 }));
  fireEvent.click(attach);
  await waitFor(() => expect(screen.queryByRole('textbox', { name: 'Markdown' })).toBeNull());
  expect(stage).toHaveBeenCalledTimes(2);
});

it('keeps the file picker when the gateway omits Markdown', async () => {
  const capabilities = {
    ...attachmentCapabilities,
    features: {
      ...attachmentCapabilities.features,
      attachments: { ...attachmentFeature, media_types: ['image/png'] },
    },
  };
  renderSessionScreen({ client: { capabilities: async () => capabilities, cachedCapabilities: () => capabilities } });
  const button = await screen.findByRole('button', { name: /Choose photos/ });
  expect(button.hasAttribute('disabled')).toBe(false);
  fireEvent.click(button);
  expect(screen.queryByText('Markdown')).toBeNull();
});

it('does not open the picker in an archived session', async () => {
  renderSessionScreen({ session: sessionFixture({ archived_at: 123 }) });
  await screen.findByText(/Unarchive/);
  const picker = screen.queryByRole('button', { name: /Choose photos/ });
  expect(picker === null || picker.hasAttribute('disabled')).toBe(true);
});

it('drops an in-flight read when the session intake generation changes', async () => {
  const stage = vi.fn();
  const limits = { maxFileBytes: 64, maxFiles: 1, mediaTypes: ['text/markdown'] };
  let generation = 1;
  const commands = { addBrowserFiles: vi.fn(), pickNative: vi.fn(), markdown: {
    limits, stage, generation: () => generation,
  } };
  render(<ComposerAttachmentPicker accept="text/markdown" disabled={false} isNative={false} commands={commands} />);
  fireEvent.click(screen.getByRole('button', { name: /Choose photos/ }));
  fireEvent.click(screen.getByText('Markdown'));
  fireEvent.change(screen.getByRole('textbox', { name: 'Markdown' }), { target: { value: 'Private' } });
  const button = screen.getByRole('button', { name: 'Attach Markdown' }) as HTMLButtonElement;
  fireEvent.click(button);
  generation += 1;
  await waitFor(() => expect(button.disabled).toBe(false));
  expect(stage).not.toHaveBeenCalled();
  expect(screen.getByDisplayValue('Private')).toBeTruthy();
});
