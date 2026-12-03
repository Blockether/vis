// @vitest-environment jsdom
// Regression #261: on the desktop the only way into the composer was the
// paperclip, and a file that did not fit came back as one glued-together line.
import { cleanup, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, beforeEach, expect, it, vi } from 'vitest';
import * as attachments from '../lib/attachments';
import { attachmentCapabilities, attachmentFeature } from '../lib/attachment-fixtures';
import { claimPendingShare, dropPendingShare, peekPendingShare, receiveSharedText } from '../lib/share-intake';
import { renderSessionScreen, sessionFixture } from './session-screen-harness';

const table = () => new File(['name,total\ncafé,2\n'], 'rows.csv', { type: 'text/csv' });

const carrying = (files: File[]) => ({ types: ['Files'], files });

const editor = () => screen.getByLabelText('Message Vis') as HTMLTextAreaElement;

let fromFiles: ReturnType<typeof vi.spyOn>;

afterEach(cleanup);

beforeEach(() => {
  vi.restoreAllMocks();
  fromFiles = vi.spyOn(attachments, 'attachmentsFromFiles').mockResolvedValue({
    attachments: [
      {
        id: 'rows',
        filename: 'rows.csv',
        media_type: 'text/csv',
        base64: 'bmFtZQo=',
        previewUrl: 'data:text/csv;base64,bmFtZQo=',
        size: 18,
      },
    ],
    rejected: [],
  });
});

it('attaches a spreadsheet dropped onto the composer', async () => {
  renderSessionScreen();
  const dropped = table();
  fireEvent.drop(editor(), { dataTransfer: carrying([dropped]) });
  await waitFor(() =>
    expect(screen.getByRole('button', { name: 'Remove rows.csv' })).toBeInTheDocument(),
  );
  expect(fromFiles).toHaveBeenCalledWith([dropped], expect.anything());
});

it('does not read dropped files without advertised limits', async () => {
  renderSessionScreen({
    client: { cachedCapabilities: () => null, capabilities: async () => null },
  });
  fireEvent.drop(editor(), { dataTransfer: carrying([table()]) });
  expect(await screen.findByText(attachments.ATTACHMENTS_UNAVAILABLE)).toBeInTheDocument();
  expect(fromFiles).not.toHaveBeenCalled();
});

it('keeps a file share pending for its chosen session', async () => {
  const first = renderSessionScreen({
    client: { cachedCapabilities: () => null, capabilities: async () => null },
  });
  receiveSharedText({ text: 'For the first session', files: [{ name: 'rows.csv', path: '/shared/rows.csv', type: 'text/csv' }] });
  claimPendingShare({ gateway: 'http://gateway.example.com', sid: 's1' });
  try {
    expect(await screen.findByText(attachments.ATTACHMENTS_UNAVAILABLE)).toBeInTheDocument();
    first.unmount();
    const second = renderSessionScreen({ session: sessionFixture({ id: 's2' }) });
    await waitFor(() => expect(editor()).toBeEnabled());
    expect(editor()).toHaveValue('');
    expect(peekPendingShare()?.files).toHaveLength(1);
    second.unmount();
    renderSessionScreen();
    await waitFor(() => expect(editor()).toHaveValue('For the first session'));
    expect(peekPendingShare()).toBeNull();
  } finally {
    dropPendingShare();
  }
});

it('uses the size limit advertised by the gateway for dropped files', async () => {
  const feature = { ...attachmentFeature, max_file_bytes: 8 };
  const capabilities = {
    ...attachmentCapabilities,
    features: { ...attachmentCapabilities.features, attachments: feature },
  };
  renderSessionScreen({
    client: { cachedCapabilities: () => capabilities, capabilities: async () => capabilities },
  });
  const dropped = table();
  fireEvent.drop(editor(), { dataTransfer: carrying([dropped]) });
  await waitFor(() => expect(fromFiles).toHaveBeenCalledWith([dropped], expect.objectContaining({
    maxFileBytes: 8,
  })));
});

it('claims a drag carrying files so the browser never opens the file instead', () => {
  renderSessionScreen();
  const openedByBrowser = fireEvent.dragOver(editor(), { dataTransfer: carrying([table()]) });
  expect(openedByBrowser).toBe(false);
});

it('leaves a dragged sentence to the text box', () => {
  renderSessionScreen();
  const handledByTextBox = fireEvent.drop(editor(), {
    dataTransfer: { types: ['text/plain'], files: [] },
  });
  expect(handledByTextBox).toBe(true);
  expect(fromFiles).not.toHaveBeenCalled();
});

