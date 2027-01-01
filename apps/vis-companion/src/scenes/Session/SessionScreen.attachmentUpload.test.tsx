// @vitest-environment jsdom
import { fixedChipKeys } from '@/lib/chip-reference.fixture';
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { gatewayCall, mockGateway, reply, type GatewayCall } from '@/test-gateway';
import { GatewayClient } from '@/lib/gateway';
import { attachmentCapabilities } from '@/lib/attachment-fixtures';
import { clearDraftMessage, draftMessageKey } from '@/lib/draft-messages';
import { renderSessionScreen } from './session-screen-harness';

fixedChipKeys();

const BASE = 'http://gateway.example.com';
const PNG = Uint8Array.from([
  0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0x00, 0x00, 0x0d, 0x49, 0x48,
  0x44, 0x52, 0x00, 0x00, 0x00, 0x01, 0x00, 0x00, 0x00, 0x01, 0x08, 0x06, 0x00, 0x00,
  0x00, 0x1f, 0x15, 0xc4, 0x89, 0xff, 0xfe, 0x80,
]);

afterEach(() => {
  vi.unstubAllGlobals();
  clearDraftMessage(draftMessageKey(BASE, 's1'));
  clearDraftMessage(draftMessageKey(BASE, 's2'));
});

function gateway({ connected = true, expired = 0, queued = false, unavailable = 0, missingIds, member = false, capabilityRefused = false }: {
  connected?: boolean; expired?: number; queued?: boolean; unavailable?: number; missingIds?: string[]; member?: boolean; capabilityRefused?: boolean;
} = {}) {
  const uploads: Upload[] = [];
  const turns: { idempotency_key: string; attachments: { upload_id: string }[] }[] = [];
  class Upload {
    call?: GatewayCall;
    status = 0;
    responseText = '';
    onload?: () => void;
    onabort?: () => void;
    aborted = false;
    upload: { onprogress?: (event: { lengthComputable: boolean; loaded: number }) => void } = {};
    size = 0;

    open(method: string, url: string) { this.call = gatewayCall(url, { method }); }
    setRequestHeader() {}
    send(body: Blob) {
      this.size = body.size;
      uploads.push(this);
    }
    abort() {
      this.aborted = true;
      this.onabort?.();
    }
    progress() { this.upload.onprogress?.({ lengthComputable: true, loaded: this.size / 2 }); }
    finish(id?: string) {
      this.status = id ? 201 : 503;
      this.responseText = JSON.stringify(id ? { upload_id: id, size: this.size } : { error: { type: 'unavailable', message: 'Unavailable' } });
      this.onload?.();
    }
  }
  vi.stubGlobal('XMLHttpRequest', Upload);
  const localFetch = globalThis.fetch;
  const api = mockGateway({
    capabilities: capabilityRefused ? reply(403) : attachmentCapabilities,
    submitTurn: ({ body }) => {
      turns.push(body as (typeof turns)[number]);
      if (turns.length === unavailable) return reply(503, { error: { type: 'unavailable', message: 'Try again' } });
      return turns.length <= expired
        ? reply(400, { error: { type: 'invalid-upload', message: 'attachment upload is missing or expired', upload_ids: missingIds } })
        : reply(202, { turn_id: 't1', status: queued ? 'queued' : 'running' });
    },
  });
  if (member) {
    const gatewayFetch = globalThis.fetch;
    globalThis.fetch = (input, init) =>
      String(input).startsWith('data:') ? localFetch(input, init) : gatewayFetch(input, init);
  }
  const client = new GatewayClient({ url: BASE });
  const mount = () => renderSessionScreen({
    client: {
      ...(member && {
        isMember: true,
        cachedCapabilities: () => null,
        capabilities: (signal: AbortSignal) => client.capabilities(signal, { force: true }),
      }),
      submitTurn: client.submitTurn.bind(client),
      stageTurnAttachment: client.stageTurnAttachment.bind(client),
      discardDraftUpload: client.discardDraftUpload.bind(client),
      cachedRunningTurn: () => queued ? {
        seq: 1,
        turn: { id: 'running', status: 'running', request: 'Already running', startedAt: Date.now() },
      } : null,
    },
    subscriptions: {
      subscribeConnection: (listener: (live: boolean) => void) => {
        listener(connected);
        return () => {};
      },
    },
  });
  return { uploads, turns, client, mount, api, ...mount() };
}

async function pick() {
  fireEvent.change(screen.getByLabelText('Choose attachment files'), {
    target: { files: [new File([PNG], 'shot.png', { type: 'image/png' })] },
  });
  const remove = await screen.findByRole('button', { name: 'Remove shot.png' });
  expect(remove.querySelector('svg')).not.toHaveClass('bg-accent');
  expect(remove.parentElement).toHaveAttribute('data-slot', 'chip-remove');
  expect(remove.parentElement).toHaveClass('bg-accent', 'hover:bg-err-surface', 'hover:text-err-ink');
}

function send() {
  fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
}

it.each(['picker', 'paste', 'drop'] as const)('accepts a member device attachment through %s', async (source) => {
  const { uploads, api } = gateway({ member: true });
  const plus = screen.getByRole('button', { name: 'Choose photos, clips, recordings or files' });
  await waitFor(() => expect(plus).toBeEnabled());
  const composer = screen.getByRole('textbox', { name: 'Message Vis' });
  const filename = source === 'drop' ? 'notes.md' : 'shot.png';
  const file = source === 'drop'
    ? new File(['# Device notes'], filename, { type: 'text/markdown' })
    : new File([PNG], filename, { type: 'image/png' });
  if (source === 'picker') {
    const input = screen.getByLabelText('Choose attachment files');
    const click = vi.spyOn(input, 'click');
    fireEvent.click(plus);
    expect(click).toHaveBeenCalledOnce();
    fireEvent.change(input, { target: { files: [file] } });
  } else if (source === 'paste') {
    fireEvent.paste(composer, { clipboardData: { files: [file], items: [], getData: () => '' } });
  } else {
    fireEvent.drop(composer, { dataTransfer: { files: [file], types: ['Files'] } });
  }
  await screen.findByRole('button', { name: `Remove ${filename}` });
  if (source === 'drop') {
    fireEvent.click(screen.getByRole('button', { name: 'Preview notes.md' }));
    expect(await screen.findByText('Device notes')).toBeInTheDocument();
  } else {
    fireEvent.click(screen.getByRole('button', { name: 'Open shot.png full screen' }));
    expect(await screen.findByRole('img', { name: 'shot.png' }))
      .toHaveAttribute('src', expect.stringMatching(/^data:image\/png;base64,/));
  }
  expect(uploads[0]?.call).toMatchObject({ route: 'uploadAttachment', params: { sid: 's1' }, query: { filename } });
  expect(api.calls.map(({ route }) => route)).toEqual(['capabilities']);
});

it('does not stage a member file beyond the message total', async () => {
  const { uploads } = gateway({ member: true });
  const plus = screen.getByRole('button', { name: 'Choose photos, clips, recordings or files' });
  await waitFor(() => expect(plus).toBeEnabled());
  const input = screen.getByLabelText('Choose attachment files');
  const bytes = new Uint8Array(13 * 1024 * 1024).fill(97);
  fireEvent.change(input, { target: { files: [new File([bytes], 'first.csv', { type: 'text/csv' })] } });
  await screen.findByRole('button', { name: 'Remove first.csv' });
  fireEvent.change(input, { target: { files: [new File([bytes], 'second.csv', { type: 'text/csv' })] } });
  expect(await screen.findByText('Attachments can total up to 25 MiB per message.')).toBeInTheDocument();
  expect(screen.queryByRole('button', { name: 'Remove second.csv' })).toBeNull();
  expect(uploads).toHaveLength(1);
});

it('caps a member message at eight files', async () => {
  gateway({ member: true });
  const plus = screen.getByRole('button', { name: 'Choose photos, clips, recordings or files' });
  await waitFor(() => expect(plus).toBeEnabled());
  fireEvent.change(screen.getByLabelText('Choose attachment files'), {
    target: { files: Array.from({ length: 9 }, (_, i) => new File(['# Note'], `notes-${i + 1}.md`, { type: 'text/markdown' })) },
  });
  expect(await screen.findByText(/notes-9\.md: limit of 8 attachments reached/)).toBeInTheDocument();
  expect(plus).toBeDisabled();
  expect(screen.getAllByRole('button', { name: /^Remove notes-\d+\.md$/ })).toHaveLength(8);
});

it('keeps member text available when attachment capabilities are refused', async () => {
  const { api, uploads } = gateway({ member: true, capabilityRefused: true });
  const plus = screen.getByRole('button', { name: 'Choose photos, clips, recordings or files' });
  await waitFor(() => expect(api.to('capabilities')).toHaveLength(1));
  expect(plus).toBeDisabled();
  fireEvent.change(screen.getByRole('textbox', { name: 'Message Vis' }), { target: { value: 'Hello' } });
  send();
  await waitFor(() => expect(api.to('submitTurn')).toHaveLength(1));
  expect(api.to('submitTurn')[0]?.body).toMatchObject({ request: 'Hello' });
  expect(uploads).toHaveLength(0);
});

it('starts the upload at pick time and joins it with the existing Send progress', async () => {
  const { uploads, turns } = gateway();
  await pick();
  expect(uploads).toHaveLength(1);
  expect(uploads[0]?.call).toMatchObject({ route: 'uploadAttachment', params: { sid: 's1' } });
  expect(turns).toHaveLength(0);
  uploads[0]?.progress();
  send();
  expect(await screen.findByText('Sending attachments · 50%')).toBeInTheDocument();
  expect(turns).toHaveLength(0);
  await act(async () => uploads[0]?.finish('early'));
  expect(turns[0]?.attachments).toMatchObject([{ upload_id: 'early', reference: '[IMAGE:aaaaaaaaaaaa]' }]);
  expect(uploads).toHaveLength(1);
});

it('uses a finished draft upload when the message is queued', async () => {
  const { uploads, turns } = gateway({ queued: true });
  await pick();
  expect(uploads).toHaveLength(1);
  await act(async () => uploads[0]?.finish('early'));
  fireEvent.click(screen.getByRole('button', { name: 'Queue message' }));
  await waitFor(() => expect(turns).toHaveLength(1));
  expect(turns[0]?.attachments).toMatchObject([{ upload_id: 'early' }]);
  expect(uploads).toHaveLength(1);
});

it('uploads again at Send if the early upload failed', async () => {
  const { uploads, turns } = gateway();
  await pick();
  expect(uploads).toHaveLength(1);
  await act(async () => uploads[0]?.finish());
  send();
  await waitFor(() => expect(uploads).toHaveLength(2));
  await act(async () => uploads[1]?.finish('retry'));
  expect(turns[0]?.attachments).toMatchObject([{ upload_id: 'retry' }]);
});

it.each([1, 2])('replaces an expired id and posts the same turn key once (invalid responses: %s)', async (expired) => {
  const { uploads, turns } = gateway({ expired });
  await pick();
  expect(uploads).toHaveLength(1);
  await act(async () => uploads[0]?.finish('expired'));
  send();
  await waitFor(() => expect(uploads).toHaveLength(2));
  await act(async () => uploads[1]?.finish('fresh'));
  expect(turns).toHaveLength(2);
  expect(turns[0]?.idempotency_key).toBeTruthy();
  expect(turns[1]?.idempotency_key).toBe(turns[0]?.idempotency_key);
  expect(turns[0]?.attachments).toMatchObject([{ upload_id: 'expired' }]);
  expect(turns[1]?.attachments).toMatchObject([{ upload_id: 'fresh' }]);
  expect(uploads).toHaveLength(2);
});

it('does not send an upload that was removed from the draft', async () => {
  const { uploads, turns } = gateway();
  await pick();
  expect(uploads).toHaveLength(1);
  await act(async () => uploads[0]?.finish('removed'));
  fireEvent.click(screen.getByRole('button', { name: 'Remove shot.png' }));
  fireEvent.change(screen.getByRole('textbox', { name: 'Message Vis' }), { target: { value: 'Hello' } });
  send();
  await waitFor(() => expect(turns).toHaveLength(1));
  expect(turns[0]?.attachments).toEqual([]);
});

it('waits for Send if the gateway is not connected at pick time', async () => {
  const { uploads, turns } = gateway({ connected: false });
  await pick();
  expect(uploads).toHaveLength(0);
  send();
  await waitFor(() => expect(uploads).toHaveLength(1));
  await act(async () => uploads[0]?.finish('on-send'));
  expect(turns[0]?.attachments).toMatchObject([{ upload_id: 'on-send' }]);
});


it('aborts an unfinished upload when its file is removed', async () => {
  const { uploads } = gateway();
  await pick();
  fireEvent.click(screen.getByRole('button', { name: 'Remove shot.png' }));
  expect(uploads[0]?.aborted).toBe(true);
});

it('aborts an unfinished upload when the session changes', async () => {
  const { uploads, rerenderSession } = gateway();
  await pick();
  rerenderSession('s2');
  expect(uploads[0]?.aborted).toBe(true);
});

it.each([false, true])('reopens the same draft and checks the upload age (expired: %s)', async (expired) => {
  const { uploads, turns, unmount, mount } = gateway();
  const now = Date.now();
  const clock = vi.spyOn(Date, 'now').mockReturnValue(now);
  try {
    await pick();
    await act(async () => uploads[0]?.finish('from-draft'));
    unmount();
    clock.mockReturnValue(now + (expired ? 600_001 : 1_000));
    mount();
    await screen.findByRole('button', { name: 'Remove shot.png' });
    send();
    if (expired) {
      await waitFor(() => expect(uploads).toHaveLength(2));
      expect(turns).toHaveLength(0);
      await act(async () => uploads[1]?.finish('fresh'));
    } else {
      await waitFor(() => expect(turns).toHaveLength(1));
      expect(uploads).toHaveLength(1);
    }
    expect(turns[0]?.attachments).toMatchObject([{ upload_id: expired ? 'fresh' : 'from-draft' }]);
  } finally {
    clock.mockRestore();
  }
});


it('keeps the staged bytes when a text edit detaches an image marker', async () => {
  const { uploads, turns } = gateway();
  await pick();
  fireEvent.change(screen.getByRole('textbox', { name: 'Message Vis' }), {
    target: { value: 'Describe this picture' },
  });
  expect(uploads[0]?.aborted).toBe(false);
  await act(async () => uploads[0]?.finish('detached'));
  send();
  await waitFor(() => expect(turns).toHaveLength(1));
  expect(turns[0]?.attachments).toEqual([
    { upload_id: 'detached', filename: 'shot.png', media_type: 'image/png', size: PNG.length },
  ]);
  expect(uploads).toHaveLength(1);
});


it('does not read the attachment bytes again after staging', async () => {
  const { uploads, turns, client } = gateway();
  const file = {
    filename: 'recording.m4a',
    media_type: 'audio/mp4',
    get base64() { return btoa('bytes'); },
  };
  const readBytes = vi.spyOn(file, 'base64', 'get');
  client.stageTurnAttachment('s1', file);
  await waitFor(() => expect(uploads).toHaveLength(1));
  await act(async () => uploads[0]?.finish('from-draft'));
  readBytes.mockClear();
  const sent = client.submitTurn('s1', 'Listen', { attachments: [file], onUploadProgress: () => {} });
  await act(async () => uploads[1]?.finish('duplicate'));
  await sent;
  expect(readBytes).not.toHaveBeenCalled();
  expect(turns[0]?.attachments).toMatchObject([{ upload_id: 'from-draft' }]);
});


it.each([true, false])('retries the restored draft without re-uploading (connected at pick: %s)', async (connected) => {
  const { uploads, turns } = gateway({ connected, unavailable: 1 });
  await pick();
  if (connected) await act(async () => uploads[0]?.finish('accepted'));
  send();
  if (!connected) {
    await waitFor(() => expect(uploads).toHaveLength(1));
    await act(async () => uploads[0]?.finish('accepted'));
  }
  await screen.findByText('Try again');
  await screen.findByRole('button', { name: 'Remove shot.png' });
  send();
  // Complete a duplicate if one was started, so the count is checked directly.
  await act(async () => uploads[1]?.finish('duplicate'));
  expect(uploads).toHaveLength(1);
  expect(turns).toHaveLength(2);
  expect(turns.map((turn) => turn.attachments[0]?.upload_id)).toEqual(['accepted', 'accepted']);
});


it('re-uploads only the file named in the invalid-upload response', async () => {
  const { uploads, turns } = gateway({ expired: 1, missingIds: ['missing'] });
  const input = screen.getByLabelText('Choose attachment files');
  fireEvent.change(input, {
    target: { files: ['one.png', 'two.png'].map((name) => new File([PNG], name, { type: 'image/png' })) },
  });
  await screen.findByRole('button', { name: 'Remove two.png' });
  expect(uploads).toHaveLength(2);
  await act(async () => {
    uploads[0]?.finish('present');
    uploads[1]?.finish('missing');
  });
  send();
  await waitFor(() => expect(uploads.length).toBeGreaterThan(2));
  expect(uploads).toHaveLength(3);
  await act(async () => uploads[2]?.finish('fresh'));
  expect(turns).toHaveLength(2);
  expect(turns[1]?.idempotency_key).toBe(turns[0]?.idempotency_key);
  expect(turns[1]?.attachments).toMatchObject([
    { filename: 'one.png', upload_id: 'present' },
    { filename: 'two.png', upload_id: 'fresh' },
  ]);
});
