// @vitest-environment jsdom
import { act, fireEvent, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { GatewayClient } from '../lib/gateway';
import { clearDraftMessage, draftMessageKey } from '../lib/draft-messages';
import { renderSessionScreen } from './session-screen-harness';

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

function gateway({ connected = true, expired = 0, queued = false, unavailable = 0, missingIds }: {
  connected?: boolean; expired?: number; queued?: boolean; unavailable?: number; missingIds?: string[];
} = {}) {
  const uploads: Upload[] = [];
  const turns: { idempotency_key: string; attachments: { upload_id: string }[] }[] = [];
  class Upload {
    path = '';
    status = 0;
    responseText = '';
    onload?: () => void;
    onabort?: () => void;
    aborted = false;
    upload: { onprogress?: (event: { lengthComputable: boolean; loaded: number }) => void } = {};
    size = 0;

    open(_method: string, url: string) { this.path = new URL(url).pathname; }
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
      this.responseText = JSON.stringify(id ? { upload_id: id, size: this.size } : { error: { message: 'Unavailable' } });
      this.onload?.();
    }
  }
  vi.stubGlobal('XMLHttpRequest', Upload);
  vi.stubGlobal('fetch', vi.fn(async (url: string, init?: RequestInit) => {
    if (init?.method !== 'POST' || !url.endsWith('/turns')) return new Response('{}');
    turns.push(JSON.parse(String(init.body)));
    if (turns.length === unavailable) {
      return Response.json({ error: { message: 'Try again' } }, { status: 503 });
    }
    return turns.length <= expired
      ? Response.json({ error: { type: 'invalid-upload', message: 'attachment upload is missing or expired', upload_ids: missingIds } }, { status: 400 })
      : Response.json({ turn_id: 't1', status: queued ? 'queued' : 'running' }, { status: 202 });
  }));
  const client = new GatewayClient({ url: BASE });
  const mount = () => renderSessionScreen({
    client: {
      submitTurn: client.submitTurn.bind(client),
      stageTurnAttachment: client.stageTurnAttachment.bind(client),
      discardDraftUpload: client.discardDraftUpload.bind(client),
      cachedRunningTurn: () => queued ? {
        seq: 1,
        turn: { id: 'running', status: 'running', request: 'Already running', answer: '', iterations: [], startedAt: Date.now() },
      } : null,
    },
    subscriptions: {
      subscribeConnection: (listener: (live: boolean) => void) => {
        listener(connected);
        return () => {};
      },
    },
  });
  return { uploads, turns, client, mount, ...mount() };
}

async function pick() {
  fireEvent.change(screen.getByLabelText('Choose attachment files'), {
    target: { files: [new File([PNG], 'shot.png', { type: 'image/png' })] },
  });
  await screen.findByRole('button', { name: 'Remove shot.png' });
}

function send() {
  fireEvent.click(screen.getByRole('button', { name: 'Send message' }));
}

it('starts the upload at pick time and joins it with the existing Send progress', async () => {
  const { uploads, turns } = gateway();
  await pick();
  expect(uploads).toHaveLength(1);
  expect(uploads[0]?.path).toBe('/v1/sessions/s1/attachments');
  expect(turns).toHaveLength(0);
  uploads[0]?.progress();
  send();
  expect(await screen.findByText('Sending attachments · 50%')).toBeInTheDocument();
  expect(turns).toHaveLength(0);
  await act(async () => uploads[0]?.finish('early'));
  expect(turns[0]?.attachments).toMatchObject([{ upload_id: 'early', reference: '[IMAGE #1]' }]);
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
  expect(uploads).toHaveLength(1);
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
