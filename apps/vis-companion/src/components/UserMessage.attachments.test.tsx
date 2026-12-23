// @vitest-environment jsdom
import { act, fireEvent, render, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import { UserMessage } from './ChatContent';
import { shareArtifact } from '../lib/artifact-share';
import type { GatewayClient } from '../lib/gateway';

vi.mock('../lib/artifact-share', () => ({
  artifactShareVerb: () => 'Save',
  canShareArtifactFiles: () => false,
  shareArtifact: vi.fn(async () => 'Artifact saved.'),
}));
const log = {
  filename: 'vis-diagnostics.jsonl.gz',
  media_type: 'application/gzip',
  base64:
    'H4sIAAAAAAAC/w3KMQ6AIAxG4Z1j/LMMrtyGQNVGLMQ2LoS72/V7b+JmqUj4WGMeI1bOp3Q1LooNWi56MtK+wgR9JOarWn6Nqufm1FxYjo4VfvjpmRxNAAAA',
  size: 90,
};
afterEach(() => {
  vi.unstubAllGlobals();
  vi.clearAllMocks();
});

it('hands original log bytes to the existing save/share boundary', async () => {
  const blob = new Blob([Uint8Array.from(atob(log.base64), (c) => c.charCodeAt(0))], {
    type: log.media_type,
  });
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => ({ ok: true, blob: async () => blob })),
  );
  const view = render(<UserMessage attachments={[log]}>{''}</UserMessage>);
  fireEvent.click(view.getByRole('button', { name: `Save ${log.filename}` }));
  await waitFor(() =>
    expect(shareArtifact).toHaveBeenCalledWith(blob, log.filename, log.media_type),
  );
  expect(view.getByRole('status')).toHaveTextContent('Artifact saved.');
});

it('does not save the response body of a failed request', async () => {
  const body = vi.fn(async () => new Blob(['not the file']));
  vi.stubGlobal('fetch', vi.fn(async () => ({ ok: false, status: 404, blob: body })));
  const view = render(<UserMessage attachments={[log]}>{''}</UserMessage>);
  fireEvent.click(view.getByRole('button', { name: `Save ${log.filename}` }));
  expect(await view.findByText('Could not share file. Try again.')).toBeVisible();
  expect(body).not.toHaveBeenCalled();
  expect(shareArtifact).not.toHaveBeenCalled();
});

it('keeps a failed save retryable and missing bytes visible', async () => {
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => {
      throw new Error('Read failed');
    }),
  );
  const view = render(<UserMessage attachments={[log]}>{''}</UserMessage>);
  fireEvent.click(view.getByRole('button', { name: `Save ${log.filename}` }));
  expect(await view.findByRole('status')).toHaveTextContent('Could not share file. Try again.');
  expect(view.getByRole('button', { name: `Save ${log.filename}` })).toBeEnabled();
  view.rerender(<UserMessage attachments={[{ ...log, base64: '' }]}>{''}</UserMessage>);
  expect(view.getByRole('button', { name: `Save ${log.filename}` })).toBeDisabled();
  expect(view.getByText(log.filename)).toBeVisible();
});

// Regression, issue vis_session_id#83d1d828-d2a1-45b2-bbdc-4a5fea1ec354: a sent clip
// sat as a grey plate on iOS until it played, and its plate could not share it.
const clip = {
  filename: 'brag.mp4',
  media_type: 'video/mp4',
  base64: 'AAAAIGZ0eXBpc29t',
  size: 12,
};
const clipDataUrl = `data:${clip.media_type};base64,${clip.base64}`;

it('opens a sent clip on its first frame and shares its original bytes', async () => {
  const blob = new Blob(['clip'], { type: clip.media_type });
  const fetchClip = vi.fn(async () => ({ ok: true, blob: async () => blob }));
  vi.stubGlobal('fetch', fetchClip);
  const revoked: string[] = [];
  class StubURL extends URL {
    static createObjectURL(): string {
      return 'blob:clip';
    }
    static revokeObjectURL(url: string): void {
      revoked.push(url);
    }
  }
  vi.stubGlobal('URL', StubURL);
  const view = render(<UserMessage attachments={[clip]}>{''}</UserMessage>);

  // A `data:` clip cannot carry the seek fragment, so it plays from its own object URL.
  await waitFor(() =>
    expect(view.container.querySelector('video')).toHaveAttribute('src', 'blob:clip#t=0.001'),
  );
  fireEvent.click(view.getByRole('button', { name: `Save ${clip.filename}` }));
  await waitFor(() =>
    expect(shareArtifact).toHaveBeenCalledWith(blob, clip.filename, clip.media_type, {
      dialogTitle: 'Share video',
      noun: 'Video',
    }),
  );
  expect(fetchClip).toHaveBeenLastCalledWith(clipDataUrl);
  expect(view.getByRole('status')).toHaveTextContent('Artifact saved.');
  view.unmount();
  expect(revoked).toEqual(['blob:clip']);
});

it('plays a sent clip from its data address when its bytes cannot be read', async () => {
  vi.stubGlobal(
    'fetch',
    vi.fn(async () => {
      throw new Error('Read failed');
    }),
  );
  const view = render(<UserMessage attachments={[clip]}>{''}</UserMessage>);

  await waitFor(() =>
    expect(view.container.querySelector('video')).toHaveAttribute('src', clipDataUrl),
  );
  fireEvent.click(view.getByRole('button', { name: `Save ${clip.filename}` }));
  expect(await view.findByText('Could not share video. Try again.')).toBeVisible();
  expect(view.getByRole('button', { name: `Save ${clip.filename}` })).toBeEnabled();
  expect(shareArtifact).not.toHaveBeenCalled();
});

// Session 475b983a-62be-400c-aaf7-ff7bb4822c88: a 32 MiB recording came with each read
// of the transcript. A transcript row now leaves large bytes in the gateway's store.
function stubObjectUrls() {
  let count = 0;
  const create = vi.fn((_blob: Blob) => `blob:attachment-${++count}`);
  const revoke = vi.fn();
  vi.stubGlobal('URL', class extends URL {
    static createObjectURL = create;
    static revokeObjectURL = revoke;
  });
  return { create, revoke };
}

function storeOf(blobs: Record<string, Blob>) {
  const fetchAttachmentBlob = vi.fn(async (_sid: string, _tid: string, id: string) => blobs[id]);
  return { fetchAttachmentBlob, client: { fetchAttachmentBlob } as unknown as GatewayClient };
}

it('loads a picture whose bytes its transcript row left in the store', async () => {
  const { create, revoke } = stubObjectUrls();
  const first = new Blob(['first image'], { type: 'image/png' });
  const second = new Blob(['second image'], { type: 'image/png' });
  const { client, fetchAttachmentBlob } = storeOf({ a1: first, a2: second });
  const view = render(
    <UserMessage
      attachments={[{ id: 'a1', filename: 'shot.png', media_type: 'image/png', size: 900_000 }]}
      client={client}
      sid="s1"
      turnId="t1"
    >
      {''}
    </UserMessage>,
  );

  // A sent picture is a chip in the line; the chip opens it.
  expect(view.container.querySelector('img')).toBeNull();
  fireEvent.click(view.getByRole('button', { name: 'Image #1' }));
  await waitFor(() =>
    expect(document.body.querySelector('[aria-modal="true"] img')).toHaveAttribute('src', 'blob:attachment-1'),
  );
  expect(create).toHaveBeenCalledWith(first);
  expect(fetchAttachmentBlob).toHaveBeenCalledWith('s1', 't1', 'a1', expect.any(AbortSignal), 900_000);

  view.rerender(
    <UserMessage
      attachments={[{ id: 'a2', filename: 'next.png', media_type: 'image/png', size: 800_000 }]}
      client={client}
      sid="s1"
      turnId="t1"
    >
      {''}
    </UserMessage>,
  );
  if (!document.body.querySelector('[aria-modal="true"]')) {
    fireEvent.click(view.getByRole('button', { name: 'Image #1' }));
  }
  await waitFor(() =>
    expect(document.body.querySelector('[aria-modal="true"] img')).toHaveAttribute('src', 'blob:attachment-2'),
  );
  expect(create).toHaveBeenCalledWith(second);
  expect(revoke.mock.calls).toEqual([['blob:attachment-1']]);
  view.unmount();
  expect(revoke.mock.calls).toEqual([['blob:attachment-1'], ['blob:attachment-2']]);
});

it('shows a recording’s duration and waveform and only streams on Play', async () => {
  const url = 'http://gateway.test/v1/sessions/s1/turns/t1/attachments/a2?expires=123&ticket=abc';
  let allowLink!: (url: string) => void;
  const turnAttachmentStreamUrl = vi.fn(() => new Promise<string>((resolve) => { allowLink = resolve; }));
  const fetchAttachmentBlob = vi.fn();
  const play = vi.spyOn(HTMLMediaElement.prototype, 'play').mockResolvedValue();
  try {
    const view = render(
      <UserMessage
        attachments={[
          { id: 'a2', filename: 'talk.wav', media_type: 'audio/mp4', size: 2_000_000, duration_ms: 2_745_410, peaks: [20, 100, 40] },
        ]}
        client={{ turnAttachmentStreamUrl, fetchAttachmentBlob } as unknown as GatewayClient}
        sid="s1"
        turnId="t1"
      >
        {''}
      </UserMessage>,
    );
    const audio = view.container.querySelector('audio')!;
    const waveform = view.getByRole('slider', { name: 'Seek' });
    expect(view.getByText('talk.wav')).toBeVisible();
    expect(view.getByRole('button', { name: 'Save talk.m4a' })).toBeVisible();
    expect(view.getByText('0:00 / 45:45')).toBeVisible();
    expect(view.getByText(/M4A · .+ · 45:45/)).toBeVisible();
    expect(Array.from(waveform.querySelectorAll('rect'), (bar) => bar.getAttribute('height'))).toEqual(['8', '40', '16']);
    expect(audio).not.toHaveAttribute('src');
    expect(audio).toHaveAttribute('preload', 'none');
    expect(turnAttachmentStreamUrl).not.toHaveBeenCalled();
    expect(fetchAttachmentBlob).not.toHaveBeenCalled();
    vi.spyOn(waveform, 'getBoundingClientRect').mockReturnValue(new DOMRect(10, 0, 100, 20));
    fireEvent(waveform, new MouseEvent('pointerdown', { bubbles: true, clientX: 60 }));
    expect(view.getByText('22:52 / 45:45')).toBeVisible();
    expect(waveform.querySelectorAll('.fill-accent-ink')).toHaveLength(2);
    expect(turnAttachmentStreamUrl).not.toHaveBeenCalled();
    fireEvent.click(view.getByRole('button', { name: 'Play' }));
    expect(view.getByRole('button', { name: 'Loading recording' })).toBeDisabled();
    expect(turnAttachmentStreamUrl).toHaveBeenCalledWith('s1', 't1', 'a2', expect.any(AbortSignal));
    await act(async () => allowLink(url));
    expect(audio).toHaveAttribute('src', url);
    expect(audio.currentTime).toBeCloseTo(1372.705);
    expect(play).toHaveBeenCalledTimes(1);
    expect(fetchAttachmentBlob).not.toHaveBeenCalled();
  } finally {
    play.mockRestore();
  }
});

it('falls back to a Blob on Play and reuses it when sharing on an older gateway', async () => {
  stubObjectUrls();
  const blob = new Blob(['recording'], { type: 'audio/mp4' });
  const { fetchAttachmentBlob } = storeOf({ a2: blob });
  const turnAttachmentStreamUrl = vi.fn().mockResolvedValue(null);
  const fetchMock = vi.fn();
  vi.stubGlobal('fetch', fetchMock);
  const view = render(
    <UserMessage
      attachments={[{ id: 'a2', filename: 'talk.m4a', media_type: 'audio/mp4', size: 33_208_749 }]}
      client={{ turnAttachmentStreamUrl, fetchAttachmentBlob } as unknown as GatewayClient}
      sid="s1"
      turnId="t1"
    >
      {''}
    </UserMessage>,
  );

  expect(view.getByRole('slider', { name: 'Seek' }).querySelectorAll('rect')).toHaveLength(64);
  expect(fetchAttachmentBlob).not.toHaveBeenCalled();
  fireEvent.click(view.getByRole('button', { name: 'Play' }));
  await waitFor(() => expect(view.container.querySelector('audio')).toHaveAttribute('src', 'blob:attachment-1'));
  expect(fetchAttachmentBlob).toHaveBeenCalledTimes(1);
  fireEvent.click(view.getByRole('button', { name: 'Save talk.m4a' }));
  await waitFor(() => expect(shareArtifact).toHaveBeenCalledWith(blob, 'talk.m4a', 'audio/mp4', {
    dialogTitle: 'Share recording',
    noun: 'Recording',
  }));
  expect(fetchAttachmentBlob).toHaveBeenCalledTimes(1);
  expect(fetchMock).not.toHaveBeenCalled();
});

it('retries a failed link request without falling back to a Blob', async () => {
  const url = 'http://gateway.test/recording';
  const turnAttachmentStreamUrl = vi.fn().mockRejectedValueOnce(new Error('offline')).mockResolvedValue(url);
  const fetchAttachmentBlob = vi.fn();
  const view = render(
    <UserMessage
      attachments={[{ id: 'a2', filename: 'talk.m4a', media_type: 'audio/mp4', size: 33_208_749 }]}
      client={{ turnAttachmentStreamUrl, fetchAttachmentBlob } as unknown as GatewayClient}
      sid="s1"
      turnId="t1"
    >
      {''}
    </UserMessage>,
  );

  fireEvent.click(view.getByRole('button', { name: 'Play' }));
  fireEvent.click(await view.findByRole('button', { name: 'Retry playback' }));
  await waitFor(() => expect(view.container.querySelector('audio')).toHaveAttribute('src', url));
  expect(turnAttachmentStreamUrl).toHaveBeenCalledTimes(2);
  expect(fetchAttachmentBlob).not.toHaveBeenCalled();
});

it('aborts an outstanding download and ignores its result after unmount', async () => {
  const { create } = stubObjectUrls();
  let complete!: (blob: Blob) => void;
  const download = new Promise<Blob>((resolve) => { complete = resolve; });
  const fetchAttachmentBlob = vi.fn((_sid: string, _tid: string, _id: string, _signal: AbortSignal) => download);
  const view = render(
    <UserMessage
      attachments={[{ id: 'abort-picture', filename: 'shot.png', media_type: 'image/png' }]}
      client={{ fetchAttachmentBlob } as unknown as GatewayClient}
      sid="s1"
      turnId="t1"
    >
      {''}
    </UserMessage>,
  );

  expect(fetchAttachmentBlob).not.toHaveBeenCalled();
  fireEvent.click(view.getByRole('button', { name: 'Image #1' }));
  const signal = fetchAttachmentBlob.mock.calls[0]?.[3];
  expect(signal?.aborted).toBe(false);
  view.unmount();
  expect(signal?.aborted).toBe(true);
  await act(async () => complete(new Blob(['late'], { type: 'image/png' })));
  expect(create).not.toHaveBeenCalled();
});

it('keeps a small download in the store until Save and reuses the bytes', async () => {
  stubObjectUrls();
  const blob = new Blob(['log'], { type: log.media_type });
  const { client, fetchAttachmentBlob } = storeOf({ a1: blob });
  const file = { id: 'a1', filename: log.filename, media_type: log.media_type, size: blob.size };
  const view = render(<UserMessage attachments={[file]} client={client} sid="s1" turnId="t1">{''}</UserMessage>);
  expect(fetchAttachmentBlob).not.toHaveBeenCalled();
  const save = view.getByRole('button', { name: `Save ${log.filename}` });
  fireEvent.click(save);
  await waitFor(() => expect(shareArtifact).toHaveBeenCalledWith(blob, log.filename, log.media_type));
  fireEvent.click(save);
  await waitFor(() => expect(shareArtifact).toHaveBeenCalledTimes(2));
  expect(fetchAttachmentBlob).toHaveBeenCalledOnce();
});

it('loads a stored clip once when its request approaches the viewport', async () => {
  stubObjectUrls();
  let deliver!: IntersectionObserverCallback;
  const disconnect = vi.fn();
  vi.stubGlobal('IntersectionObserver', class {
    constructor(callback: IntersectionObserverCallback) { deliver = callback; }
    observe() {}
    disconnect = disconnect;
  });
  const { client, fetchAttachmentBlob } = storeOf({ movie: new Blob(['clip'], { type: 'video/mp4' }) });
  const clip = { id: 'movie', filename: 'clip.mp4', media_type: 'video/mp4', size: 7 };
  render(<UserMessage attachments={[clip]} client={client} sid="s1" turnId="t1">{''}</UserMessage>);
  expect(fetchAttachmentBlob).not.toHaveBeenCalled();
  const report = (isIntersecting: boolean) => deliver([{ isIntersecting } as IntersectionObserverEntry], {} as IntersectionObserver);
  act(() => report(false));
  expect(fetchAttachmentBlob).not.toHaveBeenCalled();
  await act(async () => report(true));
  expect(fetchAttachmentBlob).toHaveBeenCalledOnce();
  expect(disconnect).toHaveBeenCalled();
});
