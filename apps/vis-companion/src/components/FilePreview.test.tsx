// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';
import type { GatewayClient } from '../lib/gateway';
import { FilePreview } from './FilePreview';

afterEach(cleanup);

const PATH = '/Users/ana/vis/src/app.ts';

function gateway(overrides: Record<string, unknown> = {}): GatewayClient {
  return {
    readPath: vi.fn().mockResolvedValue({
      kind: 'text',
      path: PATH,
      line: 12,
      first_line: 10,
      lines: ['ten', 'eleven', 'twelve', 'thirteen'],
      is_truncated: false,
      size_bytes: 40,
    }),
    openPath: vi.fn().mockResolvedValue({ path: PATH, is_open: true }),
    fileOpeners: vi.fn().mockResolvedValue([{ id: 'finder', label: 'Finder' }]),
    ...overrides,
  } as unknown as GatewayClient;
}

function show(client: GatewayClient, line?: number) {
  render(<FilePreview client={client} sid="session-1" path={PATH} line={line} onClose={vi.fn()} />);
}

it.each(['page.HTM'])('opens %s only on request in an isolated script frame', async (path) => {
  const lines = ['<!doctype html>', '<style>p{color:red}</style>', '<p>Hello</p>', '<script>document.title="ready"</script>'];
  const readPath = vi.fn().mockResolvedValue({ kind: 'text', path, first_line: 1, lines, is_truncated: false });
  render(<FilePreview client={gateway({ readPath })} sid="s1" path={path} onClose={vi.fn()} />);
  const toggle = await screen.findByRole('button', { name: 'HTML preview' });
  expect(screen.getByLabelText(`Close ${path}`).parentElement).toHaveClass('edge-start', 'edge-end');
  expect(document.querySelector('iframe')).toBeNull();
  fireEvent.click(toggle);
  const frame = document.querySelector('iframe');
  expect(frame).toHaveAttribute('title', path);
  expect(frame).toHaveAttribute('sandbox', 'allow-scripts');
  expect(frame).toHaveAttribute('srcdoc', lines.join('\n'));
  fireEvent.click(toggle);
  expect(frame).not.toBeInTheDocument();
  expect(readPath).toHaveBeenCalledOnce();
});

it('compensates only for a sandbox viewport reduced by the device scale', async () => {
  vi.stubGlobal('devicePixelRatio', 3);
  try {
    const path = 'page.html';
    const readPath = vi.fn().mockResolvedValue({ kind: 'text', path, first_line: 1, lines: ['Hello'], is_truncated: false });
    render(<FilePreview client={gateway({ readPath })} sid="s1" path={path} onClose={vi.fn()} />);
    fireEvent.click(await screen.findByRole('button', { name: 'HTML preview' }));
    const probe = document.querySelector<HTMLIFrameElement>('iframe[aria-hidden="true"]');
    expect(probe).not.toBeNull();
    const frame = document.querySelector<HTMLIFrameElement>('iframe[title="page.html"]');
    fireEvent(window, new MessageEvent('message', { source: frame!.contentWindow, data: { previewWidth: 100 } }));
    expect(frame!.style.width).toBe('');
    fireEvent(window, new MessageEvent('message', { source: probe!.contentWindow, data: { previewWidth: 100 } }));
    expect(frame!.style.width).toBe('300%');
    expect(frame!.style.height).toBe('300%');
  } finally {
    vi.unstubAllGlobals();
  }
});

it('does not execute a partial HTML file', async () => {
  const path = 'page.html';
  const readPath = vi.fn().mockResolvedValue({ kind: 'text', path, first_line: 1, lines: ['partial'], is_truncated: true });
  render(<FilePreview client={gateway({ readPath })} sid="s1" path={path} onClose={vi.fn()} />);
  await screen.findByText(/Partial preview/);
  expect(screen.queryByLabelText('HTML preview')).toBeNull();
});

it('switches the phone sheet between Markdown source and preview', async () => {
  const path = 'CHANGELOG.md';
  const client = gateway({ readPath: vi.fn().mockResolvedValue({
    kind: 'text', path, line: 1, first_line: 1, lines: ['# Changes'], is_truncated: false, size_bytes: 9,
  }) });
  render(<FilePreview client={client} sid="session-1" path={path} onClose={vi.fn()} />);
  const preview = await screen.findByRole('button', { name: 'Markdown preview' });
  expect(preview.querySelector('.lucide-eye-off')).toBeInTheDocument();
  expect(preview.nextElementSibling).toHaveTextContent(path);
  fireEvent.click(preview);
  expect(await screen.findByRole('heading', { name: 'Changes' })).toBeVisible();
  expect(preview.querySelector('.lucide-eye')).toBeInTheDocument();
  fireEvent.click(preview);
  expect(screen.queryByRole('heading', { name: 'Changes' })).toBeNull();
  expect(client.readPath).toHaveBeenCalledTimes(1);
});

it('reads the file where the session is being read, standing at the pressed line', async () => {
  const client = gateway();
  show(client, 12);

  await waitFor(() => expect(screen.getByText('twelve')).toBeVisible());
  expect(client.readPath).toHaveBeenCalledWith('session-1', PATH, 12, expect.anything());
  expect(screen.getByText('ten').closest('[data-line]')).toHaveAttribute('data-line', '10');
  const anchored = [...document.querySelectorAll('[data-anchor="true"]')];
  expect(anchored).toHaveLength(1);
  expect(anchored[0].textContent).toContain('twelve');
});

it('says when the file runs past what a preview reads', async () => {
  show(
    gateway({
      readPath: vi.fn().mockResolvedValue({
        kind: 'text',
        path: PATH,
        line: 1,
        first_line: 1,
        lines: ['one'],
        is_truncated: true,
        size_bytes: 9_000_000,
      }),
    }),
  );

  await waitFor(() => expect(screen.getByText(/Partial preview/)).toBeVisible());
});

// The PNG signature: bytes above 0x7f and a zero byte must survive the decoder.
const PNG_BYTES = [0x89, 0x50, 0x4e, 0x47, 0x0d, 0x0a, 0x1a, 0x0a, 0x00, 0xff];

// #432: a PNG linked from Activity opened a text sheet that said "that file is not text".
it('shows a picture in the image viewer when the file is an image', async () => {
  const data = btoa(String.fromCharCode(...PNG_BYTES));
  const client = gateway({
    readPath: vi.fn().mockResolvedValue({
      kind: 'image',
      path: '/tmp/shot.png',
      media_type: 'image/png',
      data,
      size_bytes: PNG_BYTES.length,
    }),
  });
  render(<FilePreview client={client} sid="session-1" path="/tmp/shot.png" onClose={vi.fn()} />);

  const picture = await screen.findByRole('img', { name: 'shot.png' });
  const src = picture.getAttribute('src') ?? '';
  expect(src).toBe(`data:image/png;base64,${data}`);
  const bytes = atob(src.slice(src.indexOf(',') + 1));
  expect([...bytes].map((char) => char.charCodeAt(0))).toEqual(PNG_BYTES);
});

it('offers the editor for a binary file that is not a picture', async () => {
  const client = gateway({
    readPath: vi.fn().mockResolvedValue({ kind: 'binary', path: '/tmp/app.zip', size_bytes: 8 }),
  });
  render(<FilePreview client={client} sid="session-1" path="/tmp/app.zip" onClose={vi.fn()} />);

  await waitFor(() => expect(screen.getByText(/No preview for this file type/)).toBeVisible());
  expect(await screen.findByRole('button', { name: 'Open in Finder' })).toBeVisible();
});

// Review of #432: a kind from a newer gateway kept an older Companion on "Reading…" forever.
it('stops reading when the gateway answers with a kind it does not know', async () => {
  const client = gateway({
    readPath: vi.fn().mockResolvedValue({ kind: 'archive', path: '/tmp/app.tar', size_bytes: 8 }),
  });
  render(<FilePreview client={client} sid="session-1" path="/tmp/app.tar" onClose={vi.fn()} />);

  await waitFor(() => expect(screen.getByText(/No preview for this file type/)).toBeVisible());
  expect(screen.queryByText(/Reading app\.tar/)).toBeNull();
});

const EPISODE = '/Users/me/Podcasts/final/episode.mp3';
const STREAM = '/v1/sessions/session-1/fs/file/content?path=%2FUsers%2Fme%2FPodcasts%2Ffinal%2Fepisode.mp3&ticket=t1';

function media(overrides: Record<string, unknown> = {}) {
  return {
    kind: 'media',
    path: EPISODE,
    media_type: 'audio/mpeg',
    size_bytes: 148_000_000,
    content_url: STREAM,
    expires_at: Date.now() + 60_000,
    ...overrides,
  };
}

function mediaGateway(readPath: ReturnType<typeof vi.fn>): GatewayClient {
  return gateway({
    readPath,
    gatewayUrl: (path: string) => `http://studio.local:7777${path}`,
  });
}

// #449: a 148 MB recording on the gateway machine had no preview, so it could not be played.
it('plays a recording from the stream address of the gateway, without a download first', async () => {
  const fetchSpy = vi.fn();
  vi.stubGlobal('fetch', fetchSpy);
  const createObjectURL = vi.fn();
  vi.stubGlobal('URL', Object.assign(URL, { createObjectURL }));
  render(
    <FilePreview client={mediaGateway(vi.fn().mockResolvedValue(media()))} sid="session-1" path={EPISODE} onClose={vi.fn()} />,
  );

  await screen.findByRole('button', { name: 'Play' });
  const audio = document.querySelector('audio');
  expect(audio).toHaveAttribute('src', `http://studio.local:7777${STREAM}`);
  expect(screen.getByText('episode.mp3', { selector: 'figcaption span' })).toBeVisible();
  expect(screen.getByText(/MP3 · 141(\.\d)?MB/i)).toBeVisible();
  expect(fetchSpy).not.toHaveBeenCalled();
  expect(createObjectURL).not.toHaveBeenCalled();
  vi.unstubAllGlobals();
});

it('plays a video in a video element from the stream address', async () => {
  render(
    <FilePreview
      client={mediaGateway(vi.fn().mockResolvedValue(media({ media_type: 'video/mp4', path: '/tmp/demo.mp4' })))}
      sid="session-1"
      path="/tmp/demo.mp4"
      onClose={vi.fn()}
    />,
  );

  await waitFor(() => expect(document.querySelector('video')).not.toBeNull());
  expect(document.querySelector('video')).toHaveAttribute('src', `http://studio.local:7777${STREAM}`);
  expect(document.querySelector('audio')).toBeNull();
});

it('reads a new stream address once when the old one expired', async () => {
  const fresh = `${STREAM.replace('t1', 't2')}`;
  const readPath = vi
    .fn()
    .mockResolvedValueOnce(media({ expires_at: Date.now() - 1 }))
    .mockResolvedValueOnce(media({ content_url: fresh, expires_at: Date.now() - 1 }));
  render(<FilePreview client={mediaGateway(readPath)} sid="session-1" path={EPISODE} onClose={vi.fn()} />);

  await screen.findByRole('button', { name: 'Play' });
  fireEvent.error(document.querySelector('audio')!);
  await waitFor(() =>
    expect(document.querySelector('audio')).toHaveAttribute('src', `http://studio.local:7777${fresh}`),
  );
  expect(readPath).toHaveBeenCalledTimes(2);

  // The new address fails too: the sheet says so and does not read again.
  fireEvent.error(document.querySelector('audio')!);
  await screen.findByText('Vis cannot play episode.mp3.');
  expect(readPath).toHaveBeenCalledTimes(2);
});

it('renders document HTML, local images and inline Markdown without active content', async () => {
  const path = 'docs/README.md';
  const lines = [
    '<p align="center"><picture><source media="(prefers-color-scheme: dark)" srcset="dark.png">',
    '<img src="logo.png" width="240" alt="Vis" onerror="bad()"></picture></p>',
    '', 'Read <kbd>**Enter**</kbd> now.', '',
    '<div style="display:none"><a href="https://example.com"><img src="https://example.com/status.svg" height="40" alt="Status"></a></div>',
    '', '<script>bad()</script>', '', '<iframe src="https://example.com"></iframe>',
    '', '<a href="javascript:bad()">Unsafe</a>', '', '`<b>literal</b>`',
  ];
  const readPath = vi.fn().mockResolvedValueOnce({kind: 'text', path, first_line: 1, lines, is_truncated: false})
    .mockResolvedValue({kind: 'image', media_type: 'image/png', data: 'YWJj'});
  render(<FilePreview client={gateway({readPath})} sid="s1" path={path} onClose={vi.fn()} />);
  fireEvent.click(await screen.findByRole('button', { name: 'Markdown preview' }));
  const article = await screen.findByRole('article');
  const logo = await screen.findByAltText('Vis');
  expect(logo).toHaveAttribute('src', 'data:image/png;base64,YWJj');
  expect(logo.closest('.text-center')).not.toBeNull();
  expect(readPath).toHaveBeenCalledWith('s1', 'docs/logo.png', undefined, expect.anything());
  expect(article.querySelector('kbd strong')).toHaveTextContent('Enter');
  expect(article.querySelector('script,iframe,[onerror],a[href^="javascript:"]')).toBeNull();
  expect(article.querySelector('img[alt="Status"]')).toHaveAttribute('referrerpolicy', 'no-referrer');
  expect(article.querySelector('img[alt="Status"]')).toHaveStyle({ height: '40px' });
  expect(article).toHaveTextContent('<b>literal</b>');
});
