// @vitest-environment jsdom
import { cleanup, fireEvent, render, screen, waitFor } from '@testing-library/react';
import { afterEach, describe, expect, it, vi } from 'vitest';
import type { HeldAttachment } from '../lib/types';
import { ConversationAttachment, UserMessage } from './ChatContent';

afterEach(() => {
  cleanup();
  vi.restoreAllMocks();
});

describe('inline file', () => {
  function show(filename: string, media_type: string, content: string) {
    const attachment: HeldAttachment = { filename, media_type, base64: btoa(content), source: 'tool' };
    const { container } = render(<ConversationAttachment attachment={attachment} />);
    expect(screen.queryByText('You')).toBeNull();
    return container;
  }

  it('uses the conversation chip and opens the supplied picture', () => {
    const container = show('plot.png', 'image/png', 'image');
    expect(container.querySelector('[data-image]')?.textContent).toBe('Image #1');
    fireEvent.click(screen.getByText('Image #1'));
    expect(screen.getByAltText('plot.png').getAttribute('src')).toBe('data:image/png;base64,aW1hZ2U=');
  });

  it('formats shared Markdown without contacting image hosts or opening local links', async () => {
    const fetch = vi.spyOn(globalThis, 'fetch');
    const text = '**Report**\n\n![private](https://example.test/seen)\n\n[local](file:///private/file)';
    show('report.md', 'text/markdown', text);
    fireEvent.click(screen.getByRole('button', { name: 'Open report.md' }));
    expect((await screen.findByText('Report')).tagName).toBe('STRONG');
    expect(document.querySelector('img[src*="example.test"]')).toBeNull();
    expect(screen.getByText('private')).toBeTruthy();
    expect(screen.getByText('local').closest('a,button')).toBeNull();
    expect(fetch.mock.calls.map(([url]) => url)).toEqual([`data:text/markdown;base64,${btoa(text)}`]);
  });

  it('opens text in the document viewer using only inline data', async () => {
    const fetch = vi.spyOn(globalThis, 'fetch');
    show('report.txt', 'text/plain', 'Local document');
    fireEvent.click(screen.getByRole('button', { name: 'Open report.txt' }));
    await screen.findByText('Local document');
    expect(fetch.mock.calls.map(([url]) => url)).toEqual([`data:text/plain;base64,${btoa('Local document')}`]);
    fireEvent.click(screen.getByRole('button', { name: 'Close report.txt' }));
  });

  it('opens the supplied CSV as a table, not in a frame', async () => {
    show('report.csv', 'text/csv', 'Name,Value\nTotal,17');
    fireEvent.click(screen.getByRole('button', { name: 'Open report.csv' }));
    expect(await screen.findByRole('grid', { name: 'report.csv' })).toHaveTextContent('Total');
    expect(document.querySelector('iframe')).toBeNull();
    fireEvent.click(screen.getByRole('button', { name: 'Close report.csv' }));
  });

  it('renders the recording player', () => {
    const container = show('memo.m4a', 'audio/mp4', 'audio');
    expect(container.querySelector('audio')).toBeTruthy();
  });

  it('renders the clip player with the inline source', async () => {
    const fetch = vi.spyOn(globalThis, 'fetch');
    const container = show('clip.mp4', 'video/mp4', 'video');
    await waitFor(() => expect(container.querySelector('video')?.getAttribute('src')).toBeTruthy());
    expect(fetch).toHaveBeenCalledWith(`data:video/mp4;base64,${btoa('video')}`);
  });

  it('offers the same download action as a user archive', () => {
    show('result.zip', 'application/zip', 'zip');
    expect(screen.getByRole('button', { name: 'Download result.zip' })).toBeEnabled();
  });
});

it('does not resolve a stored id or show tool files on the user side of a turn', () => {
  const attachment = { id: 'stored', filename: 'report.txt', media_type: 'text/plain', source: 'tool' as const };
  const fetch = vi.spyOn(globalThis, 'fetch');
  render(<ConversationAttachment attachment={attachment} />);
  render(<UserMessage attachments={[{ ...attachment, base64: btoa('hidden') }]}>Question</UserMessage>);
  expect(screen.queryByText('report.txt')).toBeNull();
  expect(fetch).not.toHaveBeenCalled();
});
