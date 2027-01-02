// @vitest-environment jsdom
import { cleanup, fireEvent, render } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import type { PendingAttachment } from '@/lib/attachments';
import { ComposerPayloadShelf } from './ComposerPayloadShelf';

const image: PendingAttachment = {
  id: 'diagram',
  filename: 'release-map.png',
  media_type: 'image/png',
  base64: 'data:image/png;base64,AA==',
  previewUrl: 'data:image/png;base64,AA==',
  size: 1,
};

afterEach(cleanup);

it('previews the selected local document and drops it on removal even with duplicate names', async () => {
  const commands = { editAttachment: vi.fn(), removeAttachment: vi.fn() };
  const doc = (id: string, text: string) => {
    const url = 'data:text/markdown;base64,' + btoa(text);
    return { id, filename: 'report.md', media_type: 'text/markdown', size: text.length, base64: url, previewUrl: url };
  };
  const first = doc('first', '# First');
  const second = doc('second', '# Second\n\n![pixel](https://example.org/pixel) [link](https://example.org/)');
  const view = render(<ComposerPayloadShelf attachments={[first, second]} commands={commands} />);
  const preview = () => view.getAllByRole('button', { name: 'Preview report.md' });
  expect(preview()[1].closest('[data-slot="chip"]')).toContainElement(view.getAllByRole('button', { name: 'Remove report.md' })[1]);
  fireEvent.click(preview()[1]);
  expect(await view.findByText('Second')).toBeVisible();
  expect(view.queryByText('First')).toBeNull();
  expect(document.querySelector('img, a[href], iframe')).toBeNull();
  fireEvent.click(view.getByRole('button', { name: 'Close report.md' }));
  expect(commands.removeAttachment).not.toHaveBeenCalled();
  fireEvent.click(preview()[1]);
  view.rerender(<ComposerPayloadShelf attachments={[first]} commands={commands} />);
  expect(view.queryByRole('button', { name: 'Close report.md' })).toBeNull();
  expect(commands.editAttachment).not.toHaveBeenCalled();
});

it('shows the author and version only for a file copied from Council', async () => {
  const commands = { editAttachment: vi.fn(), removeAttachment: vi.fn() };
  const url = 'data:text/markdown;base64,' + btoa('Account activations: 42');
  const own = { id: 'own', filename: 'own.md', media_type: 'text/markdown', size: 23, base64: url, previewUrl: url };
  const copy = { ...own, id: 'copy', filename: 'shared.md', origin: { author: 'Bob', delivery: 'delivery-id', version: 2 } };
  const view = render(<ComposerPayloadShelf attachments={[own, copy]} commands={commands} />);
  expect(view.getAllByText('From Bob · version 2')).toHaveLength(1);
  expect(view.getByRole('button', { name: 'Preview shared.md' })).toHaveTextContent('From Bob · version 2');
  expect(view.getByRole('button', { name: 'Preview own.md' })).not.toHaveTextContent('From');
  expect(view.queryByText(/delivery-id/)).toBeNull();
  fireEvent.click(view.getByRole('button', { name: 'Preview shared.md' }));
  expect(await view.findByText('Account activations: 42')).toBeVisible();
});

it('does not open active documents or remote sources in a draft', () => {
  const commands = { editAttachment: vi.fn(), removeAttachment: vi.fn() };
  const html = { ...image, filename: 'active.html', media_type: 'text/html' };
  const remote = { ...image, id: 'remote', filename: 'remote.md', media_type: 'text/markdown', previewUrl: 'https://example.org/' };
  const view = render(<ComposerPayloadShelf attachments={[html, remote]} commands={commands} />);
  expect(view.queryAllByRole('button', { name: /^Preview / })).toHaveLength(0);
});

// Regression: pasted log files were sent to the image decoder and looked broken.
it('shows pasted diagnostics as a file, not an image editor', () => {
  const commands = {
    editAttachment: vi.fn(),
    removeAttachment: vi.fn(),
  };
  const log = {
    ...image,
    id: 'logs',
    filename: 'vis-diagnostics.jsonl.gz',
    media_type: 'application/gzip',
  };
  const view = render(<ComposerPayloadShelf attachments={[log]} commands={commands} />);
  expect(view.getByText(log.filename)).toHaveAttribute('title', log.filename);
  expect(view.container.querySelector('img, video, audio')).toBeNull();
  expect(view.queryByRole('button', { name: /expand|annotate|edit image/i })).toBeNull();
  fireEvent.click(view.getByRole('button', { name: `Remove ${log.filename}` }));
  expect(commands.removeAttachment).toHaveBeenCalledWith('logs');
});

it('aligns mixed previews and comments on the same type scale and keeps their actions', () => {
  const comment = {
    key: 'note', view_id: 'view', node_id: 'node', thread_id: 'thread',
    label: 'map.ts:4', reference: '[COMMENT map.ts:4]', detail: 'Check this',
  };
  const attachments = [
    { ...image, reference: '[IMAGE 1]' },
    { ...image, id: 'clip', filename: 'clip.mp4', media_type: 'video/mp4' },
    { ...image, id: 'voice', filename: 'voice.wav', media_type: 'audio/wav' },
    { ...image, id: 'doc', filename: 'notes.pdf', media_type: 'application/pdf' },
  ];
  const commands = { editAttachment: vi.fn(), removeAttachment: vi.fn(), removeComment: vi.fn() };
  const view = render(
    <ComposerPayloadShelf attachments={attachments} comments={[comment]} commands={commands} />,
  );
  const buttons = view.getAllByRole('button', { name: /^Remove / });
  expect(buttons).toHaveLength(5);
  for (const button of buttons) {
    const chip = button.closest('[data-slot="chip"]');
    expect(chip).toHaveClass('type-composer-detail');
    expect(chip?.querySelector('[data-slot="chip-remove"]')).toContainElement(button);
    expect(chip?.querySelector('button button')).toBeNull();
  }
  expect(view.getByRole('button', { name: `Open ${image.filename} full screen` })).toBeVisible();
  expect(view.container.querySelector('video')).toBeVisible();
  fireEvent.click(view.getByRole('button', { name: 'Remove comment on map.ts:4' }));
  expect(commands.removeComment).toHaveBeenCalledWith(comment);
});
