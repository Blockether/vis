// @vitest-environment jsdom
import { cleanup, fireEvent, render } from '@testing-library/react';
import { afterEach, expect, it, vi } from 'vitest';

import type { PendingAttachment } from '../lib/attachments';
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
    expect(button.parentElement).toHaveClass('min-h-8.5', 'items-center', 'face-app', 'type-composer-detail');
    expect(button.parentElement?.querySelector('.type-composer-badge')).toBeNull();
  }
  expect(view.getByRole('button', { name: `Open ${image.filename} full screen` })).toBeVisible();
  expect(view.container.querySelector('video')).toBeVisible();
  fireEvent.click(view.getByRole('button', { name: 'Remove comment on map.ts:4' }));
  expect(commands.removeComment).toHaveBeenCalledWith(comment);
});
