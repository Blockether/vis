// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';

import type { GatewayClient } from '../lib/gateway';
import type { SessionFileRead } from '../lib/session-file';
import { FileBody } from './FileView';
import { TextBody } from './TextArtifact';

afterEach(cleanup);

// User report: the Markdown preview of a file did not look like Markdown anywhere else.
it('renders a file preview in the same document frame as a Markdown artifact', () => {
  const read = {
    file: { kind: 'text', lines: ['# Policy'], first_line: 1, line: 1, is_truncated: false },
    picture: null,
    failure: null,
    mediaFailed: () => {},
  } as unknown as SessionFileRead;
  render(<FileBody client={{} as GatewayClient} path="a.md" read={read} preview="Markdown" />);
  const preview = screen.getByRole('heading', { name: 'Policy' }).closest('article')?.className;
  cleanup();
  render(<TextBody text="# Policy" name="a.md" mime="text/markdown" />);
  expect(preview).toBe(screen.getByRole('heading', { name: 'Policy' }).closest('article')?.className);
});
