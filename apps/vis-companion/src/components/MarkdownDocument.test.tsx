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
  expect(preview).toContain('bg-document');
  expect(preview).toContain('min-h-full');
  cleanup();
  render(<TextBody text="# Policy" name="a.md" mime="text/markdown" />);
  expect(preview).toBe(screen.getByRole('heading', { name: 'Policy' }).closest('article')?.className);
});

it('spaces linked badges and wrapped downloads independently of HTML whitespace', () => {
  const links = ['License', 'Documentation'].map(label =>
    `<a href="https://example.com"><img src="https://example.com/badge.svg" alt="${label}"></a>`
  );
  const text = `<div align="center"><h2>${links.join('\n  ')}</h2></div>\n\n<p>${links.join('')}</p>\n\n<p>Read ${links[0]}</p>`;
  render(<TextBody text={text} name="README.md" mime="text/markdown" />);
  const heading = screen.getByRole('heading');
  expect(heading.closest('article')).toHaveClass('py-(--layout-lg)');
  expect(heading).toHaveClass('justify-center');
  const [downloads, prose] = document.querySelectorAll('article p');
  for (const row of [heading, downloads]) {
    expect(row).toHaveClass('flex', 'flex-wrap', 'gap-(--layout-sm)', 'my-(--layout-md)');
  }
  expect(prose).not.toHaveClass('flex');
});
