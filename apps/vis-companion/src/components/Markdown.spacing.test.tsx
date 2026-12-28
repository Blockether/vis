// @vitest-environment jsdom
import { readFileSync } from 'node:fs';
import { render, screen } from '@testing-library/react';
import { afterEach, expect, it } from 'vitest';
import { Markdown } from './Markdown';

const css = readFileSync('src/index.css', 'utf8');

afterEach(() => document.head.querySelectorAll('style[data-test]').forEach((node) => node.remove()));

// User report: the copy icon stood above the line of code, in a block with too much padding.
it.each([['js', 'files.filter(test)'], ['diff', '--- a/x\n+++ b/x\n@@ -1 +1 @@\n-a\n+b']])('centers the copy icon of a %s block on its first line', (language, code) => {
  render(<Markdown>{`\`\`\`${language}\n${code}\n\`\`\``}</Markdown>);
  const corner = screen.getByRole('button', { name: 'Copy code' }).closest('[data-code-copy]');
  expect(corner).toHaveClass('type-trace-detail', 'h-[1lh]', 'items-center', 'top-(--layout-compact)', 'right-(--layout-md)');
  expect(corner!.querySelector('button')).toHaveClass('[&_svg]:size-(--vis-icon-mark)');
  const body = corner!.parentElement!.querySelector('.py-\\(--layout-compact\\)');
  expect(body).toHaveClass('type-trace-detail');
});

// User report: the space between points grew at a table inside a list.
it('keeps a table or code close to the points around it', () => {
  const style = document.createElement('style');
  style.dataset.test = '';
  style.textContent = [...css.matchAll(/^[^\s@}/*][^{};]*\{[^{}]*\}/gm)].map(([rule]) => rule).filter((rule) => rule.includes('data-code-block')).join('\n')
    // jsdom does not resolve a variable in a margin.
    .replaceAll('var(--layout-compact)', '6px');
  document.head.append(style);
  const { container } = render(<Markdown>{'- One\n\n| File |\n| --- |\n| a.js |\n\n- Two\n  - Deep\n\n  ```js\n  a\n  ```\n\n  - Last'}</Markdown>);
  const table = screen.getByRole('region', { name: 'Table' });
  const code = container.querySelector('[data-code-block]')!;
  for (const figure of [table, code]) {
    const space = '6px';
    expect(getComputedStyle(figure).marginTop).toBe(space);
    expect(getComputedStyle(figure).marginBottom).toBe(space);
    expect(getComputedStyle(figure.previousElementSibling!).marginBottom).toBe(space);
    expect(getComputedStyle(figure.nextElementSibling!).marginTop).toBe(space);
  }
});
