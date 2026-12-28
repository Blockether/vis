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

// User report: a list below "1." went further in than a list below a point.
it('moves each nested list in by one marker, whatever the marker of its item is', () => {
  const item = css.match(/\.markdown-list > li \{[^}]*\}/)?.[0];
  const numbered = css.match(/ol\.markdown-list > li \{[^}]*\}/)?.[0];
  const nested = css.match(/\.markdown-list > li > \.markdown-list \{[^}]*\}/)?.[0];
  expect(item).toContain('--item-column: var(--layout-marker);');
  expect(numbered).toContain('--item-column: var(--marker-column, var(--layout-counter));');
  expect(nested).toContain('margin-left: calc(var(--layout-marker) - var(--item-column));');
});

// User report: a list right below "1." stood far away. Without an indent it is a list of its own.
it.each(['1. One\n- a\n- b\n\n2. Two', '1. One\n\n- a\n- b\n\n2. Two', '1. One\n  - a\n  - b\n2. Two'])('keeps a list close to its number, and the next number further away: %j', (text) => {
  const style = document.createElement('style');
  style.dataset.test = '';
  style.textContent = [...css.matchAll(/^[^\s@}/*][^{};]*\{[^{}]*\}/gm)].map(([rule]) => rule)
    .filter((rule) => /\+ (ol)?\.markdown-list/.test(rule)).join('\n')
    .replaceAll('var(--layout-hairline)', '2px').replaceAll('var(--layout-sm)', '8px');
  document.head.append(style);
  render(<Markdown>{text}</Markdown>);
  const lists = screen.getAllByRole('list');
  expect(lists).toHaveLength(3);
  for (const list of lists.slice(1)) {
    expect(list.previousElementSibling).toHaveClass('markdown-list');
    expect(getComputedStyle(list).marginTop).toBe(list.tagName === 'OL' ? '8px' : '2px');
    expect(getComputedStyle(list.previousElementSibling!).marginBottom).toBe('0px');
  }
});

// User report: the description below "2." stood far below it, and not where the points start.
it.each([
  ['inside the item', '1. One\n\n   Text.\n\n   - a\n2. Two', '-7px'],
  ['between two lists', '1. One\n\nText.\n\n- a', '0px'],
])('keeps a description %s close to its number and level with the points', (_, source, shift) => {
  const style = document.createElement('style');
  style.dataset.test = '';
  style.textContent = [...css.matchAll(/^[^\s@}/*][^{};]*\{[^{}]*\}/gm)].map(([rule]) => rule)
    .filter((rule) => rule.includes('.markdown-list')).join('\n')
    // jsdom does not resolve a variable in a margin.
    .replaceAll('calc(var(--layout-marker) - var(--item-column))', '-7px')
    .replaceAll('var(--layout-hairline)', '2px');
  document.head.append(style);
  render(<Markdown>{source}</Markdown>);
  const text = screen.getByText('Text.');
  expect(getComputedStyle(text).marginTop).toBe('2px');
  expect(getComputedStyle(text.previousElementSibling!).marginBottom).toBe('0px');
  expect(getComputedStyle(text).marginLeft).toBe(shift);
});

// User report: "2." stood as close to the points of "1." as they stand to each other, and a
// point stood too far below the description of the point before it.
it.each([
  ['a list', '1. One\n   - a\n2. Two\n3. Three'],
  ['a description', '- One\n\n  Text.\n- Two\n- Three'],
])('sets the point after one with %s apart, and no other', (_, source) => {
  const style = document.createElement('style');
  style.dataset.test = '';
  style.textContent = [...css.matchAll(/^[^\s@}/*][^{};]*\{[^{}]*\}/gm)].map(([rule]) => rule)
    .filter((rule) => rule.includes('.markdown-list')).join('\n').replaceAll('var(--layout-sm)', '8px');
  document.head.append(style);
  const { container } = render(<Markdown>{source}</Markdown>);
  const [first, second, third] = container.querySelectorAll('.markdown-list:not(li *) > li');
  expect(getComputedStyle(second).marginTop).toBe('8px');
  expect(getComputedStyle(third).marginTop).not.toBe('8px');
  expect(getComputedStyle(first.lastElementChild!).marginBottom).toMatch(/^0(px)?$/);
});

// User report: with "---" between them, "1." and "2." are lists of their own, and "2." stood
// as close to the points of "1." as the points to each other.
it.each([
  ['a list', '1. One\n   - a\n\n---\n\n2. Two', '8px'],
  ['a description', '1. One\n\n   Text.\n\n---\n\n2. Two', '8px'],
  ['one line', '1. One\n\n---\n\n2. Two', '2px'],
])('sets the next list apart after a last point with %s', (_, source, space) => {
  const style = document.createElement('style');
  style.dataset.test = '';
  style.textContent = [...css.matchAll(/^[^\s@}/*][^{};]*\{[^{}]*\}/gm)].map(([rule]) => rule)
    .filter((rule) => rule.includes('.markdown-list')).join('\n')
    .replaceAll('var(--layout-hairline)', '2px').replaceAll('var(--layout-sm)', '8px');
  document.head.append(style);
  const { container } = render(<Markdown>{source}</Markdown>);
  const second = container.querySelectorAll('.markdown-list:not(li *)')[1];
  expect(getComputedStyle(second).marginTop).toBe(space);
});

// User report: a heading stood as close to the group before it as a description to its points.
it.each(['##', '###'])('sets a group with a %s heading apart and keeps its lines close', (mark) => {
  const style = document.createElement('style');
  style.dataset.test = '';
  style.textContent = [...css.matchAll(/^[^\s@}/*][^{};]*\{[^{}]*\}/gm)].map(([rule]) => rule)
    .filter((rule) => /\.markdown-(list|heading)/.test(rule)).join('\n')
    .replaceAll('var(--layout-hairline)', '2px').replaceAll('var(--layout-xs)', '4px')
    .replaceAll('var(--layout-sm)', '8px').replaceAll('var(--layout-lg)', '16px');
  document.head.append(style);
  const { container } = render(<Markdown>{`${mark} 1. One\n\nText.\n\n- a\n\n${mark} 2. Two\n\nText.`}</Markdown>);
  const [, second] = container.querySelectorAll('.markdown-heading');
  const list = container.querySelector('.markdown-list')!;
  expect(getComputedStyle(second).marginTop).toBe('16px');
  expect(getComputedStyle(list).marginTop).toBe('2px');
  expect(getComputedStyle(list.previousElementSibling!).marginBottom).toBe('2px');
});
