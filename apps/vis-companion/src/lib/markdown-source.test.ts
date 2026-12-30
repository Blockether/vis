import { expect, it } from 'vitest';
import { authoredMarkdown, isLiteralLine, plainMarkdown, readMarkdown, sourceLinks } from './markdown-source';

/** The words that show, each with its marks. */
const shown = (text: string, chips?: RegExp) =>
  readMarkdown(text, chips).runs.filter((run) => !run.hidden).map(({ start, end, marks }) => [text.slice(start, end), ...marks]);

it.each([
  ['Raz **dwa** trzy', [['Raz '], ['dwa', 'strong'], [' trzy']]],
  ['_a_ `b` ~~c~~ [d](https://e.example)', [['a', 'em'], [' '], ['b', 'code'], [' '], ['c', 'del'], [' '], ['d', 'link']]],
  ['## Plan **na** dziś', [['Plan ', 'heading2'], ['na', 'heading2', 'strong'], [' dziś', 'heading2']]],
  ['***x***', [['x', 'em', 'strong']]],
])('hides the marks of %j', (text, runs) => expect(shown(text)).toEqual(runs));

it.each([
  'Zrób:\n-', '#', '#42 naprawione', '-5 stopni', '**niedokończone', 'cd ~/a i ~/b', '$HOME/$USER i $PATH',
  'snake_case_name', '[ERROR]: failed', '<div>\n&amp; C:\\_x', 'Zdanie\n---', '    wcięcie', '```ts',
])('keeps %j as typed', (text) => expect(shown(text).map(([words]) => words).join('')).toBe(text));

it('gives each line its own block', () => {
  const text = 'Lista:\n- a\n- [x] b\n  dalej\nkoniec\n> cytat\nodpowiedź\n10. dziesięć\n```ts\nconst a = 1;\n```\npo';
  const { blocks } = readMarkdown(text);
  expect(blocks.map(({ start, end, ...block }) => [text.slice(start, end), block])).toEqual([
    ['- a\n', { kind: 'item', marker: '•' }],
    ['- [x] b\n  dalej\n', { kind: 'item', marker: '•', isDone: true }],
    ['> cytat\n', { kind: 'quote' }],
    ['10. dziesięć\n', { kind: 'item', marker: '10.', column: 4 }],
    ['```ts\nconst a = 1;\n```\n', { kind: 'code', language: 'ts' }],
  ]);
  expect(plainMarkdown(text)).toBe('Lista:\n• a\n• b\ndalej\nkoniec\ncytat\nodpowiedź\n10. dziesięć\nconst a = 1;\npo');
});

it('nests the blocks of a list', () => {
  const text = '- a\n  - b\n    ```\n    x\n    ```\n- c';
  expect(readMarkdown(text).blocks.map(({ kind, start, end }) => [kind, text.slice(start, end)])).toEqual([
    ['item', '- a\n  - b\n    ```\n    x\n    ```\n'],
    ['item', '  - b\n    ```\n    x\n    ```\n'],
    ['code', '    ```\n    x\n    ```\n'],
    ['item', '- c'],
  ]);
  expect(plainMarkdown(text)).toBe('• a\n• b\nx\n• c');
});

it('reads a chip as one thing without marks', () => {
  expect(shown('**[Pasted:aaaaaaaaaaaa: a_b_ *c*]** x', /\[Pasted[^\]]*\]/g)).toEqual([['[Pasted:aaaaaaaaaaaa: a_b_ *c*]', 'strong'], [' x']]);
});

it('keeps an address in code or behind a label as text', () => {
  const links = (text: string) => sourceLinks(readMarkdown(text)).filter((part) => typeof part !== 'string');
  expect(links('**https://a.example** `https://b.example` [c](https://c.example)\n```\nhttps://d.example\n```'))
    .toEqual([{ url: 'https://a.example' }]);
});

it('separates lists and quotes from the lines around them for the renderer', () => {
  expect(authoredMarkdown('Lista\n2. a\n   b\nkoniec\n> c\nd\n  e')).toBe('Lista\n\n2. a\n   b\n\nkoniec\n\n> c\n\nd\n\u00a0\u00a0e');
  expect(authoredMarkdown('```\n- a\nb\n```\nc')).toBe('```\n- a\nb\n```\nc');
});

it.each([['a  b', true], ['  a', true], ['a\tb', true], ['Koniec.  Nowe', false], ['a ', false]])('line %j has its own spacing: %s', (line, is) =>
  expect(isLiteralLine(line)).toBe(is));
