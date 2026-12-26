import { expect, it } from 'vitest';
import { caretAt, deleteLetter, editMarkdown, type MarkdownEdit } from './markdown-edit';
import { readMarkdown } from './markdown-source';

/** `|` is the caret, or two of them the selection. */
const at = (marked: string) => {
  const start = marked.indexOf('|');
  const text = marked.replaceAll('|', '');
  return { doc: readMarkdown(text), start, end: Math.max(start, marked.lastIndexOf('|') - 1) };
};
const show = ({ text, caret }: MarkdownEdit) => `${text.slice(0, caret)}|${text.slice(caret)}`;
const edit = (marked: string, words = '') => {
  const { doc, start, end } = at(marked);
  return show(editMarkdown(doc, start, end, words));
};
const remove = (marked: string, isBackward = true) => {
  const { doc, start } = at(marked);
  return show(deleteLetter(doc, start, isBackward));
};

it.each([
  ['a **bold**|', 'a **bol|**'],
  ['a **b**|', 'a |'],
  ['a ***b***| c', 'a | c'],
  ['a **|bold**', 'a|**bold**'],
  ['a _|b_', 'a|*b*'],
  ['**a b**|', '**a** |'],
  ['# |Tytuł', '|Tytuł'],
  ['x\n- |', 'x\n|'],
  ['- [ ] |a', '- |a'],
  ['- a\n|b', '- a|b'],
  ['a\n> b\n> |c', 'a\n> b\n|c'],
  ['```\nab\n```|', '```\nab|\n```'],
  ['```\nab\n```\n|', '```\nab|\n```'],
  ['```\nab\n```\n|c', '```\nab|\n```\nc'],
  ['x\n```ts\n|\n```', 'x\n|'],
  ['```ts\n|ab\n```\nc', '|ab\nc'],
  ['a👩‍👩‍👧|', 'a|'],
  ['**a** |**b**', '**a|b**'],
])('Backspace turns %j into %j', (before, after) => expect(remove(before)).toBe(after));

it.each([
  ['a| **bold**', 'a|**bold**'],
  ['a |**b** c', 'a | c'],
  ['a **b|** c', 'a **b|**c'],
  ['a|\n- b', 'a|b'],
  ['- a|\n- b', '- a|b'],
  ['a|\n```\nb\n```\nc', 'a|b\nc'],
  ['```\na|\n```\nb', '```\na|\n```\nb'],
])('Delete turns %j into %j', (before, after) => expect(remove(before, false)).toBe(after));

it.each([
  ['Raz **|dwa|** trzy', 'X', 'Raz **X|** trzy'],
  ['Raz |**dwa**| trzy', 'X', 'Raz X| trzy'],
  ['Raz **|dwa|** trzy', '', 'Raz | trzy'],
  ['a |b **c|d** e', '', 'a |**d** e'],
  ['|# T\nabc|', '', '|'],
  ['# T|a\n- b|c', '', '# T|c'],
  ['|a\n|- b', '', '|- b'],
  ['a\n```\nb|c\n```\nde|f', '', 'a\n```\nb|\n```\nf'],
  ['**bold|**', ' ', '**bold** |'],
  ['**bold**|', '!', '**bold**!|'],
  ['_a_|', 'b', '*a*b|'],
  ['# |T', '\n', '\n|# T'],
  ['# |', '\n', '# \n|'],
  ['```\na\n```|', 'x', '```\na\n```\nx|'],
  ['```\na\n```|', '\n', '```\na\n```\n|'],
])('%j with %j becomes %j', (before, words, after) => expect(edit(before, words)).toBe(after));

it('puts the caret after the mark that opens a line, and beside a mark around words', () => {
  const doc = readMarkdown('- [ ] a **b**\n```\nc\n```');
  expect([0, 1, 6, 8, 9, 10, 14].map((offset) => caretAt(doc, offset))).toEqual([6, 6, 6, 8, 10, 10, 18]);
});

/** Every edit removes what one sees and leaves no loose mark. */
it('never shows a mark that did not show before', () => {
  const parts = ['raz ', '**dwa** ', '_a b_ ', '`x` ', '**a _b_ c** ', '\n', '\n- p ', '\n# T ', '\n> q ', '\n```\nk l\n```\n', 'z. ', '~~s~~ '];
  let seed = 7;
  const next = (below: number) => (seed = (seed * 48271) % 2147483647) % below;
  const visible = (text: string) => readMarkdown(text).runs.filter((run) => !run.hidden).map(({ start, end }) => text.slice(start, end)).join('');
  for (let round = 0; round < 300; round++) {
    const text = Array.from({ length: 1 + next(6) }, () => parts[next(parts.length)]).join('');
    const doc = readMarkdown(text);
    const start = caretAt(doc, next(text.length + 1));
    const end = Math.max(start, caretAt(doc, next(text.length + 1)));
    const edits = [editMarkdown(doc, start, end), deleteLetter(doc, start, true), deleteLetter(doc, start, false), editMarkdown(doc, start, start, ' '), editMarkdown(doc, start, start, 'ż')];
    for (const [kind, { text: after, caret }] of edits.entries()) {
      const what = `${kind}: ${JSON.stringify(text)} [${start}, ${end}) → ${JSON.stringify(after)}`;
      expect(caret >= 0 && caret <= after.length, what).toBe(true);
      expect(visible(after).match(/[*_`~#>]/g) ?? [], what).toEqual([]);
    }
  }
});
