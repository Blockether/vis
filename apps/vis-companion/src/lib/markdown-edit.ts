import type { MarkdownDoc, MarkdownRun, MarkdownWrap } from './markdown-source';

/**
 * EDITS OF A TEXT WHOSE MARKS DO NOT SHOW. The box draws `**now**` as bold words, so an edit
 * means the words that one sees. A mark stays with its words and goes with the last of them:
 * no edit may leave half a pair behind, which would show up as loose stars.
 */

/** A text after an edit, with the caret in it. */
export type MarkdownEdit = { text: string; caret: number };

type Token = { text: string; wrap?: MarkdownWrap; isOpen?: boolean; isCaret?: boolean };

const hiddenOf = ({ runs }: MarkdownDoc) => runs.filter((run) => run.hidden);

/** Whether `[start, end]` holds or touches something that does not show. */
export function touchesHidden(doc: MarkdownDoc, start: number, end: number): boolean {
  return doc.runs.some((run) => run.hidden && run.start <= end && run.end >= start);
}

/** Where a caret at `offset` stands: after the mark that opens its line, and never inside a mark. */
export function caretAt(doc: MarkdownDoc, offset: number): number {
  for (const { start, end, hidden } of doc.runs) {
    if (!hidden || end <= offset) continue;
    if (start > offset) break;
    if (start < offset || hidden === 'line' || hidden === 'open') offset = end;
  }
  return offset;
}

/** `offset` past the inline marks beside it, in the direction of a deletion. */
export function pastInline(doc: MarkdownDoc, offset: number, isBackward: boolean): number {
  const marks = doc.runs.filter((run) => run.hidden === 'inline');
  for (;;) {
    const mark = marks.find((run) => (isBackward ? run.end : run.start) === offset);
    if (!mark) return offset;
    offset = isBackward ? mark.start : mark.end;
  }
}

/** Puts `words` in place of the visible text of `[start, end)`. */
export function editMarkdown(doc: MarkdownDoc, start: number, end: number, words = ''): MarkdownEdit {
  const { text, runs, wraps } = doc;
  const isInsert = start === end;
  if (isInsert && words.startsWith('\n')) {
    // A line break before the first word of an item opens a line above that item.
    for (let mark: MarkdownRun | undefined; text[end] !== undefined && text[end] !== '\n'; start = mark.start) {
      mark = runs.find((run) => run.hidden === 'line' && run.end === start);
      if (!mark) break;
    }
    end = start;
  }
  // The line of a closing fence does not show, so words behind it go to the line below.
  if (isInsert && words && !words.startsWith('\n') && wraps.some((wrap) => wrap.mark === 'fence' && wrap.to < wrap.end && wrap.end === start)) {
    words = `\n${words}`;
  }
  if (!runs.some((run) => run.hidden)) {
    return { text: text.slice(0, start) + words + text.slice(end), caret: start + words.length };
  }

  const gone = new Uint8Array(text.length);
  const drop = (from: number, to: number) => gone.fill(1, Math.max(0, from), Math.max(0, to));
  const isGone = (from: number, to: number) => {
    for (let at = from; at < to; at++) if (!gone[at]) return false;
    return true;
  };
  const lineStart = (at: number) => text.lastIndexOf('\n', at - 1) + 1;
  const lineEnd = (at: number) => (text.indexOf('\n', at) < 0 ? text.length : text.indexOf('\n', at));
  for (const run of runs) {
    if (!run.hidden || run.hidden === 'end') drop(Math.max(start, run.start), Math.min(end, run.end));
  }
  const firstLine = lineStart(start);
  // Nothing stays on the first line, so the last line keeps its own look.
  const isLineGone = start === firstLine && !words;
  // Words that join the line above them take its look.
  for (let mark; start < end && !isLineGone && text[lineStart(end) - 1] === '\n' && lineStart(end) > start; end = mark.end) {
    mark = runs.find((run) => run.hidden === 'line' && run.start === end);
    if (!mark) break;
  }
  for (const run of runs) {
    if (run.hidden !== 'line' || run.start < start || run.end > end) continue;
    const isFirst = lineStart(run.start) === firstLine;
    const hasWords = lineEnd(run.end) > end;
    if (hasWords ? !isFirst && !isLineGone : true) drop(run.start, run.end);
  }
  for (const { mark, ...wrap } of wraps) {
    if (mark !== 'fence' || start >= wrap.end + 1 || end < wrap.start) continue;
    const isAll = start <= wrap.start && end >= wrap.to && isGone(wrap.from, wrap.to);
    const isJoined = wrap.start > 0 && start < wrap.start && !!gone[wrap.start - 1] && !isLineGone;
    if (isAll || isJoined) {
      drop(wrap.start, wrap.from);
      drop(wrap.to, wrap.end);
    } else if (wrap.end < text.length) {
      gone[wrap.end] = 0;
    }
  }
  /** Whether no word is left between the marks. */
  const isEmpty = ({ mark, from, to }: MarkdownWrap) => {
    if (words.trim() && start >= from && start <= to) return false;
    return runs.every((run) => run.hidden || run.end <= from || run.start >= to ||
      Array.from({ length: Math.min(run.end, to) - Math.max(run.start, from) }, (_, index) => Math.max(run.start, from) + index)
        .every((at) => gone[at] || (mark !== 'code' && /\s/.test(text[at]))));
  };
  const inline = wraps.filter((wrap) => wrap.mark !== 'fence' && !isEmpty(wrap));
  const opens = new Map(inline.map((wrap) => [wrap.start, wrap]));
  const closes = new Map(inline.map((wrap) => [wrap.to, wrap]));

  const tokens: Token[] = [];
  let isPlaced = false;
  const place = () => {
    isPlaced = true;
    for (const letter of words) tokens.push({ text: letter });
    tokens.push({ text: '', isCaret: true });
  };
  for (const run of runs) {
    if (!isPlaced && start <= run.start) place();
    if (run.hidden === 'inline') {
      const wrap = opens.get(run.start) ?? closes.get(run.start);
      if (wrap) tokens.push({ text: text.slice(run.start, run.end), wrap, isOpen: run.start === wrap.start });
      continue;
    }
    if (run.hidden && run.hidden !== 'end') {
      if (!gone[run.start]) tokens.push({ text: text.slice(run.start, run.end) });
      continue;
    }
    for (let at = run.start; at < run.end; at++) {
      if (!isPlaced && at === start) place();
      if (!gone[at]) tokens.push({ text: text[at] });
    }
  }
  if (!isPlaced) place();
  tidy(tokens);
  let caret = 0;
  let out = '';
  for (const token of tokens) {
    if (token.isCaret) caret = out.length;
    out += token.text;
  }
  return { text: out, caret };
}

/** Marks hold only beside a word: a space at the edge moves out, and two equal pairs in a row are one. */
function tidy(tokens: Token[]) {
  const move = (from: number, to: number) => tokens.splice(to, 0, ...tokens.splice(from, 1));
  const isSpace = (token: Token | undefined) => !!token && !token.wrap && /^\s+$/.test(token.text);
  for (let index = 0; index < tokens.length; index++) {
    const token = tokens[index];
    if (!token.wrap || token.isOpen || token.wrap.mark === 'code') continue;
    let to = index;
    for (let at = index - 1; at >= 0 && (isSpace(tokens[at]) || tokens[at].isCaret); at--) if (isSpace(tokens[at])) to = at;
    if (to < index) move(index, to);
  }
  for (let index = tokens.length - 1; index >= 0; index--) {
    const token = tokens[index];
    if (!token.wrap || !token.isOpen || token.wrap.mark === 'code') continue;
    let to = index;
    for (let at = index + 1; at < tokens.length && (isSpace(tokens[at]) || tokens[at].isCaret); at++) if (isSpace(tokens[at])) to = at;
    if (to > index) move(index, to);
  }
  for (let index = 0; index < tokens.length; index++) {
    const token = tokens[index];
    if (!token.wrap || token.isOpen) continue;
    let next = index + 1;
    while (tokens[next]?.isCaret) next++;
    const other = tokens[next];
    if (!other?.wrap || !other.isOpen || other.wrap.mark !== token.wrap.mark || other.wrap === token.wrap) continue;
    if (token.wrap.mark === 'link') continue;
    tokens.splice(next, 1);
    tokens.splice(index, 1);
    index--;
  }
  // `_a_` beside a letter is text, and `*a*` is not.
  const words = tokens.filter((token) => !token.isCaret);
  for (const [index, token] of words.entries()) {
    if (!token.wrap || !token.text.startsWith('_')) continue;
    const beside = words[index + (token.isOpen ? -1 : 1)];
    if (!beside || beside.wrap || !/[\p{L}\p{N}_]/u.test(beside.text)) continue;
    for (const mark of words) if (mark.wrap === token.wrap) mark.text = mark.text.replaceAll('_', '*');
  }
}

/** Deletes the letter before or after a caret, as one sees it. */
export function deleteLetter(doc: MarkdownDoc, at: number, isBackward: boolean): MarkdownEdit {
  const { text, wraps } = doc;
  const stay = { text, caret: at };
  const from = pastInline(doc, at, isBackward);
  const mark = hiddenOf(doc).find((run) => (isBackward ? run.end : run.start) === from);
  const fence = (edge: 'start' | 'from' | 'to' | 'end', offset: number) =>
    wraps.find((wrap) => wrap.mark === 'fence' && wrap[edge] === offset);
  const cut = (start: number, end: number, caret = start) => ({ text: text.slice(0, start) + text.slice(end), caret });
  if (!isBackward) {
    if (mark ? mark.hidden !== 'end' : from >= text.length) return stay;
    const edit = editMarkdown(doc, from, from + letterAfter(text, from));
    // The caret stays on its side of the marks.
    return edit.text.startsWith(text.slice(0, at)) ? { ...edit, caret: at } : edit;
  }
  switch (mark?.hidden) {
    // The look goes first, then the line.
    case 'line': return cut(mark.start, mark.end);
    case 'open': {
      const code = fence('from', from);
      return code ? { text: text.slice(0, code.start) + text.slice(code.from, code.to) + text.slice(code.end), caret: code.start } : stay;
    }
    case 'close': return { text, caret: mark.start };
    case 'end': {
      const code = fence('end', mark.start);
      if (!code || code.to === code.end) return editMarkdown(doc, mark.start, mark.end);
      // Below code the caret goes back into it, and an empty line goes away.
      const isEmpty = text[at] === undefined || text[at] === '\n';
      return isEmpty ? cut(mark.start, mark.end, code.to) : { text, caret: code.to };
    }
    default: return from > 0 ? editMarkdown(doc, from - letterBefore(text, from), from) : stay;
  }
}

const letters = typeof Intl.Segmenter === 'function' ? new Intl.Segmenter(undefined, { granularity: 'grapheme' }) : null;

function letterBefore(text: string, at: number): number {
  if (text[at - 1] === '\n' || !letters) return 1;
  const line = text.slice(Math.max(text.lastIndexOf('\n', at - 1) + 1, at - 64), at);
  return [...letters.segment(line)].at(-1)?.segment.length ?? 1;
}

function letterAfter(text: string, at: number): number {
  if (text[at] === '\n' || !letters) return 1;
  return letters.segment(text.slice(at, at + 64))[Symbol.iterator]().next().value?.segment.length ?? 1;
}
