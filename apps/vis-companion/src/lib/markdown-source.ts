import type { List, ListItem, Nodes, Parents, PhrasingContent, Root } from 'mdast';
import remarkMath from 'remark-math';
import remarkParse from 'remark-parse';
import { unified, type Processor } from 'unified';
import { visit } from 'unist-util-visit';
import { remarkMessageGfm } from './markdown-trees';
import { messageLinkParts, type MessageTextPart } from './message-links';

/**
 * MARKDOWN THAT A PERSON WRITES. A sent message renders like an answer, and the message box
 * shows the same look while somebody types. Both read the text with the grammar here. The text
 * itself never changes: the box, a draft, a copy and the model all keep `**now**` with its marks.
 */

/** What a stretch of words looks like. */
export type MarkdownMark =
  | 'strong' | 'em' | 'del' | 'code' | 'link'
  | 'heading1' | 'heading2' | 'heading3' | 'heading4' | 'heading5' | 'heading6';

/**
 * Why a stretch of the source does not show:
 * `inline` is a mark around words, such as `**`. `line` opens a line, such as `# ` or `- `.
 * `open` and `close` are the fences of code. `end` is the line break after a block, which
 * already ends its line.
 */
export type HiddenKind = 'inline' | 'line' | 'open' | 'close' | 'end';

/** A stretch of the source with one look. The runs of a text join to that text. */
export type MarkdownRun = { start: number; end: number; marks: readonly MarkdownMark[]; hidden?: HiddenKind };

/** Whole lines that have a frame or an indent of their own, with the line break after them. */
export type MarkdownBlock = { start: number; end: number } & (
  | { kind: 'item'; marker: string; /** Characters that the widest number of the list takes. */ column?: number; isDone?: boolean }
  | { kind: 'code'; language: string }
  | { kind: 'quote' | 'table' }
);

/** Words `[from, to)` between two marks, `[start, from)` and `[to, end)`. */
export type MarkdownWrap = { mark: MarkdownMark | 'fence'; start: number; from: number; to: number; end: number };

/** A text as its Markdown reads. */
export type MarkdownDoc = {
  text: string;
  runs: readonly MarkdownRun[];
  /** In reading order. A block stands after the one that holds it. */
  blocks: readonly MarkdownBlock[];
  wraps: readonly MarkdownWrap[];
};

/** A longer text is a paste, not a message that somebody writes. */
const LONGEST_SOURCE = 20_000;

/** No Markdown starts without one of these: most keystrokes need no parser. */
const HINT = /[*_`~#>|[]|^[ \t]*(?:[-+]|\d{1,9}[.)])[ \t]/m;

/**
 * A message is not a document: each new line is a new line, and nothing that somebody typed
 * may vanish. So dashes below a sentence make no heading, an indented line is no code, and
 * HTML, footnotes, link definitions, rules, escapes and entities stay as they were typed.
 */
export function remarkAuthored(this: Processor) {
  const data = this.data();
  (data.micromarkExtensions ??= []).push({
    disable: {
      null: [
        'setextUnderline', 'codeIndented', 'definition', 'htmlFlow', 'htmlText', 'thematicBreak',
        'characterEscape', 'characterReference', 'hardBreakEscape',
        'gfmFootnoteDefinition', 'gfmFootnoteCall', 'gfmPotentialFootnoteCall',
      ],
    },
  });
  // A list shows the numbers that its author typed.
  return (tree: Root, file: { value: unknown }) => {
    const source = String(file.value);
    visit(tree, 'listItem', (item) => {
      const value = /^\d+/.exec(source.slice(from(item), from(item) + 9))?.[0];
      if (value) item.data = { ...item.data, hProperties: { ...item.data?.hProperties, value } };
    });
  };
}

/** In a message `$HOME/$USER` is no formula. */
export const AUTHORED_MATH = { singleDollarTextMath: false };

const grammar = unified().use(remarkParse).use(remarkMath, AUTHORED_MATH).use([remarkMessageGfm]).use(remarkAuthored).freeze();

const ITEM_LINE = /^[ \t]*(?:[-+*]|\d{1,9}[.)])[ \t]/;
const FENCE_LINE = /^[ \t]*(`{3,}|~{3,})/;

/**
 * The text with an empty line wherever a list or a quote meets other lines. Markdown would pull
 * the line below a list into its last item. `inserted` holds the offsets of the new line breaks.
 */
function separated(text: string, onPlain = (line: string) => line): { source: string; inserted: number[] } {
  const inserted: number[] = [];
  let source = '';
  let fence = '';
  let isList = false;
  let last = '';
  for (const [index, line] of text.split('\n').entries()) {
    if (index) source += '\n';
    if (fence) {
      const close = FENCE_LINE.exec(line)?.[1];
      if (close?.startsWith(fence) && !line.trim().slice(close.length)) fence = '';
      source += line;
      last = '';
      continue;
    }
    const open = FENCE_LINE.exec(line)?.[1];
    if (open && !line.trim().slice(open.length).includes('`')) {
      fence = open;
      isList &&= /^[ \t]/.test(line);
      source += line;
      last = '';
      continue;
    }
    const isItem = ITEM_LINE.test(line) || (isList && /^[ \t]/.test(line));
    const kind = !line.trim() ? '' : /^ {0,3}>/.test(line) ? 'quote' : isItem ? 'item' : 'plain';
    if (kind) isList = isItem;
    if (kind && last && kind !== last) {
      inserted.push(source.length);
      source += '\n';
    }
    source += kind === 'plain' ? onPlain(line) : line;
    last = kind;
  }
  return { source, inserted };
}

/** Which of `lines` are code between two fences, or a fence. */
export function fenceMarks(lines: readonly string[]): boolean[] {
  let fence = '';
  return lines.map((line) => {
    const mark = /^ {0,3}(`{3,}|~{3,})/.exec(line)?.[1];
    if (!fence) {
      fence = mark ?? '';
      return !!mark;
    }
    if (mark?.startsWith(fence) && !line.trim().slice(mark.length)) fence = '';
    return true;
  });
}

/** `text` as the renderer of answers reads it. The indent of a plain line shows as typed. */
export function authoredMarkdown(text: string): string {
  return separated(text, (line) =>
    line.replace(/^[ \t]+/, (indent) => indent.replace(/\t/g, '    ').replace(/ /g, '\u00a0'))).source;
}

const from = (node: Nodes) => node.position?.start.offset ?? 0;
const to = (node: Nodes) => node.position?.end.offset ?? 0;

/** Reads the marks, the hidden parts and the blocks of one text. */
class Reader {
  readonly marks: { start: number; end: number; mark: MarkdownMark }[] = [];
  readonly hidden: { start: number; end: number; kind: HiddenKind }[] = [];
  readonly blocks: MarkdownBlock[] = [];
  readonly wraps: MarkdownWrap[] = [];
  private readonly text: string;
  private readonly inserted: readonly number[];

  constructor(text: string, inserted: readonly number[]) {
    this.text = text;
    this.inserted = inserted;
  }

  read(node: Nodes) {
    switch (node.type) {
      case 'strong': this.wrap(node, 'strong'); break;
      case 'emphasis': this.wrap(node, 'em'); break;
      case 'delete': this.wrap(node, 'del'); break;
      // A bare address is a link of its own (see `message-links.ts`).
      case 'link': if (this.text[this.from(node)] === '[') this.wrap(node, 'link'); break;
      case 'inlineCode': this.inlineCode(this.from(node), this.to(node)); break;
      case 'heading': this.heading(this.from(node), node.depth); break;
      case 'blockquote': this.quote(this.from(node), this.lineEnd(this.to(node))); break;
      case 'code': this.code(this.from(node), this.to(node), node.lang ?? ''); break;
      case 'table': this.block({ kind: 'table', start: this.lineStart(this.from(node)), end: this.lineEnd(this.to(node)) }); return;
      case 'list': for (const item of node.children) this.item(item, node); break;
      default:
    }
    if ('children' in node) for (const child of node.children) this.read(child);
  }

  private at(offset: number): number {
    let before = 0;
    while (before < this.inserted.length && this.inserted[before] < offset) before++;
    return offset - before;
  }

  private from(node: Nodes) {
    return this.at(from(node));
  }

  private to(node: Nodes) {
    return this.at(to(node));
  }

  private lineStart(offset: number) {
    return this.text.lastIndexOf('\n', offset - 1) + 1;
  }

  private lineEnd(offset: number) {
    const end = this.text.indexOf('\n', offset);
    return end < 0 ? this.text.length : end;
  }

  /** The start of the line, when only its indent stands before `offset`. */
  private blockStart(offset: number) {
    const start = this.lineStart(offset);
    return this.text.slice(start, offset).trim() ? offset : start;
  }

  private hide(start: number, end: number, kind: HiddenKind) {
    if (end > start) this.hidden.push({ start, end, kind });
  }

  /** Adds a block that ends at a line end. The line break there belongs to it. */
  private block(block: MarkdownBlock) {
    const hasBreak = this.text[block.end] === '\n';
    if (hasBreak && !this.hidden.some(({ start, kind }) => kind === 'end' && start === block.end)) {
      this.hide(block.end, block.end + 1, 'end');
    }
    this.blocks.push({ ...block, end: block.end + (hasBreak ? 1 : 0) });
  }

  private wrap(node: Parents, mark: MarkdownMark) {
    const first = node.children[0];
    const last = node.children.at(-1);
    if (first && last) this.words(this.from(node), this.from(first), this.to(last), this.to(node), mark);
  }

  private words(start: number, from: number, to: number, end: number, mark: MarkdownMark) {
    this.hide(start, from, 'inline');
    this.marks.push({ start: from, end: to, mark });
    this.hide(to, end, 'inline');
    this.wraps.push({ mark, start, from, to, end });
  }

  private inlineCode(start: number, end: number) {
    const ticks = /^`+/.exec(this.text.slice(start, end))?.[0].length ?? 0;
    this.words(start, start + ticks, end - ticks, end, 'code');
  }

  private heading(start: number, depth: 1 | 2 | 3 | 4 | 5 | 6) {
    const end = this.lineEnd(start);
    // `#` alone can still become `#42`.
    const mark = /^#{1,6}[ \t]+/.exec(this.text.slice(start, end))?.[0].length;
    if (!mark) return;
    this.hide(start, start + mark, 'line');
    this.marks.push({ start: start + mark, end, mark: `heading${depth}` });
  }

  private quote(start: number, end: number) {
    for (let line = start; line <= end; line = this.lineEnd(line) + 1) {
      const pattern = line === start ? /^>[ \t]?/ : /^[ \t]*(?:>[ \t]?)+/;
      this.hide(line, line + (pattern.exec(this.text.slice(line, this.lineEnd(line)))?.[0].length ?? 0), 'line');
    }
    this.block({ kind: 'quote', start: this.blockStart(start), end });
  }

  private item(item: ListItem, list: List) {
    const start = this.from(item);
    const marker = /^(?:[-+*]|\d{1,9}[.)])[ \t]+/.exec(this.text.slice(start, this.lineEnd(start)))?.[0];
    // `-` alone can still become `-5`.
    if (!marker) return;
    const words = start + marker.length;
    const blockStart = this.blockStart(start);
    this.hide(blockStart, words, 'line');
    const box = item.checked == null ? 0 : (/^\[[ xX]\][ \t]+/.exec(this.text.slice(words, this.lineEnd(words)))?.[0].length ?? 0);
    this.hide(words, words + box, 'line');
    // The lines below the first one keep the indent of the item in the source only.
    const indent = words - this.lineStart(start);
    for (const child of item.children) {
      if (child.type === 'list') continue;
      const end = this.lineEnd(this.to(child));
      for (let line = this.lineStart(this.from(child)); line <= end; line = this.lineEnd(line) + 1) {
        if (line <= start) continue;
        const space = /^[ \t]*/.exec(this.text.slice(line, Math.min(line + indent, this.lineEnd(line))))![0].length;
        this.hide(line, line + space, 'line');
      }
    }
    const number = /^\d+/.exec(marker)?.[0];
    const widest = Math.max(...list.children.map((other) => /^\d*/.exec(this.text.slice(this.from(other), this.from(other) + 9))![0].length));
    this.block({
      kind: 'item',
      start: blockStart,
      end: this.lineEnd(Math.max(words, this.to(item))),
      marker: number ? `${number}.` : '\u2022',
      column: number ? widest + 2 : undefined,
      isDone: box ? !!item.checked : undefined,
    });
  }

  private code(start: number, end: number, language: string) {
    const fence = FENCE_LINE.exec(this.text.slice(start, end))?.[1];
    const words = this.lineEnd(start) + 1;
    // The code starts on the line below its fence. Until then the fence is what one types.
    if (!fence || words > this.text.length) return;
    const last = this.lineStart(end);
    const closing = last >= words ? /^[ \t>]*(`{3,}|~{3,})[ \t]*$/.exec(this.text.slice(last, this.lineEnd(end)))?.[1] : undefined;
    const isClosed = !!closing?.startsWith(fence);
    if (!isClosed && !this.text.slice(end).trim()) end = this.text.length;
    const stop = isClosed ? Math.max(words, last - 1) : end;
    const blockStart = this.blockStart(start);
    end = isClosed ? this.lineEnd(end) : end;
    this.hide(blockStart, words, 'open');
    this.hide(stop, end, 'close');
    this.wraps.push({ mark: 'fence', start: blockStart, from: words, to: stop, end });
    this.block({ kind: 'code', start: blockStart, end, language });
  }
}

/** The Markdown of `text`. A match of `chips` is one thing in the box, so its characters are no marks. */
export function readMarkdown(text: string, chips: RegExp | null = null): MarkdownDoc {
  const plain = { text, runs: text ? [{ start: 0, end: text.length, marks: [] }] : [], blocks: [], wraps: [] };
  if (text.length > LONGEST_SOURCE || !HINT.test(text)) return plain;
  const { source, inserted } = separated(chips ? text.replace(chips, (chip) => chip.replace(/[^\n]/g, '\ue000')) : text);
  const reader = new Reader(text, inserted);
  reader.read(grammar.parse(source));
  const { marks, hidden, blocks, wraps } = reader;
  if (!marks.length && !hidden.length && !blocks.length) return plain;
  blocks.sort((a, b) => a.start - b.start || b.end - a.end);
  // A part that lies in another hidden part, such as the indent of a fence, does not count.
  hidden.sort((a, b) => a.start - b.start || b.end - a.end);
  const edges = [...new Set([0, text.length, ...[marks, hidden, blocks].flatMap((spans) => spans.flatMap(({ start, end }) => [start, end]))])]
    .sort((a, b) => a - b);
  const runs: (MarkdownRun & { part?: (typeof hidden)[number] })[] = [];
  let skip = 0;
  for (let index = 1; index < edges.length; index++) {
    const [start, end] = [edges[index - 1], edges[index]];
    while (skip < hidden.length && hidden[skip].end <= start) skip++;
    let part: (typeof hidden)[number] | undefined;
    for (let at = skip; at < hidden.length && hidden[at].start <= start; at++) {
      if (hidden[at].end >= end && (!part || hidden[at].end - hidden[at].start > part.end - part.start)) part = hidden[at];
    }
    const last = runs.at(-1);
    if (part && last?.part === part) last.end = end;
    else if (part) runs.push({ start, end, marks: [], hidden: part.kind, part });
    else runs.push({ start, end, marks: marks.filter((mark) => mark.start <= start && mark.end >= end).map(({ mark }) => mark) });
  }
  return { text, runs: runs.map(({ part: _, ...run }) => run), blocks, wraps };
}

/** The part of `runs` inside `[start, end)`. */
export function runsWithin(runs: readonly MarkdownRun[], start: number, end: number): MarkdownRun[] {
  const found: MarkdownRun[] = [];
  for (const run of runs) {
    if (run.end <= start) continue;
    if (run.start >= end) break;
    found.push({ ...run, start: Math.max(start, run.start), end: Math.min(end, run.end) });
  }
  return found;
}

/** A chip in the text that a renderer reads: its number between two characters that nobody types. */
const CHIP = /\ue000(\d+)\ue001/g;
/** A fence with one chip and nothing else. */
const FENCED_CHIP = /(^|\n)[ \t]*(`{3,}|~{3,})[^\n]*\n(\ue000\d+\ue001)\n[ \t]*\2[ \t]*(?=\n|$)/g;

/**
 * One text of the words and the chips of a message, so that a list or bold words can hold a
 * chip. Code shows no chips: a chip inside it is its own words again. A fence around only a
 * chip goes away, because a chip already keeps its text apart.
 */
export function joinChips(parts: readonly (string | { words: string })[]): string {
  let count = 0;
  const words = parts.map((part) => (typeof part === 'string' ? '' : part.words)).filter((_, index) => typeof parts[index] !== 'string');
  const text = parts.map((part) => (typeof part === 'string' ? part : `\ue000${count++}\ue001`)).join('').replace(FENCED_CHIP, '$1$3');
  if (!count || !/[`~]/.test(text)) return text;
  const { runs, blocks } = readMarkdown(text);
  const isCode = (at: number) => runs.some(({ start, end, marks }) => start <= at && at < end && marks.includes('code')) ||
    blocks.some(({ kind, start, end }) => kind === 'code' && start <= at && at < end);
  return text.replace(CHIP, (chip, index: string, at: number) => (isCode(at) ? words[Number(index)] : chip));
}

/** Gives each chip of `joinChips` its element, `<vis-chip index>`. */
export function remarkChips() {
  return (tree: Root) => {
    visit(tree, 'text', (node, index, parent) => {
      if (!parent || index === undefined || !node.value.includes('\ue000')) return undefined;
      const parts = node.value.split(CHIP).map((value, at): PhrasingContent => (at % 2
        ? { type: 'text', value: '', data: { hName: 'vis-chip', hProperties: { index: Number(value) } } }
        : { type: 'text', value })).filter((part) => part.type === 'text' && (part.value || part.data));
      parent.children.splice(index, 1, ...parts);
      return index + parts.length;
    });
  };
}

/** The words of `text` without their marks, for a place that shows one line in one look. */
export function plainMarkdown(text: string): string {
  const { runs, blocks } = readMarkdown(text);
  const items = new Map(blocks.flatMap((block) => (block.kind === 'item' ? [[block.start, block.marker] as const] : [])));
  return runs.map(({ start, end, hidden }) => {
    const marker = hidden === 'line' ? items.get(start) : undefined;
    if (marker) return `${marker} `;
    return !hidden || hidden === 'end' ? text.slice(start, end) : '';
  }).join('');
}

/** The text and its bare links. Code and hidden marks keep an address as text. */
export function sourceLinks({ text, runs, blocks }: MarkdownDoc): MessageTextPart[] {
  const parts: MessageTextPart[] = [];
  const isCode = (at: number) => blocks.some(({ kind, start, end }) => kind === 'code' && start <= at && at < end);
  let from = 0;
  const write = (to: number) => {
    if (to > from) parts.push(...messageLinkParts(text.slice(from, to)));
    from = to;
  };
  for (const { start, end, marks, hidden } of runs) {
    if (!hidden && !marks.includes('code') && !isCode(start)) continue;
    write(start);
    parts.push(text.slice(start, end));
    from = end;
  }
  write(text.length);
  return parts;
}

/**
 * Whether a line keeps its own spacing. Indents and columns of spaces mean something where they
 * stand, so such a line is never justified. A sentence may end with two spaces.
 */
export function isLiteralLine(line: string): boolean {
  return /^[ \u00a0]|[ \t\u00a0]{2}|\t|\r/.test(line.trimEnd().replace(/([.!?…]["')\]]?) {2,}/gu, '$1 '));
}
