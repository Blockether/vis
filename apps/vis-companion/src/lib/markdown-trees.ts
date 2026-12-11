import type { Options } from 'react-markdown';
import remarkGfm from 'remark-gfm';
import { approxBytes, registerMemorySource } from './perf';

/**
 * A SESSION OPENED AGAIN DOES NOT RENDER ITS MARKDOWN AGAIN. Every switch remounts
 * the session screen, and far transcript chunks mount again while the reader scrolls.
 * Parsing a text and turning it into HTML elements was most of that mount. This cache
 * keeps the finished tree of each text, keyed by the renderer and the text, so a later
 * render of the same text only builds its React elements (see `markdown-render.ts`).
 * A kept tree is shared: no caller may change it.
 *
 * A STREAMED TEXT PARSES ONLY ITS OPEN BLOCKS. Each flush of a stream gives the
 * message a longer text. A parse of the whole text made each flush cost more than
 * the flush before it. In markdown only the last top-level block of a text can
 * still change. The renderer therefore notes where each top-level block starts, and
 * `advanceSplit` cuts a growing text after its closed blocks.
 */

/** Characters of source text the kept trees may cover. A tree takes 8 to 25 bytes per character. */
export const MARKDOWN_TREE_BUDGET = 1_000_000;

/** What one kept tree costs beyond its text, in characters: the map slot and the root. */
const ENTRY_COST = 256;

/** Texts that can grow at the same time: an answer, its reasoning and a tool result. */
const STREAMS = 4;

const trees = new Map<string, { text: string; tree: unknown }>();
let held = 0;
let recent: string[] = [];

function cost(text: string): number {
  return text.length + ENTRY_COST;
}

/** Keep `tree` as the newest entry and drop the least recently used past the budget. */
function keep(key: string, text: string, tree: unknown): void {
  if (cost(text) > MARKDOWN_TREE_BUDGET) return;
  trees.set(key, { text, tree });
  held += cost(text);
  for (const [oldest, entry] of trees) {
    if (held <= MARKDOWN_TREE_BUDGET) break;
    trees.delete(oldest);
    held -= cost(entry.text);
  }
}

/**
 * The tree that `build` makes of `text`: the kept tree under `key`, or a new one.
 *
 * A streamed text grows by appending, so each state of a stream extends the one
 * before it. Such a state is built but not kept: it does not render again, and
 * one long stream would otherwise push every finished text out. A stream's text
 * is kept when it is built again unchanged, as the transcript shows it.
 */
export function cachedTree<T>(key: string, text: string, build: () => T): T {
  const kept = trees.get(key);
  if (kept !== undefined) {
    trees.delete(key);
    trees.set(key, kept);
    return kept.tree as T;
  }
  const tree = build();
  if (!text) return tree;
  const stream = recent.findIndex((before) => text.length > before.length && text.startsWith(before));
  if (stream >= 0) {
    recent[stream] = text;
    return tree;
  }
  recent = [text, ...recent.filter((before) => before !== text)].slice(0, STREAMS);
  keep(key, text, tree);
  return tree;
}

type RemarkPlugin = NonNullable<Options['remarkPlugins']>[number];

/**
 * GitHub markdown for a message. One `~` is text: a home path such as `~/project` is
 * not a strikethrough mark. `~~text~~` strikes text.
 */
export const remarkMessageGfm: RemarkPlugin = [remarkGfm, { singleTilde: false }];

/** Recent texts whose block starts stay known: the stream tails and their earlier states. */
const NOTED_STARTS = 32;

const starts = new Map<string, readonly number[]>();

type ParsedRoot = { children?: Array<{ position?: { start?: { offset?: number } } }> };

/** Where each top-level block of a parsed markdown `tree` starts, or nothing when one lacks a position. */
export function blockOffsets(tree: unknown): readonly number[] | undefined {
  const offsets: number[] = [];
  for (const child of (tree as ParsedRoot).children ?? []) {
    const offset = child.position?.start?.offset;
    if (offset === undefined) return undefined;
    offsets.push(offset);
  }
  return offsets;
}

/** Note where each top-level block of `text` starts. */
export function noteStarts(text: string, offsets: readonly number[] | undefined): void {
  if (!offsets) return;
  starts.delete(text);
  starts.set(text, offsets);
  for (const oldest of starts.keys()) {
    if (starts.size <= NOTED_STARTS) break;
    starts.delete(oldest);
  }
}

/** Where each top-level block of `text` starts, if the app rendered `text` recently. */
export function blockStartsOf(text: string): readonly number[] | undefined {
  return starts.get(text);
}

/** A run of whole top-level blocks, at `start` in the text that it comes from. */
export interface SplitPiece {
  start: number;
  text: string;
}

/** `text` in pieces that join to it. Only the last piece can still change. */
export interface MarkdownSplit {
  text: string;
  pieces: readonly SplitPiece[];
}

/** `text` as one piece. */
export function wholeSplit(text: string): MarkdownSplit {
  return { text, pieces: [{ start: 0, text }] };
}

/**
 * A line that can define a link or a footnote, such as `[guide]: https://…` or `[^1]: …`.
 * A definition serves the links of all blocks, so a text with a definition stays whole.
 */
const DEFINITION = /^[ \t>*+\-\d.)]*\[(?:[^\\\]]|\\[\s\S])*\]:/m;

/**
 * Where the closed blocks of `text` end: at the start of the line where its last block opens.
 *
 * A block that opens on the unfinished last line can still change. `#` alone is a heading,
 * but `#x` continues the paragraph above it. Then that block and the block before it stay open.
 */
function closedLength(text: string, blocks: readonly number[] | undefined): number {
  if (!blocks || blocks.length < 2) return 0;
  let last = blocks.length - 1;
  if (!text.includes('\n', blocks[last])) last -= 1;
  if (last < 1) return 0;
  const cut = text.lastIndexOf('\n', blocks[last] - 1) + 1;
  return cut > 0 && /^[ \t]*$/.test(text.slice(cut, blocks[last])) ? cut : 0;
}

/**
 * The split of `text`, after the split of an earlier state of the same text.
 *
 * In markdown only the last top-level block of a text can still change. A block closes
 * when the next block opens on a finished line, and no later line opens it again. Thus
 * a closed block renders alone as it renders in the whole text. `startsOf` gives the
 * block starts of a parsed text. A text that does not extend the earlier state is one
 * piece again. The parse offsets do not count a byte order mark, so such a text stays whole.
 */
export function advanceSplit(
  previous: MarkdownSplit,
  text: string,
  startsOf: (text: string) => readonly number[] | undefined,
): MarkdownSplit {
  if (text === previous.text) return previous;
  if (!text.startsWith(previous.text) || text.startsWith('\uFEFF') || DEFINITION.test(text))
    return wholeSplit(text);
  const closed = previous.pieces.slice(0, -1);
  const tail = previous.pieces[previous.pieces.length - 1];
  const cut = closedLength(tail.text, startsOf(tail.text));
  const open = { start: tail.start + cut, text: text.slice(tail.start + cut) };
  if (!cut) return { text, pieces: [...closed, open] };
  return { text, pieces: [...closed, { start: tail.start, text: tail.text.slice(0, cut) }, open] };
}

registerMemorySource('markdown trees', () => {
  let bytes = 0;
  for (const { text, tree } of trees.values()) bytes += approxBytes(text) + approxBytes(tree);
  return [{ source: 'markdown trees', bytes, entries: trees.size }];
});
