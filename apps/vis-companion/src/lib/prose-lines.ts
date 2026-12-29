/**
 * WHERE PROSE BREAKS, AND WHICH LINES IT MAY STRETCH. The browser breaks and justifies the
 * text. This module reads those lines and finds the ones that justification would tear open.
 * `JustifiedProse` sets such a line of finished text; `ComposerBox` sets it while somebody
 * types. Both use the rules here, so a draft reads like the message it becomes.
 */

/** A text as it stands on the screen. Offsets are offsets in `text`. */
export type ProseFlow = {
  /** The box whose styles and column the text has. */
  element: HTMLElement;
  text: string;
  /** The text with the spaces inside atomic boxes made non-breaking, at the same offsets. */
  measured: string;
  /** Atomic boxes (code, buttons, chips) as `[start, end)` ranges, measured as one word each. */
  atomic: readonly (readonly [start: number, end: number])[];
  /** The visible rectangles of `[start, end)`: at least one for each line that it stands on. */
  rects: (start: number, end: number) => DOMRect[];
  /** The element whose styles break the text at `offset`. */
  owner: (offset: number) => Element;
};

/** `text` with the spaces of its atomic boxes made non-breaking. */
export function measuredText(text: string, atomic: ProseFlow['atomic']): string {
  let measured = '';
  let at = 0;
  for (const [start, end] of atomic) {
    measured += text.slice(at, start) + text.slice(start, end).replace(/[ \t\r\n\f]/g, '\u00a0');
    at = end;
  }
  return measured + text.slice(at);
}

/**
 * A token at least this long is a path, an identifier or a link. Hyphenation cannot split
 * it, so the line before it may have to stretch its few gaps across the whole column.
 */
const LONG_TOKEN = 18;
/**
 * Native justification stretches the gaps of every line but the last. Beside an atomic
 * box or a long token, a line can hold only one or two gaps. A line whose gaps would grow
 * wider than this many natural spaces keeps its natural spacing and ends ragged instead,
 * as the terminal client does. At 5, a line beside a long path showed holes of 4 spaces.
 */
const MAX_GAP = 2.5;
/**
 * When the gaps of a line reach `MAX_GAP`, its letters take the rest, up to this part of a
 * natural space each: under 1px on a phone. A line that needs more ends ragged.
 */
const MAX_TRACKING = 0.16;
/**
 * A column that holds fewer natural spaces than this is narrow, as on a phone. A few short
 * words can then fill a line with only two or three gaps, so every line is checked. A wider
 * column has gaps enough, and only a risky token is worth a read there.
 */
const NARROW_COLUMN = 72;

export type ProseLine = {
  start: number;
  end: number;
  /** The source whitespace between this line and the next; empty after a split word. */
  separator: string;
  /** The browser hyphenated the word that this line ends in. */
  hyphen: boolean;
  /** Natural spacing: justified, its gaps would open wider than `MAX_GAP`. */
  ragged: boolean;
  /** Pixels between letters that keep the gaps of a justified line at `MAX_GAP`. */
  tracking: number;
};

const glyphs = new Map<string, number>();

/** A loaded web font replaces fallback metrics under the same CSS name. */
export function clearGlyphWidths() {
  glyphs.clear();
}

let canvas: CanvasRenderingContext2D | null | undefined;

/**
 * The width of one glyph, such as a natural space, in a paragraph's font. A canvas measures it
 * without touching the document, so the reads of many paragraphs share one layout.
 */
function glyphWidth(style: CSSStyleDeclaration, glyph: string): number {
  const font = `${style.fontStyle} ${style.fontWeight} ${style.fontSize} ${style.fontFamily}`;
  const key = `${glyph}${font}`;
  let width = glyphs.get(key);
  if (width === undefined) {
    canvas ??= document.createElement('canvas').getContext('2d');
    if (!canvas) return 0;
    canvas.font = font;
    width = canvas.measureText(glyph).width;
    glyphs.set(key, width);
  }
  return width;
}

/** A reader of the text nodes below `element`, or null when they do not hold `length` characters. */
export function textRects(element: Element, length: number): Pick<ProseFlow, 'rects' | 'owner'> | null {
  const leaves: Text[] = [];
  const offsets = [0];
  const walker = document.createTreeWalker(element, NodeFilter.SHOW_TEXT);
  while (walker.nextNode()) {
    const leaf = walker.currentNode as Text;
    if (!leaf.length) continue;
    leaves.push(leaf);
    offsets.push(offsets[offsets.length - 1] + leaf.length);
  }
  if (offsets[offsets.length - 1] !== length) return null;
  const locate = (index: number): readonly [Text, number] => {
    let low = 0;
    let high = leaves.length - 1;
    while (low < high) {
      const middle = Math.floor((low + high) / 2);
      if (offsets[middle + 1] <= index) low = middle + 1;
      else high = middle;
    }
    return [leaves[low], index - offsets[low]];
  };
  const range = document.createRange();
  return {
    rects: (start, end) => {
      const [startNode, startOffset] = locate(start);
      const [endNode, endOffset] = locate(end - 1);
      range.setStart(startNode, startOffset);
      range.setEnd(endNode, endOffset + 1);
      return [...range.getClientRects()].filter((rect) => rect.height > 0);
    },
    owner: (offset) => locate(offset)[0].parentElement ?? element,
  };
}

/**
 * The lines exactly as the browser broke them. Returns `null` when native justification
 * already reads well, or when a break cannot be kept outside the native flow. Every line of
 * a `literal` text keeps its natural spacing.
 */
export function proseLines(flow: ProseFlow, literal = false): ProseLine[] | null {
  const { element, text, measured, rects } = flow;
  const style = getComputedStyle(element);
  if (
    style.direction !== 'ltr' ||
    style.writingMode !== 'horizontal-tb' ||
    !['normal', 'pre-wrap'].includes(style.whiteSpace) ||
    style.textTransform !== 'none' ||
    parseFloat(style.textIndent) !== 0
  )
    return null;
  const middle = (rect: DOMRect) => rect.top + rect.height / 2;
  /**
   * The box of one letter. For the first letter after a split, Chromium first reports an
   * empty box at the end of the old line, so the last box is the one that holds the letter.
   */
  const letter = (at: number) => rects(at, at + 1).at(-1);
  const column =
    element.clientWidth - parseFloat(style.paddingLeft) - parseFloat(style.paddingRight);
  /**
   * Whether the browser drew a hyphen at a break inside a word: `false` when it breaks
   * without one, `null` when the break cannot be told apart and the lines stay native.
   */
  const hyphenated = (offset: number): boolean | null => {
    // Source hyphens and slashes are break opportunities without a glyph.
    if (/[-‐/]/u.test(text[offset - 1])) return false;
    // So is each edge of an atomic box.
    if (flow.atomic.some(([start, end]) => offset === start || offset === end)) return false;
    const owner = getComputedStyle(flow.owner(offset));
    // A path breaks at its `<wbr>` and never gets a hyphen.
    if (owner.hyphens === 'none') return false;
    const letters = /\p{L}/u.test(text[offset - 1]) && /\p{L}/u.test(text[offset]);
    if (owner.hyphens === 'auto' && letters) {
      // Overflow wrapping breaks only a word wider than the column: a narrower word broke
      // by hyphenation, and the browser drew a hyphen there.
      let start = offset;
      let end = offset;
      while (start > 0 && !/[ \t\r\n\f]/.test(measured[start - 1])) start--;
      while (end < measured.length && !/[ \t\r\n\f]/.test(measured[end])) end++;
      const word = rects(start, end).reduce((sum, rect) => sum + rect.width, 0);
      if (word > 0 && word <= column) return true;
    }
    if (
      owner.wordBreak === 'break-all' ||
      owner.overflowWrap === 'anywhere' ||
      owner.overflowWrap === 'break-word'
    )
      return false;
    return owner.hyphens === 'auto' && letters ? true : null;
  };
  const space = glyphWidth(style, ' ');
  if (!(space > 0)) return null;
  /** A gap that native justification stretched past `MAX_GAP` natural spaces. */
  const wide = (offset: number) => {
    if (offset < 0 || offset >= text.length || !/[ \t\r\n\f]/.test(measured[offset])) return false;
    const gap = rects(offset, offset + 1)[0];
    return !!gap && gap.width > MAX_GAP * space;
  };
  const words = [...measured.matchAll(/[^ \t\r\n\f]+/g)];
  if (!words.length) return null;

  // Each read costs tens of microseconds. In a wide column, wide gaps open only beside a risky
  // token: on its own line, or on the line above it. Read those first. `text-wrap: pretty` can move
  // words before the token down beside it, so the line above ends at the last earlier
  // word that stands higher than the token, not always at the word just before it.
  const risky = [
    ...flow.atomic,
    ...words
      .filter(([word]) => word.length >= LONG_TOKEN)
      .map(({ index, 0: word }): [number, number] => [index, index + word.length]),
  ];
  const narrow = column < NARROW_COLUMN * space;
  const suspects = new Set<number>(
    narrow ? words.slice(0, -1).map(({ index, 0: word }) => index + word.length) : [],
  );
  for (const [start, end] of risky) {
    suspects.add(end);
    suspects.add(start - 1);
    const top = rects(start, end)[0]?.top;
    if (top === undefined) continue;
    const above = (index: number) => {
      const { index: at, 0: word } = words[index];
      const rect = rects(at, at + word.length)[0];
      return !!rect && middle(rect) < top;
    };
    let low = -1;
    let high = words.findIndex(({ index }) => index >= start) - 1;
    if (high < -1) high = words.length - 1;
    while (low < high) {
      const at = Math.ceil((low + high) / 2);
      if (above(at)) low = at;
      else high = at - 1;
    }
    if (low >= 0) suspects.add(words[low].index - 1);
  }
  if (!literal && ![...suspects].some(wide)) return null;

  /** The rectangles of each word, read once: one per line it stands on. */
  const read: DOMRect[][] = [];
  const wordRects = (index: number) => {
    let found = read[index];
    if (!found) {
      const { index: start, 0: word } = words[index];
      found = read[index] = rects(start, start + word.length);
      if (!found.length) throw new RangeError('Unmeasured word');
    }
    return found;
  };
  const lines: Omit<ProseLine, 'separator' | 'ragged' | 'tracking'>[] = [];
  let lineStart = words[0].index;
  let lineEnd = lineStart;
  let bottom = Number.NaN;
  let next = 0;
  let guess = 4;
  /** The current line holds the rest of a split word and is not pushed yet. */
  let open = false;
  const push = (start: number, end: number, hyphen: boolean) => {
    lines.push({ start, end, hyphen });
  };
  while (next < words.length) {
    if (Number.isNaN(bottom)) bottom = wordRects(next)[0].bottom;
    const onLine = (index: number) => middle(wordRects(index)[0]) <= bottom;
    if (!onLine(next)) {
      // The rest of a split word filled its line.
      push(lineStart, lineEnd, false);
      lineStart = words[next].index;
      bottom = Number.NaN;
      open = false;
      continue;
    }
    // Gallop to the last word on this line, then search between the last two guesses.
    let low = next;
    let high = next;
    for (let step = guess; high < words.length - 1; step *= 2) {
      const probe = Math.min(words.length - 1, high + step);
      if (!onLine(probe)) {
        high = probe - 1;
        break;
      }
      low = high = probe;
    }
    while (low < high) {
      const at = Math.ceil((low + high) / 2);
      if (onLine(at)) low = at;
      else high = at - 1;
    }
    guess = Math.max(1, low - next + 1);
    const { index: start, 0: word } = words[low];
    const end = start + word.length;
    next = low + 1;
    lineEnd = end;
    const fragments = wordRects(low);
    if (middle(fragments[fragments.length - 1]) <= bottom) {
      push(lineStart, end, false);
      if (next < words.length) lineStart = words[next].index;
      bottom = Number.NaN;
      open = false;
      continue;
    }
    open = true;
    // The browser split this word across lines: find each break by its first moved letter.
    let from = Math.max(start, lineStart);
    for (let guard = 0; guard < 64; guard++) {
      const last = letter(end - 1);
      if (!last || middle(last) <= bottom) break;
      let first = from + 1;
      let past = end - 1;
      while (first < past) {
        const at = Math.floor((first + past) / 2);
        const glyph = letter(at);
        if (glyph && middle(glyph) > bottom) past = at;
        else first = at + 1;
      }
      // Inline code breaks at its own spaces, or anywhere in a token too long for a line,
      // and never with a hyphen.
      const inBox = flow.atomic.some(([start, end]) => first > start && first < end);
      const hyphen = inBox ? false : hyphenated(first);
      if (hyphen === null) return null;
      push(lineStart, first, hyphen);
      const moved = letter(first);
      if (!moved) return null;
      lineStart = from = first;
      bottom = moved.bottom;
    }
  }
  if (open) push(lineStart, lineEnd, false);

  let repaired = false;
  const composed = lines.map((line, index): ProseLine => {
    const next = lines[index + 1];
    let ragged = false;
    let tracking = 0;
    if (next && literal) {
      ragged = true;
    } else if (next) {
      // A line whose only spaces are inside code has no gap to stretch: code keeps its spaces.
      const gap = measured.slice(line.start, line.end).search(/[ \t\r\n\f]/);
      ragged =
        gap < 0 ? /[ \t\r\n\f]/.test(text.slice(line.start, line.end).trim()) : wide(line.start + gap);
    }
    repaired ||= ragged;
    if (ragged && next && !literal) {
      const source = measured.slice(line.start, line.end);
      const gaps = [...source.matchAll(/[ \t\r\n\f]+/g)];
      const over = gaps.reduce((sum, { index: at }) => {
        const gap = rects(line.start + at, line.start + at + 1)[0];
        return sum + (gap ? gap.width - MAX_GAP * space : 0);
      }, 0);
      const each = over / (source.length + (line.hyphen ? 1 : 0));
      if (each > 0 && each <= MAX_TRACKING * space) {
        // Round down: the gaps take what is left, and the line never wraps.
        tracking = Math.floor(each * 100) / 100;
        ragged = false;
      }
    }
    return {
      ...line,
      separator: next ? text.slice(line.end, next.start) : '',
      ragged,
      tracking,
    };
  });
  return repaired ? composed : null;
}

/** Where the line before the last one starts: words above it cannot move while the text grows. */
export function resumePoint({ measured, rects }: ProseFlow): number {
  const words = [...measured.matchAll(/[^ \t\r\n\f]+/g)];
  const top = (index: number) => rects(words[index].index, words[index].index + 1).at(-1)?.top ?? 0;
  /** The first word on the line of `index`. */
  const first = (index: number) => {
    const line = top(index);
    let low = 0;
    let high = index;
    while (low < high) {
      const at = Math.floor((low + high) / 2);
      if (top(at) < line - 1) low = at + 1;
      else high = at;
    }
    return low;
  };
  if (!words.length) return 0;
  const last = first(words.length - 1);
  return last ? words[first(last - 1)].index : 0;
}
