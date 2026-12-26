import type { SyntaxSegment } from './syntax';

function stripAnsi(value: string): string {
  return value.replace(/\u001b\[[0-?]*[ -/]*[@-~]/g, '');
}

// The engine paints grep needles with reverse video (`ESC[7m … ESC[27m`), exactly
// like the TUI. Markdown cannot carry SGR, so the pair is rewritten into private-use
// sentinels that survive fence parsing and are turned back into a highlighted span
// by the code renderer (and dropped everywhere else).
const MARK_OPEN = '\u0091';
const MARK_CLOSE = '\u0092';
const MARK_SENTINELS = /[\u0091\u0092]/g;
const MARK_CLASS = 'bg-accent text-accent-foreground';

export function markAnsiHighlights(value: string): string {
  const marked = value
    .replace(MARK_SENTINELS, '')
    .replace(/\u001b\[([0-9;]*)m/g, (match, params: string) => {
      const codes = params === '' ? ['0'] : params.split(';');
      if (codes.includes('7')) return MARK_OPEN;
      if (codes.includes('27') || codes.includes('0')) return MARK_CLOSE;
      return match;
    });
  return stripAnsi(marked);
}

export function stripMarks(value: string): string {
  return value.replace(MARK_SENTINELS, '');
}

// Pull the sentinels back out, leaving clean text plus the [from, to) offsets that
// were highlighted — so Prism only ever sees real source.
export function extractMarks(value: string): {
  text: string;
  ranges: [number, number][];
} {
  if (!value.includes(MARK_OPEN) && !value.includes(MARK_CLOSE)) return { text: value, ranges: [] };
  const ranges: [number, number][] = [];
  let text = '';
  let open: number | null = null;
  for (const char of value) {
    if (char === MARK_OPEN) {
      if (open == null) open = text.length;
      continue;
    }
    if (char === MARK_CLOSE) {
      if (open != null && text.length > open) ranges.push([open, text.length]);
      open = null;
      continue;
    }
    text += char;
  }
  if (open != null && text.length > open) ranges.push([open, text.length]);
  return { text, ranges };
}

// Re-cut syntax segments so every highlighted range becomes its own segment; the
// match class replaces the token class outright (reverse video wins, like the TUI).
// With `background`, the token keeps its class and only gets that background.
export function applyMarks(segments: SyntaxSegment[], ranges: [number, number][], background?: string): SyntaxSegment[] {
  if (ranges.length === 0) return segments;
  const out: SyntaxSegment[] = [];
  let offset = 0;
  for (const segment of segments) {
    const start = offset;
    const end = start + segment.text.length;
    offset = end;
    let cursor = start;
    for (const [from, to] of ranges) {
      if (to <= cursor || from >= end) continue;
      const hitFrom = Math.max(from, cursor);
      const hitTo = Math.min(to, end);
      if (hitFrom > cursor) {
        out.push({
          text: segment.text.slice(cursor - start, hitFrom - start),
          className: segment.className,
        });
      }
      out.push({
        text: segment.text.slice(hitFrom - start, hitTo - start),
        className: background ? `${segment.className} ${background}` : MARK_CLASS,
      });
      cursor = hitTo;
    }
    if (cursor < end)
      out.push({
        text: segment.text.slice(cursor - start),
        className: segment.className,
      });
  }
  return out;
}
