import { parseUnifiedDiff, startOf, type AppDiffLine } from './app-diff';
import type { ReviewSnapshot, ViewAnchor } from './wire.generated';

type ReviewFile = ReviewSnapshot['files'][number];
type Rows = { lines: AppDiffLine[]; text: string[] };
type Quote = { before: string[]; selected: string[]; after: string[] };
export type ReviewLocation = Quote & {
  original: ViewAnchor;
  revision: string;
  requiredContext: number;
};

// Only index files with comments. Several drafts can share one read of the patch.
const indexed = new WeakMap<ReviewFile, Rows>();
function rowsOf(snapshot: ReviewSnapshot | undefined, path: string) {
  const file = snapshot?.files.find((item) => item.path === path);
  if (!file) return;
  let rows = indexed.get(file);
  if (!rows) {
    const lines = parseUnifiedDiff(file.diff).flatMap((part) => part.hunks.flatMap((hunk) => hunk.lines));
    const mark = { add: '+', remove: '-', context: ' ' };
    rows = { lines, text: lines.map((row) => mark[row.kind] + row.text) };
    indexed.set(file, rows);
  }
  return rows;
}

function numberOn(row: AppDiffLine, side: ViewAnchor['side']) {
  return side === 'old' ? row.old_line : row.new_line;
}

// Find exact ranges in one pass, even in a long file of repeated lines.
function* occurrences(text: string[], selected: string[]) {
  const prefix = new Uint32Array(selected.length);
  for (let i = 1, n = 0; i < selected.length; i++) {
    while (n && selected[i] !== selected[n]) n = prefix[n - 1];
    if (selected[i] === selected[n]) n++;
    prefix[i] = n;
  }
  for (let i = 0, n = 0; i < text.length; i++) {
    while (n && text[i] !== selected[n]) n = prefix[n - 1];
    if (text[i] === selected[n]) n++;
    if (n === selected.length) {
      yield i + 1 - n;
      n = prefix[n - 1];
    }
  }
}

// Count consecutive neighbours on either side. Never break ties by line number.
function match(text: string[], { before, selected, after }: Quote) {
  let best = -1;
  let second = -1;
  let at = -1;
  for (const i of occurrences(text, selected)) {
    let left = 0;
    let right = 0;
    while (left < before.length && text[i - left - 1] === before[left]) left++;
    while (right < after.length && text[i + selected.length + right] === after[right]) right++;
    const score = left + right;
    if (score > best) {
      second = best;
      best = score;
      at = i;
    } else second = Math.max(second, score);
    if (second === before.length + after.length) break;
  }
  return { at, best, second };
}

/** Capture from the diff the reader saw, even when a newer reply is waiting. */
export function reviewLocation(snapshot: ReviewSnapshot | undefined, original: ViewAnchor): ReviewLocation | undefined {
  const rows = rowsOf(snapshot, original.path);
  if (!snapshot || !rows) return;
  const start = startOf(original);
  const first = rows.lines.findIndex((row) => numberOn(row, start.side) === start.line);
  const last = rows.lines.findIndex((row) => numberOn(row, original.side) === original.line);
  if (first < 0 || last < first) return;
  const quote = {
    before: rows.text.slice(Math.max(0, first - 3), first).reverse(),
    selected: rows.text.slice(first, last + 1),
    after: rows.text.slice(last + 1, last + 4),
  };
  // A repeated fragment must still beat its original alternatives if one disappears.
  const { second } = match(rows.text, quote);
  return { ...quote, original, revision: snapshot.revision, requiredContext: second + 1 };
}

/** Resolve both ends in the same file. A missing or ambiguous quote stays outside the code. */
export function reviewAnchor(snapshot: ReviewSnapshot | undefined, location: ReviewLocation): ViewAnchor | undefined {
  const { original, selected, revision, requiredContext } = location;
  if (snapshot?.revision === revision) return original;
  const rows = rowsOf(snapshot, original.path);
  if (!rows) return;
  const { at, best, second } = match(rows.text, location);
  if (at < 0 || best === second || best < requiredContext) return;
  const line = numberOn(rows.lines[at + selected.length - 1], original.side);
  if (line === undefined) return;
  if (original.start_line === undefined) return { ...original, line };
  const start_line = numberOn(rows.lines[at], original.start_side ?? original.side);
  return start_line === undefined ? undefined : { ...original, start_line, line };
}

export function reviewLines(anchor: ViewAnchor) {
  const start = anchor.start_line ? `${anchor.start_side ?? anchor.side} line ${anchor.start_line} to ` : '';
  return `${start}${anchor.side} line ${anchor.line}`;
}
