import { type SessionArtifact } from '../lib/artifacts';

/**
 * Two documents produced by the same turn have to stay distinguishable at a
 * glance, and neither owns a colour of its own — so one is picked from the
 * machine palette by NAME. Stable across renders because it is a pure function
 * of the artifact, not a counter.
 */
const ARTIFACT_HUES = [
  'bg-machine-violet',
  'bg-machine-teal',
  'bg-machine-orange',
  'bg-machine-aqua',
  'bg-machine-indigo',
  'bg-machine-rose',
  'bg-machine-azure',
  'bg-machine-brass',
  'bg-machine-coral',
  'bg-machine-olive',
];

export function artifactHue(key: string): string {
  let hash = 0;
  for (let at = 0; at < key.length; at += 1) hash = (hash * 31 + key.charCodeAt(at)) >>> 0;
  return ARTIFACT_HUES[hash % ARTIFACT_HUES.length];
}

/**
 * What a screen reader is told about a tile. A thumbnail is a picture with no
 * text in it, so the name, the kind, the size and the turn that produced it are
 * the only things that make the control announceable — and they are exactly the
 * provenance the sighted meta line already carries.
 */
export function describeArtifact(artifact: SessionArtifact): string {
  return [
    artifact.name,
    artifact.version > 1 ? `version ${artifact.version}` : '',
    artifact.media,
    artifact.sizeLabel,
    `produced in turn ${artifact.turn}`,
  ]
    .filter(Boolean)
    .join(', ');
}
// The budget is ARITHMETIC, not taste: `text-chip` is a 14px rhythm and the box is
// 96px (`h-24`) less its own 12px of padding, so seven lines are 98px — six land whole
// and the seventh is the one the fade dissolves, which is what says "there is more of
// this". Eight lines overflowed by a line and a half, and the fade ate the fifth.
export const PREVIEW_LINES = 7;

/** One line of a peek: WHAT it is, so the tile can paint it the way the reader does. */
export type PreviewLine = {
  kind: 'heading' | 'bullet' | 'quote' | 'code' | 'text';
  text: string;
  /** A list's own column: `•`, `1.`, or a task's state. */
  mark?: string;
};

/** The head of a file, verbatim, blank lines dropped. */
export function previewLines(text: string, limit = PREVIEW_LINES): string[] {
  const lines: string[] = [];
  for (const line of text.split('\n')) {
    const trimmed = line.trimEnd();
    if (trimmed.trim() === '') continue;
    lines.push(trimmed);
    if (lines.length === limit) break;
  }
  return lines;
}

/** Everything markdown spells with punctuation, spent: the WORDS are the peek. */
function inlineText(line: string): string {
  return line
    .replace(/!\[([^\]]*)\]\([^)]*\)/g, '$1')
    .replace(/\[([^\]]+)\]\([^)]*\)/g, '$1')
    .replace(/<[^>]*>/g, '')
    .replace(/`+/g, '')
    .replace(/\*\*|__|~~/g, '')
    .replace(/(^|[\s([])[*_]([^*_]+)[*_]/g, '$1$2')
    .replace(/\s+/g, ' ')
    .trim();
}

/**
 * The head of a markdown note, read as the lines it is made of.
 *
 * This is NOT a second renderer — `ChatContent`'s `Markdown` is the app's one, and it
 * gets the whole document one tap away. Nothing renders in 96px; what a peek needs is
 * the single question "what is this line", answered cheaply, so the paint can give a
 * title its weight and a list its column. Front matter, rules, fences and a table's
 * hairline are the file's plumbing and are dropped — a tile has three lines to make
 * two notes distinguishable, and none of them is `---`.
 */
export function previewBlocks(text: string, limit = PREVIEW_LINES): PreviewLine[] {
  const out: PreviewLine[] = [];
  const lines = text.split('\n');
  let front = lines[0]?.trim() === '---';
  let fenced = false;
  for (let at = front ? 1 : 0; at < lines.length && out.length < limit; at += 1) {
    const line = lines[at].trim();
    if (front) {
      if (line === '---' || line === '...') front = false;
      continue;
    }
    if (/^(```|~~~)/.test(line)) {
      fenced = !fenced;
      continue;
    }
    if (fenced) {
      if (line) out.push({ kind: 'code', text: line });
      continue;
    }
    if (!line) continue;
    if (/^([-*_=])\1{2,}$/.test(line)) continue;
    if (/^\|?[\s:|-]*\|[\s:|-]*$/.test(line) && line.includes('-')) continue;
    const heading = /^(#{1,6})\s+(.*)$/.exec(line);
    if (heading) {
      const words = inlineText(heading[2].replace(/\s+#+$/, ''));
      if (words) out.push({ kind: 'heading', text: words });
      continue;
    }
    const quote = /^>\s?(.*)$/.exec(line);
    if (quote) {
      const words = inlineText(quote[1]);
      if (words) out.push({ kind: 'quote', text: words });
      continue;
    }
    const bullet = /^([-*+]|\d+[.)])\s+(.*)$/.exec(line);
    if (bullet) {
      const task = /^\[([ xX])\]\s*(.*)$/.exec(bullet[2]);
      const words = inlineText(task ? task[2] : bullet[2]);
      let mark = '•';
      if (task) mark = task[1] === ' ' ? '○' : '✓';
      else if (/^\d/.test(bullet[1])) mark = bullet[1];
      if (words) out.push({ kind: 'bullet', text: words, mark });
      continue;
    }
    if (line.startsWith('|')) {
      const cells = line
        .split('|')
        .map((cell) => inlineText(cell))
        .filter(Boolean);
      if (cells.length) out.push({ kind: 'text', text: cells.join(' · ') });
      continue;
    }
    const words = inlineText(line);
    if (words) out.push({ kind: 'text', text: words });
  }
  return out;
}
