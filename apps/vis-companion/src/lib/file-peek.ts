import { csvNumber, parseCsv } from '@/components/DataTable/table-data';
import {
  attachmentBytes, docKindLabel, isCodeMedia, isMarkdownMedia, isMarkupMedia, isPdfMedia, isSubtitleMedia, isTableMedia,
  isTextMedia, isZipMedia,
} from './artifacts';
import type { GatewayClient } from './gateway';
import { openPdf, type RenderedPage } from './pdf-annotate';
import { languageOfPath } from './syntax';
import type { TurnFile } from './turn-files';
import type { ActivityEvidence, IterationAttachment } from './wire.generated';
import { readZipEntries } from './zip';

type Diff = Extract<ActivityEvidence, { kind: 'diff' }>;
type DiffLine = Diff['lines'][number];

export type LogRow = { key: number; text: string; isError: boolean };
export type LogPulse = { bars: number[]; errorAt: number | null; from: string; to: string };
export type JsonRow = { key: string; value: string; type: 'string' | 'number' | 'word' | 'group'; isNested: boolean };

/** What a preview shows of a file, and what it says about it in a few words. */
export type FilePeek = { says: string } & (
  | { kind: 'none' }
  | { kind: 'pages'; pages: RenderedPage[] }
  | { kind: 'diff'; diff: Diff }
  | { kind: 'lines'; text: string; language: string }
  | { kind: 'log'; pulse: LogPulse | null; rows: LogRow[] }
  | { kind: 'table'; head: string[]; rows: string[][]; most: (number | null)[] }
  | { kind: 'json'; rows: JsonRow[] }
  | { kind: 'files'; files: { name: string; size: number }[] }
  | { kind: 'markdown'; text: string }
);

/** A preview reads only this much of a large text. */
const PEEK_BYTES = 256 * 1024;
const PEEK_LINES = 12;
const PEEK_LINE_LENGTH = 200;
const PEEK_MARKDOWN = 2_000;

export const count = (n: number, noun: string) => `${n} ${noun}${n === 1 ? '' : 's'}`;
const clip = (line: string) => (line.length > PEEK_LINE_LENGTH ? `${line.slice(0, PEEK_LINE_LENGTH)}…` : line);
const linesOf = (text: string) => { const body = text.trimEnd(); return body ? body.split(/\r?\n/) : []; };

type Op = { kind: 'context' | 'addition' | 'deletion'; text: string };
/** The largest table of the line comparison. A larger change shows as removed and added lines. */
const DIFF_CELLS = 250_000;

function middleOps(before: string[], after: string[]): Op[] {
  const removed = (text: string): Op => ({ kind: 'deletion', text });
  const added = (text: string): Op => ({ kind: 'addition', text });
  if (before.length * after.length > DIFF_CELLS) return [...before.map(removed), ...after.map(added)];
  const width = after.length + 1;
  const same = new Uint32Array((before.length + 1) * width);
  for (let i = before.length - 1; i >= 0; i -= 1)
    for (let j = after.length - 1; j >= 0; j -= 1)
      same[i * width + j] = before[i] === after[j]
        ? same[(i + 1) * width + j + 1] + 1 : Math.max(same[(i + 1) * width + j], same[i * width + j + 1]);
  const ops: Op[] = [];
  let i = 0, j = 0;
  while (i < before.length || j < after.length) {
    if (i < before.length && j < after.length && before[i] === after[j]) { ops.push({ kind: 'context', text: before[i] }); i += 1; j += 1; }
    else if (i < before.length && (j === after.length || same[(i + 1) * width + j] >= same[i * width + j + 1])) { ops.push(removed(before[i])); i += 1; }
    else { ops.push(added(after[j])); j += 1; }
  }
  return ops;
}

const DIFF_CONTEXT = 2;
const DIFF_LINES = 40;

/** The change between two versions, in the form of the diff of a step. */
export function versionDiff(before: string[], after: string[], since: string): { diff: Diff; says: string } | null {
  let start = 0;
  while (start < before.length && start < after.length && before[start] === after[start]) start += 1;
  let tail = 0;
  while (tail < before.length - start && tail < after.length - start && before[before.length - 1 - tail] === after[after.length - 1 - tail]) tail += 1;
  const middle = middleOps(before.slice(start, before.length - tail), after.slice(start, after.length - tail));
  if (!middle.length) return null;
  const context = (text: string): Op => ({ kind: 'context', text });
  const first = Math.max(0, start - DIFF_CONTEXT);
  const ops = [...before.slice(first, start).map(context), ...middle, ...before.slice(before.length - tail).slice(0, DIFF_CONTEXT).map(context)];
  const lines: DiffLine[] = [];
  let old = first, now = first;
  // Lines far from a change are left out. A hunk line gives the place of the next ones.
  const isNear = ops.map((_, at) => ops.slice(Math.max(0, at - DIFF_CONTEXT), at + DIFF_CONTEXT + 1).some((op) => op.kind !== 'context'));
  ops.forEach((op, at) => {
    if (isNear[at] && !isNear[at - 1]) {
      const end = isNear.indexOf(false, at);
      const hunk = ops.slice(at, end < 0 ? undefined : end);
      const size = (without: Op['kind']) => hunk.filter((part) => part.kind !== without).length;
      const [oldSize, newSize] = [size('addition'), size('deletion')];
      lines.push({ kind: 'hunk', text: `@@ -${oldSize ? old + 1 : old},${oldSize} +${newSize ? now + 1 : now},${newSize} @@` });
    }
    if (isNear[at]) lines.push({ kind: op.kind, text: clip(op.text) });
    if (op.kind !== 'addition') old += 1;
    if (op.kind !== 'deletion') now += 1;
  });
  const additions = middle.filter((op) => op.kind === 'addition').length;
  const deletions = middle.filter((op) => op.kind === 'deletion').length;
  const says = additions === 1 && deletions === 1 && middle.length === 2 ? `Line ${start + 1} changed since ${since}`
    : `${[additions ? `${count(additions, 'line')} added` : '', deletions ? `${additions ? deletions : count(deletions, 'line')} removed` : ''].filter(Boolean).join(', ')} since ${since}`;
  return {
    says,
    diff: { kind: 'diff', text: '', lines: lines.slice(0, DIFF_LINES), additions, deletions, modifications: 0, is_truncated: lines.length > DIFF_LINES, is_redacted: false },
  };
}

const LOG_TIME = /(?:^|[T\s[])([01]\d|2[0-3]):([0-5]\d):([0-5]\d)/;
const LOG_ERROR = /\b(?:error|fatal|panic(?:ked)?|exception|traceback|failed)\b/i;
const LOG_CLEAN = /\b(?:0|no)\s+(?:errors?|failed|failures?)\b/i;
const LOG_BARS = 40;
const DAY = 86_400;

/** The seconds of each line with a time. A log that passes midnight goes on in the next day. */
function logTimes(lines: string[]): (number | null)[] {
  let last = -Infinity, day = 0;
  return lines.map((line) => {
    const hit = LOG_TIME.exec(line.slice(0, 80));
    if (!hit) return null;
    const clock = Number(hit[1]) * 3_600 + Number(hit[2]) * 60 + Number(hit[3]);
    if (clock + day < last - DAY / 2) day += DAY;
    last = clock + day;
    return last;
  });
}
const clockOf = (seconds: number) => {
  const minutes = Math.floor((seconds % DAY) / 60);
  return `${String(Math.floor(minutes / 60)).padStart(2, '0')}:${String(minutes % 60).padStart(2, '0')}`;
};

export function isLog(name: string, lines: string[]): boolean {
  if (/\.log$/i.test(name)) return true;
  const head = lines.slice(0, 50);
  return head.length >= 8 && head.filter((line) => LOG_TIME.test(line.slice(0, 80))).length > head.length / 2;
}

/** The lines round the last error, and how many lines each part of the time has. */
export function logPeek(lines: string[], isWhole: boolean): FilePeek {
  const errors = lines.flatMap((line, at) => (LOG_ERROR.test(line) && !LOG_CLEAN.test(line) ? [at] : []));
  const at = errors.at(-1);
  const times = logTimes(lines);
  const known = times.filter((time) => time !== null);
  const from = known.reduce((least, time) => Math.min(least, time), Infinity);
  const to = known.reduce((most, time) => Math.max(most, time), -Infinity);
  let pulse: LogPulse | null = null;
  const barOf = (time: number) => Math.min(LOG_BARS - 1, Math.max(0, Math.floor(((time - from) / (to - from)) * LOG_BARS)));
  const errorTime = at === undefined ? null : times[at];
  if (known.length >= 8 && to > from) {
    const bars = Array.from({ length: LOG_BARS }, () => 0);
    for (const time of known) bars[barOf(time)] += 1;
    pulse = { bars, errorAt: errorTime === null ? null : barOf(errorTime), from: clockOf(from), to: clockOf(to) };
  }
  const size = pulse ? 5 : 9;
  const start = Math.max(0, Math.min(at === undefined ? lines.length : at - 1, lines.length - size));
  const total = isWhole ? ` in ${count(lines.length, 'line')}` : ' in the last part';
  const when = errorTime === null ? '' : clockOf(errorTime);
  return {
    kind: 'log', pulse,
    rows: lines.slice(start, start + size).map((text, offset) => ({ key: start + offset, text: clip(text), isError: errors.includes(start + offset) })),
    says: errors.length === 0 ? (isWhole ? count(lines.length, 'line') : 'The last lines')
      : errors.length === 1 ? `1 error${when && ` at ${when}`}${total}`
        : `${errors.length} errors${when && `, the last at ${when},`}${total}`,
  };
}

const TABLE_COLUMNS = 5;
const TABLE_ROWS = 7;

function tablePeek(text: string, isWhole: boolean): FilePeek {
  const grid = parseCsv(text).filter((row) => row.some((cell) => cell !== ''));
  const [head = [], ...all] = grid;
  // The last row of a cut text can be half a row.
  const rows = isWhole ? all : all.slice(0, -1);
  const columns = grid.reduce((most, row) => Math.max(most, row.length), 0);
  const most = head.slice(0, TABLE_COLUMNS).map((_, at) => {
    const values = rows.map((row) => row[at] ?? '').filter(Boolean).map(csvNumber);
    if (!values.length || values.some((value) => value === null || value < 0)) return null;
    return values.reduce<number>((largest, value) => Math.max(largest, value ?? 0), 0) || null;
  });
  return {
    kind: 'table', most, head: head.slice(0, TABLE_COLUMNS), rows: rows.slice(0, TABLE_ROWS).map((row) => row.slice(0, TABLE_COLUMNS)),
    says: [isWhole ? count(rows.length, 'row') : '', count(columns, 'column')].filter(Boolean).join(', '),
  };
}

const JSON_ROWS = 9;
const isGroup = (value: unknown): value is object => typeof value === 'object' && value !== null;

function depthOf(value: unknown): number {
  let level: unknown[] = [value], depth = 0;
  while ((level = level.filter(isGroup)).length) { depth += 1; level = level.flatMap((part) => Object.values(part as object)); }
  return depth;
}

function jsonPeek(value: unknown): FilePeek | null {
  if (!isGroup(value)) return null;
  const say = (part: unknown) => (Array.isArray(part) ? count(part.length, 'item') : count(Object.keys(part as object).length, 'key'));
  const row = (key: string, part: unknown, isNested: boolean): JsonRow => ({
    key, isNested,
    value: isGroup(part) ? say(part) : clip(typeof part === 'string' ? part : String(part)),
    type: isGroup(part) ? 'group' : typeof part === 'string' ? 'string' : typeof part === 'number' ? 'number' : 'word',
  });
  const rows: JsonRow[] = [];
  for (const [key, part] of Object.entries(value)) {
    if (rows.length >= JSON_ROWS) break;
    rows.push(row(key, part, false));
    if (isGroup(part)) for (const [inner, leaf] of Object.entries(part).slice(0, 4)) rows.push(row(inner, leaf, true));
  }
  const depth = depthOf(value);
  return { kind: 'json', rows: rows.slice(0, JSON_ROWS), says: `${say(value)}${depth > 1 ? ` in ${depth} levels` : ''}` };
}

function markdownPeek(text: string, lines: number, isWhole: boolean): FilePeek {
  const plain = text.replace(/^ {0,3}(`{3,}|~{3,})[\s\S]*?^ {0,3}\1.*$/gm, '');
  const headings = plain.match(/^ {0,3}#{1,6}\s/gm)?.length ?? 0;
  const points = plain.match(/^\s*(?:[-*+]|\d+[.)])\s/gm)?.length ?? 0;
  const facts = [headings ? count(headings, 'heading') : '', points ? count(points, 'point') : ''].filter(Boolean).join(', ');
  return {
    kind: 'markdown',
    // A preview must not load a picture from the web.
    text: text.slice(0, PEEK_MARKDOWN).replace(/!\[([^\]]*)\]\([^)]*\)/g, '$1'),
    says: isWhole ? facts || count(lines, 'line') : 'The start of the text',
  };
}

/** The words and the title of a page, without its markup. */
function pageText(markup: string): { title: string; text: string } {
  const page = new DOMParser().parseFromString(markup, 'text/html');
  page.querySelectorAll('style, script').forEach((node) => node.remove());
  return { title: page.title.trim(), text: (page.body.textContent ?? '').replace(/\n\s*\n+/g, '\n').trim() };
}

async function pdfPeek(blob: Blob): Promise<FilePeek> {
  const doc = await openPdf(await blob.arrayBuffer());
  try {
    const numbers = [1, 2, 3].slice(0, doc.pageCount);
    const pages = await Promise.all(numbers.map((page) => doc.render(page, page === 1 ? 0.9 : 0.5)));
    return { kind: 'pages', pages, says: count(doc.pageCount, 'page') };
  } finally {
    doc.close();
  }
}

/** Read one version of a file for its preview. It fails when the bytes cannot be read. */
export async function readFilePeek({ client, sid, file, at }: {
  client: GatewayClient; sid: string; file: TurnFile; at: number;
}): Promise<FilePeek> {
  const cut = file.versions[at];
  const { name } = file;
  const mime = cut.media_type ?? '';
  const bytes = (entry: IterationAttachment) => client.attachmentBlob(sid, entry.iteration_id, entry.index);
  const isRead = isCodeMedia(mime, name) || isTextMedia(mime, name) || isTableMedia(mime, name) || isSubtitleMedia(mime, name) || isMarkupMedia(mime);
  if (!isRead && !isPdfMedia(mime) && !isZipMedia(mime, name))
    return { kind: 'none', says: `Open the file to read this ${docKindLabel(mime, name)}.` };
  const blob = await bytes(cut);
  if (!blob.size) return { kind: 'none', says: 'Empty file' };
  if (isPdfMedia(mime)) return pdfPeek(blob);
  if (isZipMedia(mime, name)) {
    const files = readZipEntries(await blob.arrayBuffer()).filter((entry) => !entry.directory);
    const size = files.reduce((sum, entry) => sum + entry.size, 0);
    return files.length ? {
      kind: 'files', says: `${count(files.length, 'file')}, ${attachmentBytes(size)} unpacked`,
      files: [...files].sort((a, b) => b.size - a.size).slice(0, 5).map((entry) => ({ name: entry.name, size: entry.size })),
    } : { kind: 'none', says: 'Empty archive' };
  }
  const isWhole = blob.size <= PEEK_BYTES;
  const text = await blob.slice(0, PEEK_BYTES).text();
  const lines = linesOf(text);
  if (!lines.length) return { kind: 'none', says: 'Empty file' };
  if (isMarkupMedia(mime)) {
    const page = pageText(text);
    return { kind: 'lines', language: '', text: linesOf(page.text).slice(0, PEEK_LINES).map(clip).join('\n'), says: page.title || 'Web page' };
  }
  if (isTableMedia(mime, name)) return tablePeek(text, isWhole);
  if (isMarkdownMedia(mime, name)) return markdownPeek(text, lines.length, isWhole);
  if (/\.json$/i.test(name) && isWhole) {
    let value: unknown;
    try { value = JSON.parse(text); } catch { value = null; }
    const peek = jsonPeek(value);
    if (peek) return peek;
  }
  if (!isCodeMedia(mime, name) && isLog(name, lines)) {
    // The end of a log says how it went. The first line of the last part can be half a line.
    return logPeek(isWhole ? lines : linesOf(await blob.slice(-PEEK_BYTES).text()).slice(1), isWhole);
  }
  const previous = file.versions[at + 1];
  if (previous && isWhole) {
    // Without the older version the preview still shows the start of the file.
    const old = await bytes(previous).catch(() => null);
    const change = old && old.size <= PEEK_BYTES ? versionDiff(linesOf(await old.text()), lines, `v${previous.version ?? 1}`) : null;
    if (change) return { kind: 'diff', ...change };
  }
  return {
    kind: 'lines', language: languageOfPath(name) ?? '', text: lines.slice(0, PEEK_LINES).map(clip).join('\n'),
    says: isWhole ? count(lines.length, 'line') : 'The start of the file',
  };
}
