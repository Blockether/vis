/**
 * The rows of a unified diff, with a stable anchor on every changed or context
 * line. An anchor is `{path, side, line}`: a removed line answers its old line
 * number, an added or context line its new line number. A thread names that
 * anchor, so it stays on its line when the client reloads.
 */

import type { ViewAnchor } from './wire.generated';

export type AppDiffLineKind = 'add' | 'remove' | 'context';

export interface AppDiffLine {
  kind: AppDiffLineKind;
  /** The line without its `+`, `-` or space mark. */
  text: string;
  old_line?: number;
  new_line?: number;
  anchor: ViewAnchor;
}

export interface AppDiffHunk {
  header: string;
  lines: AppDiffLine[];
}

export interface AppDiffFile {
  /** The path a thread names: the new path, or the old path of a deleted file. */
  path: string;
  old_path?: string;
  new_path?: string;
  /** The patch says only that the bytes differ, so the file has no lines to count. */
  binary?: true;
  hunks: AppDiffHunk[];
}

const HUNK = /^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@/;

/** A path out of a `---`/`+++` header: no `a/` or `b/` prefix, `undefined` for `/dev/null`. */
function headerPath(rest: string): string | undefined {
  let name = rest.split('\t')[0].trim();
  if (name.startsWith('"') && name.endsWith('"') && name.length >= 2) {
    name = name.slice(1, -1);
  }
  if (name === '/dev/null' || name === '') return undefined;
  return name.replace(/^[ab]\//, '');
}

/** The two paths of a `diff --git a/x b/y` line, when they can be read. */
function gitPaths(line: string): { old_path?: string; new_path?: string } {
  const match = /^diff --git a\/(.+) b\/(.+)$/.exec(line);
  return match ? { old_path: match[1], new_path: match[2] } : {};
}

/** The files of a unified diff. Text that is no diff gives no files. */
export function parseUnifiedDiff(patch: string): AppDiffFile[] {
  const files: AppDiffFile[] = [];
  const state: {
    file: AppDiffFile | null;
    hunk: AppDiffHunk | null;
    old: number;
    new: number;
  } = {
    file: null,
    hunk: null,
    old: 0,
    new: 0,
  };
  const start = (paths: { old_path?: string; new_path?: string }): AppDiffFile => {
    const file: AppDiffFile = {
      path: paths.new_path ?? paths.old_path ?? '',
      ...(paths.old_path ? { old_path: paths.old_path } : {}),
      ...(paths.new_path ? { new_path: paths.new_path } : {}),
      hunks: [],
    };
    files.push(file);
    state.file = file;
    state.hunk = null;
    return file;
  };
  const rename = (file: AppDiffFile, side: 'old_path' | 'new_path', path: string | undefined) => {
    if (path) file[side] = path;
    else delete file[side];
    file.path = file.new_path ?? file.old_path ?? file.path;
  };
  for (const raw of patch.split('\n')) {
    const line = raw.endsWith('\r') ? raw.slice(0, -1) : raw;
    if (line.startsWith('diff --git ')) {
      start(gitPaths(line));
      continue;
    }
    if (state.file && line.startsWith('new file mode ')) delete state.file.old_path;
    if (state.file && line.startsWith('deleted file mode ')) delete state.file.new_path;
    if (state.file && state.hunk === null && (line.startsWith('Binary files ') || line === 'GIT binary patch')) {
      state.file.binary = true;
    }
    if (state.file && line.startsWith('rename from ')) state.file.old_path = line.slice(12);
    if (state.file && line.startsWith('rename to ')) {
      state.file.new_path = line.slice(10);
      state.file.path = line.slice(10);
    }
    if (line.startsWith('--- ') && state.hunk === null) {
      const file = state.file && state.file.hunks.length === 0 ? state.file : start({});
      rename(file, 'old_path', headerPath(line.slice(4)));
      continue;
    }
    if (line.startsWith('+++ ') && state.hunk === null && state.file) {
      rename(state.file, 'new_path', headerPath(line.slice(4)));
      continue;
    }
    const opened = HUNK.exec(line);
    if (opened) {
      const file = state.file ?? start({});
      state.old = Number(opened[1]);
      state.new = Number(opened[2]);
      state.hunk = { header: line, lines: [] };
      file.hunks.push(state.hunk);
      continue;
    }
    const { file, hunk } = state;
    if (!file || !hunk) continue;
    const mark = line[0];
    if (mark === '+') {
      hunk.lines.push({
        kind: 'add',
        text: line.slice(1),
        new_line: state.new,
        anchor: { path: file.path, side: 'new', line: state.new },
      });
      state.new += 1;
    } else if (mark === '-') {
      hunk.lines.push({
        kind: 'remove',
        text: line.slice(1),
        old_line: state.old,
        anchor: { path: file.path, side: 'old', line: state.old },
      });
      state.old += 1;
    } else if (mark === ' ') {
      hunk.lines.push({
        kind: 'context',
        text: line.slice(1),
        old_line: state.old,
        new_line: state.new,
        anchor: { path: file.path, side: 'new', line: state.new },
      });
      state.old += 1;
      state.new += 1;
    } else if (mark !== '\\') {
      // Any other line ends the hunk; a following header starts the next file.
      state.hunk = null;
    }
  }
  return files.filter((file) => file.hunks.length > 0 || file.path !== '');
}

/** A stable text key of an anchor. */
export function anchorKey(anchor: ViewAnchor): string {
  return `${anchor.side}:${anchor.line}:${anchor.path}`;
}

/** True when two anchors name the same lines. */
export function sameAnchor(a: ViewAnchor | undefined, b: ViewAnchor | undefined): boolean {
  return Boolean(a && b && anchorKey(a) === anchorKey(b) && anchorKey(startOf(a)) === anchorKey(startOf(b)));
}

/** The first line of an anchor, on its own side: `start_side` and `start_line`, or the line itself. */
export function startOf(anchor: ViewAnchor): ViewAnchor {
  return { path: anchor.path, side: anchor.start_side ?? anchor.side, line: anchor.start_line ?? anchor.line };
}

/**
 * The position of each line in its file, from top to bottom, by `anchorKey`. A
 * context line has one position for its old and its new number. A range of lines
 * holds the rows between its two ends, as in GitHub and `@pierre/diffs`, so it can
 * start on a removed line and end on an added line.
 */
export function lineOrders(files: AppDiffFile[]): ReadonlyMap<string, number> {
  const orders = new Map<string, number>();
  for (const file of files) {
    let at = 0;
    for (const hunk of file.hunks) {
      for (const line of hunk.lines) {
        orders.set(anchorKey(line.anchor), at);
        if (line.kind === 'context' && line.old_line !== undefined) {
          orders.set(anchorKey({ ...line.anchor, side: 'old', line: line.old_line }), at);
        }
        at += 1;
      }
    }
  }
  return orders;
}

/** True when the row of `line` is between the two ends of `range`. */
export function inSpan(range: ViewAnchor | null, line: ViewAnchor, orders: ReadonlyMap<string, number>): boolean {
  if (!range || range.path !== line.path) return false;
  const at = orders.get(anchorKey(line));
  const first = orders.get(anchorKey(startOf(range)));
  const last = orders.get(anchorKey(range));
  if (at === undefined || first === undefined || last === undefined) return anchorKey(range) === anchorKey(line);
  return first <= at && at <= last;
}

/** The anchor over the rows from `pivot` to `line`. It ends on the lower row; one row is one line. */
export function anchorRange(pivot: ViewAnchor, line: ViewAnchor, orders: ReadonlyMap<string, number>): ViewAnchor {
  const from = orders.get(anchorKey(pivot));
  const to = orders.get(anchorKey(line));
  if (pivot.path !== line.path || from === undefined || to === undefined || from === to) return line;
  const [top, bottom] = from < to ? [pivot, line] : [line, pivot];
  return {
    path: line.path,
    side: bottom.side,
    ...(top.side !== bottom.side ? { start_side: top.side } : {}),
    start_line: top.line,
    line: bottom.line,
  };
}

/** The lines of an anchor as text: `line 4`, `lines 2–4`, or `lines -97 to +96` across the sides. */
export function anchorLines(anchor: ViewAnchor): string {
  if (anchor.start_line === undefined) return `line ${anchor.line}`;
  const start = startOf(anchor);
  if (start.side === anchor.side) return `lines ${start.line}–${anchor.line}`;
  const marked = (end: ViewAnchor) => `${end.side === 'old' ? '-' : '+'}${end.line}`;
  return `lines ${marked(start)} to ${marked(anchor)}`;
}

/** The line ranges of a hunk header: `@@ -12,7 +12,9 @@`. A missing count is 1. */
export function hunkRange(header: string): { old_start: number; old_count: number } | null {
  const match = /^@@ -(\d+)(?:,(\d+))? \+\d+(?:,\d+)? @@/.exec(header);
  if (!match) return null;
  return {
    old_start: Number(match[1]),
    old_count: match[2] === undefined ? 1 : Number(match[2]),
  };
}

/**
 * How many unchanged lines the diff leaves out before hunk `at`: above the first
 * hunk, or between a hunk and the one before it. `null` when a header cannot be read.
 */
export function hiddenLinesBefore(hunks: readonly AppDiffHunk[], at: number): number | null {
  const range = hunkRange(hunks[at]?.header ?? '');
  if (!range) return null;
  if (at === 0) return Math.max(0, range.old_start - 1);
  const before = hunkRange(hunks[at - 1].header);
  if (!before) return null;
  return Math.max(0, range.old_start - (before.old_start + before.old_count));
}

/** The added and removed lines of one file. */
export function fileStat(file: AppDiffFile): {
  additions: number;
  deletions: number;
} {
  let additions = 0;
  let deletions = 0;
  for (const hunk of file.hunks)
    for (const line of hunk.lines) {
      if (line.kind === 'add') additions += 1;
      else if (line.kind === 'remove') deletions += 1;
    }
  return { additions, deletions };
}

/** What happened to a file: its header says it is new, gone, moved or changed. */
export function fileChange(file: AppDiffFile): 'added' | 'deleted' | 'renamed' | 'modified' {
  if (file.new_path && !file.old_path) return 'added';
  if (file.old_path && !file.new_path) return 'deleted';
  if (file.old_path && file.new_path && file.old_path !== file.new_path) return 'renamed';
  return 'modified';
}

/** A part of a changed line; `isChanged` parts get the word tint. */
export interface DiffSpan {
  text: string;
  isChanged: boolean;
}

const WORD = /\w+|\s+|[^\w\s]/g;

/** The parts of `text` before, inside and after the token range `[from, to)`. */
function spans(tokens: string[], from: number, to: number): DiffSpan[] {
  return [
    { text: tokens.slice(0, from).join(''), isChanged: false },
    { text: tokens.slice(from, to).join(''), isChanged: true },
    { text: tokens.slice(to).join(''), isChanged: false },
  ].filter((part) => part.text !== '');
}

/**
 * The changed words of a removed line and the added line that replaces it: what
 * lies between their common first and last words. `null` when the lines share
 * no first or last word, because then the whole row is the change.
 */
export function changedWords(before: string, after: string): { old: DiffSpan[]; new: DiffSpan[] } | null {
  const a = before.match(WORD) ?? [];
  const b = after.match(WORD) ?? [];
  let start = 0;
  while (start < a.length && start < b.length && a[start] === b[start]) start += 1;
  let end = 0;
  while (end < a.length - start && end < b.length - start && a[a.length - 1 - end] === b[b.length - 1 - end])
    end += 1;
  if (start === 0 && end === 0) return null;
  if (start + end === a.length && start + end === b.length) return null;
  return {
    old: spans(a, start, a.length - end),
    new: spans(b, start, b.length - end),
  };
}

/**
 * The word parts of each changed line of a hunk, by anchor key. A block of
 * removed lines followed by added lines pairs them in order; a line without a
 * partner has no parts.
 */
export function hunkWordSpans(lines: readonly AppDiffLine[]): Map<string, DiffSpan[]> {
  const parts = new Map<string, DiffSpan[]>();
  let at = 0;
  while (at < lines.length) {
    if (lines[at].kind !== 'remove') {
      at += 1;
      continue;
    }
    const removed: AppDiffLine[] = [];
    while (at < lines.length && lines[at].kind === 'remove') removed.push(lines[at++]);
    const added: AppDiffLine[] = [];
    while (at < lines.length && lines[at].kind === 'add') added.push(lines[at++]);
    for (let pair = 0; pair < Math.min(removed.length, added.length); pair += 1) {
      const words = changedWords(removed[pair].text, added[pair].text);
      if (!words) continue;
      parts.set(anchorKey(removed[pair].anchor), words.old);
      parts.set(anchorKey(added[pair].anchor), words.new);
    }
  }
  return parts;
}

/** One row of the split view: the old line on the left, the new one on the right. */
export interface SplitRow {
  old?: AppDiffLine;
  new?: AppDiffLine;
}

/**
 * The rows of a hunk side by side. A context line is on both
 * sides. A block of removed lines and the added lines after it share rows in
 * order; the longer block leaves the other side empty.
 */
export function splitRows(lines: readonly AppDiffLine[]): SplitRow[] {
  const rows: SplitRow[] = [];
  let at = 0;
  while (at < lines.length) {
    const line = lines[at];
    if (line.kind === 'context') {
      rows.push({ old: line, new: line });
      at += 1;
      continue;
    }
    const removed: AppDiffLine[] = [];
    while (at < lines.length && lines[at].kind === 'remove') removed.push(lines[at++]);
    const added: AppDiffLine[] = [];
    while (at < lines.length && lines[at].kind === 'add') added.push(lines[at++]);
    for (let row = 0; row < Math.max(removed.length, added.length); row += 1) {
      rows.push({
        ...(removed[row] ? { old: removed[row] } : {}),
        ...(added[row] ? { new: added[row] } : {}),
      });
    }
  }
  return rows;
}

/** One row of the file tree: a folder, or a file with its change and counts. */
export type FileTreeRow =
  | { kind: 'folder'; key: string; name: string; depth: number }
  | {
      kind: 'file';
      key: string;
      name: string;
      depth: number;
      file: AppDiffFile;
    };

interface TreeFolder {
  folders: Map<string, TreeFolder>;
  files: AppDiffFile[];
}

/**
 * The files of a diff as a tree, folders first and each level sorted by name. A
 * folder that holds only one folder joins it into one row (`src / lib`).
 */
export function fileTree(
  files: readonly AppDiffFile[],
  collapsed: ReadonlySet<string> = new Set(),
): FileTreeRow[] {
  const root: TreeFolder = { folders: new Map(), files: [] };
  for (const file of files) {
    const parts = file.path.split('/');
    let folder = root;
    for (const part of parts.slice(0, -1)) {
      const next = folder.folders.get(part) ?? {
        folders: new Map(),
        files: [],
      };
      folder.folders.set(part, next);
      folder = next;
    }
    folder.files.push(file);
  }
  const rows: FileTreeRow[] = [];
  const walk = (folder: TreeFolder, depth: number, prefix: string) => {
    for (const name of [...folder.folders.keys()].sort()) {
      let inner = folder.folders.get(name) as TreeFolder;
      let label = name;
      let path = `${prefix}${name}/`;
      while (inner.files.length === 0 && inner.folders.size === 1) {
        const [[child, next]] = [...inner.folders];
        label = `${label} / ${child}`;
        path = `${path}${child}/`;
        inner = next;
      }
      rows.push({ kind: 'folder', key: path, name: label, depth });
      if (!collapsed.has(path)) walk(inner, depth + 1, path);
    }
    for (const file of [...folder.files].sort((a, b) => a.path.localeCompare(b.path))) {
      rows.push({
        kind: 'file',
        key: file.path,
        name: file.path.split('/').pop() ?? file.path,
        depth,
        file,
      });
    }
  };
  walk(root, 0, '');
  return rows;
}

/** What a diff node shows, worked out once for each patch. */
export interface DiffShape {
  files: AppDiffFile[];
  /** The changed words of each paired line, by anchor key. */
  words: Map<string, DiffSpan[]>;
  /** The digits of the widest line number of each file, by path. */
  digits: Map<string, number>;
  /** The columns of the longest line of each file, by path. A split side takes this width in every hunk. */
  columns: Map<string, number>;
  /** The added and removed lines of all files. */
  total: { additions: number; deletions: number };
  /** The anchor keys of the lines that the diff shows. */
  shown: Set<string>;
}

/**
 * The files, word tints, number and code widths and totals of a patch. A new thread
 * does not change them, so a node parses its patch again only when the patch changes.
 */
export function diffShape(patch: string): DiffShape {
  const files = parseUnifiedDiff(patch);
  const words = new Map<string, DiffSpan[]>();
  const digits = new Map<string, number>();
  const columns = new Map<string, number>();
  const shown = new Set<string>();
  const total = { additions: 0, deletions: 0 };
  for (const file of files) {
    let widest = 1;
    let longest = 0;
    for (const hunk of file.hunks) {
      for (const [key, parts] of hunkWordSpans(hunk.lines)) words.set(key, parts);
      for (const line of hunk.lines) {
        shown.add(anchorKey(line.anchor));
        if (line.kind === 'context' && line.old_line !== undefined) {
          shown.add(anchorKey({ ...line.anchor, side: 'old', line: line.old_line }));
        }
        widest = Math.max(widest, line.old_line ?? 0, line.new_line ?? 0);
        longest = Math.max(longest, textColumns(line.text));
      }
    }
    digits.set(file.path, String(widest).length);
    columns.set(file.path, longest);
    const stat = fileStat(file);
    total.additions += stat.additions;
    total.deletions += stat.deletions;
  }
  return { files, words, digits, columns, total, shown };
}

/** The threads without an anchor or on a line that the diff does not show. */
export function strayThreads<T extends { anchor?: ViewAnchor }>(shape: DiffShape, threads: readonly T[]): T[] {
  return threads.filter((thread) => !thread.anchor || !shape.shown.has(anchorKey(thread.anchor)));
}

/** The columns of `text` in a monospace font, with a tab stop each 8 columns, as CSS `tab-size` sets by default. */
export function textColumns(text: string): number {
  let at = 0;
  for (const char of text) at = char === '\t' ? at + 8 - (at % 8) : at + 1;
  return at;
}

/**
 * The lines of `text` in a code cell of `columns` columns, as CSS `white-space: pre-wrap` and
 * `overflow-wrap: anywhere` break it: at a space, and inside a word only when it fills a line.
 */
export function wrappedLines(text: string, columns: number): number {
  let lines = 1;
  let at = 0;
  for (const [, word, space] of text.matchAll(/([^ \t]*)([ \t]*)/g)) {
    if (!word && !space) continue;
    if (at > 0 && at + word.length > columns) {
      lines++;
      at = 0;
    }
    at += word.length;
    while (at > columns) {
      lines++;
      at -= columns;
    }
    for (const char of space) at = char === '\t' ? at + 8 - (at % 8) : at + 1;
    // Spaces at the end of a line hang outside it.
    at = Math.min(at, columns);
  }
  return lines;
}

/** Test paths follow common directory and filename conventions, not substrings. */
function isTestPath(path: string): boolean {
  return /(^|\/)(__tests__|tests?|specs?)(\/|$)|[._-](test|spec)([._-]|$)|(^|\/)test_[^/]+$|(^|\/)conftest\.py$/i.test(
    path,
  );
}

/** Ignore whitespace-only pairs without changing either side's line numbers. */
function withoutWhitespace(lines: readonly AppDiffLine[]): AppDiffLine[] {
  return splitRows(lines).flatMap((row) => {
    if (
      row.old &&
      row.new &&
      row.old.kind === 'remove' &&
      row.new.kind === 'add' &&
      row.old.text.replace(/\s/g, '') === row.new.text.replace(/\s/g, '')
    ) {
      return [{ ...row.new, kind: 'context' as const, old_line: row.old.old_line }];
    }
    if (row.new?.kind === 'context') return [row.new];
    return [row.old, row.new].filter((line): line is AppDiffLine => Boolean(line));
  });
}

/** Display filters keep the source patch and all comment anchors intact. */
export function filterDiffFiles(
  files: readonly AppDiffFile[],
  hideTests: boolean,
  hideWhitespace: boolean,
): AppDiffFile[] {
  return files
    .filter((file) => !hideTests || !isTestPath(file.path))
    .flatMap((file) => {
      if (!hideWhitespace || !file.hunks.length) return [file];
      const hunks = file.hunks.map((hunk) => ({ ...hunk, lines: withoutWhitespace(hunk.lines) }));
      if (!hunks.some((hunk) => hunk.lines.some((line) => line.kind !== 'context'))) return [];
      return [{ ...file, hunks }];
    });
}

export interface DiffSearchOptions {
  caseSensitive?: boolean;
  wholeWord?: boolean;
  regex?: boolean;
}

export interface DiffSearchMatch {
  line: AppDiffLine;
  start: number;
  end: number;
}

/** Find every occurrence in render order, including files that are folded. */
export function findDiffMatches(
  files: readonly AppDiffFile[],
  query: string,
  options: DiffSearchOptions = {},
): DiffSearchMatch[] {
  if (!query) return [];
  let pattern: RegExp;
  try {
    const source = options.regex ? query : query.replace(/[.*+?^${}()|[\]\\]/g, '\\$&');
    pattern = new RegExp(
      options.wholeWord ? `\\b(?:${source})\\b` : source,
      options.caseSensitive ? 'g' : 'gi',
    );
  } catch {
    return [];
  }
  return files.flatMap((file) =>
    file.hunks.flatMap((hunk) =>
      hunk.lines.flatMap((line) =>
        Array.from(line.text.matchAll(pattern), (match) => ({
          line,
          start: match.index!,
          end: match.index! + match[0].length,
        })),
      ),
    ),
  );
}
