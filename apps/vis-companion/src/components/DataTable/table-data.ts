// A CSV/TSV artifact is DATA, not a picture. `attach` emits it as a
// ````vis-table` fence and BOTH surfaces paint it as a real grid: the TUI through
// its table widget, the companion through this component. Parsing, paging
// and sorting are pure functions so the behaviour is testable without a DOM,
// exactly like the TUI's primitives.

export type TableArtifact = {
  /** `[Table: fleet.csv 3 rows × 3 cols, 64 B]` — the caption row. */
  summary: string;
  name: string;
  mime: string;
  cols: number | null;
  rows: number | null;
  sizeLabel: string;
  csv: string;
};

/** Parse a `vis-table` fence body: five header lines, then the CSV payload. */
export function parseTableBlock(body: string): TableArtifact {
  const lines = String(body ?? '').split('\n');
  const [summary = '', name = '', mime = '', dims = '', sizeLabel = ''] = lines;
  const [rawCols, rawRows] = dims.split('x');
  const num = (value: string | undefined) => {
    const parsed = Number.parseInt((value ?? '').trim(), 10);
    return Number.isFinite(parsed) ? parsed : null;
  };
  return {
    summary: summary.trim(),
    name: name.trim(),
    mime: mime.trim(),
    cols: num(rawCols),
    rows: num(rawRows),
    sizeLabel: sizeLabel.trim(),
    csv: lines.slice(5).join('\n'),
  };
}

/** Pick the delimiter from the first logical row, ignoring separators inside quotes. */
function csvDelimiter(source: string): ',' | ';' | '\t' {
  const counts = new Map<',' | ';' | '\t', number>([
    [',', 0],
    [';', 0],
    ['\t', 0],
  ]);
  let quoted = false;
  for (let i = 0; i < source.length; i += 1) {
    const c = source[i];
    if (c === '"') {
      if (quoted && source[i + 1] === '"') i += 1;
      else quoted = !quoted;
    } else if (!quoted && c === '\n') {
      break;
    } else if (!quoted && counts.has(c as ',' | ';' | '\t')) {
      const delimiter = c as ',' | ';' | '\t';
      counts.set(delimiter, (counts.get(delimiter) ?? 0) + 1);
    }
  }
  return [...counts].reduce((best, entry) => (entry[1] > best[1] ? entry : best))[0];
}

/**
 * RFC-4180-style parse into row vectors. Comma, semicolon and tab exports are
 * detected from their first logical row; quoted fields, doubled `""` escapes
 * and embedded newlines remain one cell. A UTF-8 BOM is file metadata, not
 * part of the first column name. Every row is padded to the widest one.
 */
export function parseCsv(text: string): string[][] {
  const source = String(text ?? '')
    .replace(/^\ufeff/, '')
    .replace(/\r\n/g, '\n');
  const delimiter = csvDelimiter(source);
  const rows: string[][] = [];
  let row: string[] = [];
  let field = '';
  let quoted = false;
  let started = false;
  for (let i = 0; i < source.length; i += 1) {
    const c = source[i];
    if (quoted) {
      if (c === '"' && source[i + 1] === '"') {
        field += '"';
        i += 1;
      } else if (c === '"') {
        quoted = false;
      } else {
        field += c;
      }
      continue;
    }
    if (c === '"') {
      quoted = true;
      started = true;
    } else if (c === delimiter) {
      row.push(field);
      field = '';
      started = true;
    } else if (c === '\n') {
      row.push(field);
      rows.push(row);
      row = [];
      field = '';
      started = false;
    } else {
      field += c;
      started = true;
    }
  }
  if (started || field.length > 0 || row.length > 0) {
    row.push(field);
    rows.push(row);
  }
  const width = rows.reduce((max, r) => Math.max(max, r.length), 0);
  return rows.map((r) => (r.length === width ? r : [...r, ...Array(width - r.length).fill('')]));
}

/**
 * A cell as a number for sorting/alignment. Thousands separators, a leading
 * currency mark and a trailing `%` are formatting, not text — a `1,234.5` column
 * still sorts numerically. `null` when the cell is not a number.
 */
export function csvNumber(cell: string): number | null {
  const cleaned = String(cell ?? '')
    .trim()
    .replace(/[,_\s%$€£]/g, '');
  if (cleaned === '') return null;
  const value = Number(cleaned);
  return Number.isFinite(value) ? value : null;
}

/** True when every non-blank cell of the DATA rows under `index` reads as a number. */
export function isNumericColumn(rows: string[][], index: number): boolean {
  const values = rows.map((r) => String(r[index] ?? '').trim()).filter((v) => v !== '');
  return values.length > 0 && values.every((v) => csvNumber(v) !== null);
}

export type TableRow = { key: number; cells: string[] };

/**
 * Sort by column `index`. A column whose every non-blank cell parses as a number
 * sorts NUMERICALLY (so 9 comes before 10), any other column case-insensitively;
 * blanks sort last. Stable: rows keep their source order inside a tie.
 */
export function sortRows(rows: TableRow[], index: number, dir: 'asc' | 'desc'): TableRow[] {
  const numeric = isNumericColumn(
    rows.map((r) => r.cells),
    index,
  );
  const sign = dir === 'desc' ? -1 : 1;
  return [...rows].sort((a, b) => {
    const left = String(a.cells[index] ?? '').trim();
    const right = String(b.cells[index] ?? '').trim();
    if (left === '' || right === '') {
      if (left === right) return a.key - b.key;
      return left === '' ? 1 : -1;
    }
    if (numeric) {
      const diff = (csvNumber(left) ?? 0) - (csvNumber(right) ?? 0);
      return diff === 0 ? a.key - b.key : sign * diff;
    }
    const cmp = left.toLowerCase().localeCompare(right.toLowerCase());
    return cmp === 0 ? a.key - b.key : sign * cmp;
  });
}

/** Page sizes the pager offers; the first one is also the threshold that shows it. */
export const PAGE_SIZES = [10, 25, 50, 100] as const;

/** How many pages `total` rows fill — never less than one, so page 1/1 always exists. */
export function pageCount(total: number, size: number): number {
  return Math.max(1, Math.ceil(Math.max(0, total) / Math.max(1, size)));
}

/** Clamp a page index into the pages `total` rows actually have. */
export function clampPage(page: number, total: number, size: number): number {
  return Math.min(Math.max(0, Math.trunc(page)), pageCount(total, size) - 1);
}

/** The rows of one page — the ONLY rows the grid paints. */
export function pageRows<T>(rows: readonly T[], page: number, size: number): T[] {
  const step = Math.max(1, size);
  const start = clampPage(page, rows.length, step) * step;
  return rows.slice(start, start + step);
}

/** `1–25 of 60`, or `0 of 0` for an empty sheet. 1-based, inclusive. */
export function pageRange(
  total: number,
  page: number,
  size: number,
): { first: number; last: number } {
  if (total <= 0) return { first: 0, last: 0 };
  const step = Math.max(1, size);
  const start = clampPage(page, total, step) * step;
  return { first: start + 1, last: Math.min(total, start + step) };
}

/** Render rows back to CSV — what Copy hands to the clipboard. */
export function toCsv(rows: string[][]): string {
  return rows
    .map((row) =>
      row
        .map((cell) => {
          const value = String(cell ?? '');
          return /[",\n]/.test(value) ? `"${value.replace(/"/g, '""')}"` : value;
        })
        .join(','),
    )
    .join('\n');
}

/** The caption's plain phrase: `3 rows, 2 columns, 64 B`. */
export function tableShape(rows: number, cols: number, size: string): string {
  const counted = `${rows} ${rows === 1 ? 'row' : 'rows'}, ${cols} ${cols === 1 ? 'column' : 'columns'}`;
  return size ? `${counted}, ${size}` : counted;
}
