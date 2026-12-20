// @vitest-environment jsdom
import { cleanup, render, screen } from '@testing-library/react';
import userEvent from '@testing-library/user-event';
import { renderToStaticMarkup } from 'react-dom/server';
import { afterEach, describe, expect, it } from 'vitest';
import { DataTable } from './DataTable';
import {
  clampPage,
  csvNumber,
  isNumericColumn,
  pageCount,
  pageRange,
  pageRows,
  parseCsv,
  parseTableBlock,
  sortRows,
  toCsv,
  type TableRow,
} from './table-data';

/** The block `attach` emits for a CSV artifact: five header lines, then the payload. */
const fence = [
  '[Table: fleet.csv 3 rows × 3 cols, 64 B]',
  'fleet.csv',
  'text/csv',
  '3x3',
  '64 B',
  'name,qty,note',
  'ada,9,first',
  'yak,10,second',
  'zed,120,third',
].join('\n');

afterEach(cleanup);

const rows = (cells: string[][]): TableRow[] => cells.map((c, key) => ({ key, cells: c }));

/** Visible text of a rendered chunk: tags out, entities back. */
const text = (html: string) =>
  html
    .replace(/<[^>]+>/g, ' ')
    .replace(/&quot;/g, '"')
    .replace(/&#x27;/g, "'")
    .replace(/&gt;/g, '>')
    .replace(/&lt;/g, '<')
    .replace(/&amp;/g, '&');

describe('vis-table fence', () => {
  it('splits the five header lines from the CSV payload', () => {
    const artifact = parseTableBlock(fence);
    expect(artifact.summary).toBe('[Table: fleet.csv 3 rows × 3 cols, 64 B]');
    expect(artifact.name).toBe('fleet.csv');
    expect(artifact.mime).toBe('text/csv');
    expect(artifact.cols).toBe(3);
    expect(artifact.rows).toBe(3);
    expect(artifact.sizeLabel).toBe('64 B');
    expect(artifact.csv.split('\n')[0]).toBe('name,qty,note');
    expect(artifact.csv).toContain('zed,120,third');
  });

  it('survives a body that carries no header at all', () => {
    const artifact = parseTableBlock('');
    expect(artifact.cols).toBeNull();
    expect(artifact.csv).toBe('');
  });
});

describe('CSV parsing', () => {
  it.each([
    [
      'quoted commas, escaped quotes and embedded newlines',
      'name,note\n"Doe, Jane","say ""hi""\nagain"\n',
      [['name', 'note'], ['Doe, Jane', 'say "hi"\nagain']],
    ],
    ['ragged rows', 'a,b,c\n1\n', [['a', 'b', 'c'], ['1', '', '']]],
    ['CRLF and a trailing newline', 'a,b\r\n1,2\r\n', [['a', 'b'], ['1', '2']]],
    [
      'semicolons in a UTF-8 export',
      '\ufefflp;stanowisko;firma\r\n1;Koordynator;EOL Energia\r\n',
      [['lp', 'stanowisko', 'firma'], ['1', 'Koordynator', 'EOL Energia']],
    ],
  ])('parses CSV with %s', (_case, input, expected) => {
    expect(parseCsv(input)).toEqual(expected);
  });
});

describe('numbers', () => {
  it.each([
    ['1,234.5', 1234.5],
    [' $12 ', 12],
    ['45%', 45],
    ['-3', -3],
    ['abc', null],
    ['', null],
  ])('reads the numeric value of %j', (value, expected) => {
    expect(csvNumber(value)).toBe(expected);
  });

  it.each([
    [[['9'], ['10'], ['']], true],
    [[['9'], ['n/a']], false],
    [[[''], ['']], false],
  ])('classifies the numeric column %j', (cells, expected) => {
    expect(isNumericColumn(cells, 0)).toBe(expected);
  });
});

describe('sorting', () => {
  const data = rows([
    ['ada', '9', 'first'],
    ['yak', '10', 'second'],
    ['zed', '120', 'third'],
  ]);
  it('sorts a numeric column by magnitude, not lexicographically', () => {
    expect(sortRows(data, 1, 'asc').map((r) => r.cells[1])).toEqual(['9', '10', '120']);
    expect(sortRows(data, 1, 'desc').map((r) => r.cells[1])).toEqual(['120', '10', '9']);
  });

  it('sorts a text column case-insensitively and sinks blanks', () => {
    const mixed = rows([['Beta'], ['alpha'], ['']]);
    expect(sortRows(mixed, 0, 'asc').map((r) => r.cells[0])).toEqual(['alpha', 'Beta', '']);
    expect(sortRows(mixed, 0, 'desc').map((r) => r.cells[0])).toEqual(['Beta', 'alpha', '']);
  });

  it('round-trips selected rows back to quoted CSV', () => {
    expect(
      toCsv([
        ['a', 'b'],
        ['x,1', 'say "hi"'],
      ]),
    ).toBe('a,b\n"x,1","say ""hi"""');
  });
});

describe('paging', () => {
  const many = rows(Array.from({ length: 60 }, (_, i) => [String(i)]));

  it.each([
    [60, 3],
    [50, 2],
    [0, 1],
  ])('counts pages for %i rows', (count, expected) => {
    expect(pageCount(count, 25)).toBe(expected);
  });

  it.each([
    [9, 2],
    [-4, 0],
  ])('clamps page %i to the available range', (page, expected) => {
    expect(clampPage(page, 60, 25)).toBe(expected);
  });

  it('slices exactly one page, the last one short', () => {
    expect(pageRows(many, 0, 25).map((r) => r.cells[0])[0]).toBe('0');
    expect(pageRows(many, 0, 25).length).toBe(25);
    expect(pageRows(many, 1, 25).map((r) => r.cells[0])[0]).toBe('25');
    expect(pageRows(many, 2, 25).length).toBe(10);
  });

  it.each([
    [60, 0, { first: 1, last: 25 }],
    [60, 2, { first: 51, last: 60 }],
    [0, 0, { first: 0, last: 0 }],
  ])('reports a 1-based inclusive range for %i rows on page index %i', (count, page, expected) => {
    expect(pageRange(count, page, 25)).toEqual(expected);
  });
});

describe('DataTable', () => {
  const html = renderToStaticMarkup(<DataTable body={fence} compact />);

  it('is ONE tab stop, not one per row', () => {
    expect((html.match(/tabindex="0"/g) ?? []).length).toBe(1);
  });

  it('shows a blank cell as NULL, not as an empty string', () => {
    const gaps = renderToStaticMarkup(
      <DataTable
        body={[
          '[Table: gaps.csv 1 rows × 2 cols, 12 B]',
          'gaps.csv',
          'text/csv',
          '2x1',
          '12 B',
          'a,b',
          '1,',
        ].join('\n')}
        compact
      />,
    );
    expect(text(gaps)).toContain('NULL');
  });

  it('pages a long sheet: 25 rows, a page counter and working arrows', () => {
    const long = [
      '[Table: events.csv 60 rows × 2 cols, 1 KB]',
      'events.csv',
      'text/csv',
      '2x60',
      '1 KB',
      'n,label',
      ...Array.from({ length: 60 }, (_, i) => `${i},row-${i}`),
    ].join('\n');
    const paged = renderToStaticMarkup(<DataTable body={long} compact />);
    expect((paged.match(/<tr/g) ?? []).length).toBe(26);
    expect(text(paged)).toContain('1–25 of 60');
    expect(text(paged)).toContain('Page 1/3');
    expect(paged).toContain('aria-label="Next page"');
    expect(paged).toContain('aria-label="Rows per page of events.csv"');
    expect(text(paged)).toContain('row-24');
    expect(text(paged)).not.toContain('row-25');
  });

  it('changes page size through the shared picker and returns to the first page', async () => {
    const body = [
      '[Table: events.csv 60 rows × 2 cols, 1 KB]',
      'events.csv',
      'text/csv',
      '2x60',
      '1 KB',
      'n,label',
      ...Array.from({ length: 60 }, (_, index) => `${index},row-${index}`),
    ].join('\n');
    render(<DataTable body={body} compact />);
    await userEvent.click(screen.getByRole('button', { name: 'Next page' }));
    expect(screen.getByText('26–50 of 60')).toBeVisible();
    const picker = screen.getByRole('combobox', { name: 'Rows per page of events.csv' });
    await userEvent.click(picker);
    await userEvent.click(screen.getByRole('option', { name: '50' }));
    expect(picker).toHaveTextContent('50');
    expect(screen.getByText('1–50 of 60')).toBeVisible();
    expect(screen.getByRole('button', { name: 'Previous page' })).toBeDisabled();
    await userEvent.click(picker);
    await userEvent.click(screen.getByRole('option', { name: 'Fit' }));
    expect(picker).toHaveTextContent('Fit');
  });
});
