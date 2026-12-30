import { memo, useLayoutEffect, useRef, useId, useMemo, useState } from 'react';
import { useFitRows, type ListGeometry } from '@/lib/fit-rows';
import { CheckIcon, SortIcon } from '@/components/Icons/Icons';
import { Button } from '@/components/Button/Button';
import { Select } from '@/components/Select/Select';
import { cn } from '@/lib/utils';
import {
  parseTableBlock, parseCsv, isNumericColumn, type TableRow, sortRows, PAGE_SIZES, pageCount,
  clampPage, pageRows, pageRange, toCsv, tableShape,
} from './table-data';

/** One data row, in px: the unit `Fit` divides the free height by. */
const ROW_H = 26;
/** The sticky head, in px. */
const HEAD_H = 30;
/** The scroller's cap, as a fraction of the viewport — what `Fit` fills. */
const VIEW_FRACTION = 0.6;

/** A CSV is a document: one neutral paper, one typeface, and one ink. */
const SHEET = 'bg-panel';
const HEAD_CELL = 'sticky top-0 z-10 h-[30px] border-b border-edge-strong bg-code p-0 align-middle';
const BODY_CELL = 'h-[26px] border-b border-edge p-0 align-middle';

/** The `│` of the TUI grid: every column but the first carries its own rule. */
const COLUMN_RULE = 'border-l border-edge';

type Sort = { index: number; dir: 'asc' | 'desc' } | null;
type Cell = { row: number; col: number } | null;

/** The `Fit` page of this sheet: what one row costs, and the head above it. */
const SHEET_FIT: ListGeometry = { row: ROW_H, chrome: HEAD_H, fraction: VIEW_FRACTION, min: 4 };

/** Sheet metrics: the `Fit` page size, and whether it really scrolls sideways. */
function useSheet() {
  // The page is the SCREEN's answer (`lib/fit-rows`); this observer is asked one
  // thing only — whether the grid runs off its own box sideways.
  const rows = useFitRows(SHEET_FIT);
  const [overflowX, setOverflowX] = useState(false);
  const ref = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const node = ref.current;
    if (!node) return;
    const measure = () => setOverflowX(node.scrollWidth > node.clientWidth + 1);
    const ro = new ResizeObserver(measure);
    ro.observe(node);
    measure();
    return () => ro.disconnect();
  }, []);
  return [{ rows, overflowX }, ref] as const;
}

function TableHead({ header, aligns, sort, toggleSort, toggleAll, hasSelection }: {
  header: string[];
  aligns: boolean[];
  sort: Sort;
  toggleSort: (index: number) => void;
  toggleAll: () => void;
  hasSelection: boolean;
}) {
  // CSV headers can repeat or be empty.
  const seen = new Map<string, number>();
  const columns = header.map((label) => {
    const occurrence = seen.get(label) ?? 0;
    seen.set(label, occurrence + 1);
    return { label, key: `${label}:${occurrence}` };
  });
  return (
    <thead>
      <tr>
        <th scope="col" className={`${HEAD_CELL} left-0 z-20 border-r border-edge`}>
          <Button
            variant="plain"
            nativeClick
            // The select-all mark aligns with the row numbers.
            className="h-full w-full px-(--layout-sm) text-right type-badge emphasis-strong text-code-foreground"
            tabIndex={-1}
            onClick={toggleAll}
            aria-label={
              hasSelection ? 'Clear selection' : 'Select every row on this page'
            }
          >
            #
          </Button>
        </th>
        {columns.map(({ label: cellLabel, key }, index) => (
          <th
            key={key}
            scope="col"
            aria-sort={
              sort?.index === index
                ? sort.dir === 'asc'
                  ? 'ascending'
                  : 'descending'
                : 'none'
            }
            className={`${HEAD_CELL} ${index > 0 ? COLUMN_RULE : ''} ${aligns[index] ? 'text-right' : 'text-left'}`}
          >
            <Button
              variant="plain"
              nativeClick
              // A sort control keeps its glyph next to the column label.
              onClick={() => toggleSort(index)}
              aria-label={`Sort by ${cellLabel || `column ${index + 1}`}`}
              className={cn('flex h-full w-full max-w-[34ch] items-center gap-(--layout-xs) px-(--layout-sm) type-caption emphasis-heading text-code-foreground', aligns[index] ? 'justify-end' : 'justify-start')}
            >
              <span className="truncate">{cellLabel || ' '}</span>
              <SortIcon
                dir={sort?.index === index ? sort.dir : undefined}
                className={sort?.index === index ? 'size-(--icon-mark)' : 'size-(--icon-mark) opacity-(--inactive-sort-opacity)'}
              />
            </Button>
          </th>
        ))}
      </tr>
    </thead>
  );
}

function TableSummary({ chosen, ordered, header, label, shape, isNameShown, cell, selectedCount }: {
  chosen: TableRow[];
  ordered: TableRow[];
  header: string[];
  label: string;
  shape: string;
  isNameShown: boolean;
  cell: Cell;
  selectedCount: number;
}) {
  const [copied, setCopied] = useState(false);
  const copy = () => {
    const payload = (chosen.length > 0 ? chosen : ordered).map((row) => row.cells);
    void navigator.clipboard?.writeText(toCsv([header, ...payload]));
    setCopied(true);
    setTimeout(() => setCopied(false), 1200);
  };

  const focused =
    cell === null ? null : (ordered.find((row) => row.key === cell.row)?.cells[cell.col] ?? '');

  return (
    <>
      <div className="flex min-h-9 flex-wrap items-center gap-x-(--layout-md) gap-y-(--layout-xs) border-b border-edge-strong bg-panel px-(--layout-gutter) py-(--layout-compact)">
        <span className="flex min-w-0 flex-1 flex-wrap items-baseline gap-x-(--layout-gap)">
          {isNameShown ? <span className="min-w-0 truncate emphasis-heading text-white">{label}</span> : null}
          <span className="shrink-0 text-dialog-hint">{shape}</span>
        </span>
        <span className="shrink-0 text-dialog-hint" aria-live="polite">
          {selectedCount > 0 ? `${selectedCount} selected` : ''}
        </span>
        <Button variant="outline" size="inline" onClick={copy}>
          {copied ? 'Copied' : chosen.length > 0 ? `Copy ${chosen.length} rows` : 'Copy CSV'}
        </Button>
      </div>

      {cell !== null && (
        <div className="flex items-start gap-(--layout-gap) border-b border-edge bg-panel-2 px-(--layout-gutter) py-(--layout-compact)">
          <span className="shrink-0 pt-(--layout-hairline) type-badge text-dialog-hint">
            {`${header[cell.col] ?? ''}, row ${cell.row + 1}`}
          </span>
          <pre className="max-h-20 min-w-0 flex-1 overflow-auto type-caption break-all whitespace-pre-wrap text-code-foreground">
            {focused === '' ? 'NULL' : focused}
          </pre>
          <Button
            variant="outline"
            size="inline"
            onClick={() => void navigator.clipboard?.writeText(focused ?? '')}
          >
            Copy value
          </Button>
        </div>
      )}
    </>
  );
}

export const DataTable = memo(function DataTable({
  body,
  compact,
  frameless = false,
  fill = false,
  isNameShown = true,
}: {
  body: string;
  compact: boolean;
  /** Keep the spacing but drop the frame: an enclosing card already draws one. */
  frameless?: boolean;
  /** Fill the opened artifact's available body; presentation stays one spreadsheet. */
  fill?: boolean;
  /** Name the file in the caption; an owner that already names it passes `false`. */
  isNameShown?: boolean;
}) {
  const artifact = useMemo(() => parseTableBlock(body), [body]);
  const grid = useMemo(() => parseCsv(artifact.csv), [artifact.csv]);
  const header = useMemo(() => grid[0] ?? [], [grid]);
  const rows = useMemo<TableRow[]>(
    () => grid.slice(1).map((cells, index) => ({ key: index, cells })),
    [grid],
  );
  const aligns = useMemo(
    () =>
      header.map((_, index) =>
        isNumericColumn(
          rows.map((r) => r.cells),
          index,
        ),
      ),
    [header, rows],
  );

  const gridId = useId();
  const [sort, setSort] = useState<Sort>(null);
  const [selected, setSelected] = useState<ReadonlySet<number>>(new Set());
  const [cell, setCell] = useState<Cell>(null);
  const [pageSize, setPageSize] = useState<number | 'fit'>(PAGE_SIZES[1]);
  const [page, setPage] = useState(0);
  const [sheet, sheetRef] = useSheet();

  const ordered = useMemo(() => (sort ? sortRows(rows, sort.index, sort.dir) : rows), [rows, sort]);

  const step = pageSize === 'fit' ? sheet.rows : pageSize;
  const pages = pageCount(ordered.length, step);
  const current = clampPage(page, ordered.length, step);
  const shown = useMemo(() => pageRows(ordered, current, step), [ordered, current, step]);
  const range = pageRange(ordered.length, current, step);
  /** A sheet nobody would ever page through must not grow a pager. */
  const paged = ordered.length > PAGE_SIZES[0];

  const chosen = ordered.filter((row) => selected.has(row.key));
  const label = artifact.name || 'table';
  const shape = tableShape(artifact.rows ?? rows.length, artifact.cols ?? header.length, artifact.sizeLabel);
  const cellId = (row: number, col: number) => `${gridId}-c${row}-${col}`;

  /** asc → desc → OFF: the file's own order stays reachable on the third click. */
  const toggleSort = (index: number) => {
    setSort((currentSort) => {
      if (!currentSort || currentSort.index !== index) return { index, dir: 'asc' };
      return currentSort.dir === 'asc' ? { index, dir: 'desc' } : null;
    });
    setPage(0);
  };

  const toggleRow = (key: number) =>
    setSelected((currentSelection) => {
      const next = new Set(currentSelection);
      if (!next.delete(key)) next.add(key);
      return next;
    });

  /** The gutter head is the page's select-all, and the way back out of a selection. */
  const toggleAll = () =>
    setSelected((currentSelection) =>
      currentSelection.size > 0 ? new Set() : new Set(shown.map((row) => row.key)),
    );

  const goPage = (value: number) => setPage(clampPage(value, ordered.length, step));

  const toggleCell = (row: number, col: number) =>
    setCell((currentCell) =>
      currentCell?.row === row && currentCell.col === col ? null : { row, col },
    );

  /** Walk the focused cell; a step past the page edge pulls the page with it. */
  const moveCell = (rowStep: number, colStep: number) => {
    if (header.length === 0 || shown.length === 0) return;
    if (cell === null) {
      setCell({ row: shown[0].key, col: 0 });
      return;
    }
    const col = Math.min(header.length - 1, Math.max(0, cell.col + colStep));
    if (rowStep === 0) {
      setCell({ row: cell.row, col });
      return;
    }
    const at = Math.max(
      0,
      shown.findIndex((row) => row.key === cell.row),
    );
    const next = at + rowStep;
    if (next < 0 || next >= shown.length) {
      const target = clampPage(current + Math.sign(rowStep), ordered.length, step);
      if (target === current) return;
      const landing = pageRows(ordered, target, step);
      setPage(target);
      setCell({ row: (next < 0 ? landing[landing.length - 1] : landing[0]).key, col });
      return;
    }
    setCell({ row: shown[next].key, col });
  };

  /** The TUI has `↑/↓`, `←/→`, `PgUp/PgDn`, `Home/End`; so does this. */
  const onKey = (event: React.KeyboardEvent) => {
    const handled: Record<string, () => void> = {
      PageDown: () => goPage(current + 1),
      PageUp: () => goPage(current - 1),
      Home: () => goPage(0),
      End: () => goPage(pages - 1),
      ArrowDown: () => moveCell(1, 0),
      ArrowUp: () => moveCell(-1, 0),
      ArrowRight: () => moveCell(0, 1),
      ArrowLeft: () => moveCell(0, -1),
      ' ': () => cell && toggleRow(cell.row),
      Enter: () => cell && toggleRow(cell.row),
      Escape: () => setCell(null),
    };
    const act = handled[event.key];
    if (!act) return;
    event.preventDefault();
    act();
  };

  return (
    <div
      className={`${fill ? 'h-full w-full' : `${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} w-fit max-w-full`} flex max-h-full min-h-0 flex-col overflow-hidden face-app type-caption text-code-foreground [-webkit-text-size-adjust:none] [text-size-adjust:none] ${SHEET} ${frameless ? '' : 'border border-edge-strong'}`}
    >
      <TableSummary {...{ chosen, ordered, header, label, shape, isNameShown, cell }} selectedCount={selected.size} />

      {paged && (
        <div className="flex flex-wrap items-center gap-(--layout-gap) border-b border-edge bg-panel px-(--layout-sm) py-(--layout-xs)">
          <label className="flex shrink-0 items-center gap-(--layout-xs) type-detail text-code-foreground">
            Rows
            <Select
              value={String(pageSize)}
              aria-label={`Rows per page of ${label}`}
              onValueChange={(value) => {
                setPageSize(value === 'fit' ? 'fit' : Number(value));
                setPage(0);
              }}
              options={[
                { value: 'fit', label: 'Fit' },
                ...PAGE_SIZES.map((size) => ({ value: String(size), label: String(size) })),
              ]}
            />
          </label>
          <span className="flex-1 whitespace-nowrap type-detail text-code-foreground">
            {`${range.first}–${range.last} of ${ordered.length}`}
          </span>
          <span className="hidden shrink-0 type-badge text-muted sm:inline">PgUp/PgDn</span>
          <span className="ml-auto flex shrink-0 items-center gap-(--layout-gap)">
            <Button
              variant="outline"
              size="sm"
              onClick={() => goPage(current - 1)}
              disabled={current === 0}
              aria-label="Previous page"
            >
              Prev
            </Button>
            <span className="shrink-0 type-detail figures-table text-code-foreground">{`Page ${current + 1}/${pages}`}</span>
            <Button
              variant="outline"
              size="sm"
              onClick={() => goPage(current + 1)}
              disabled={current >= pages - 1}
              aria-label="Next page"
            >
              Next
            </Button>
          </span>
        </div>
      )}

      <div className="relative flex min-h-0 flex-1">
        <div
          ref={sheetRef}
          className={`${fill ? 'h-full' : 'max-h-[60vh]'} min-h-0 min-w-0 flex-1 touch-pan-x touch-pan-y overflow-auto overscroll-contain`}
        >
          <table
            role="grid"
            tabIndex={0}
            onKeyDown={onKey}
            onClick={(event) => {
              if (!(event.target instanceof Element)) return;
              const target = event.target.closest<HTMLElement>('td[data-cell-row]');
              if (target) toggleCell(Number(target.dataset.cellRow), Number(target.dataset.cellCol));
            }}
            aria-label={label}
            aria-rowcount={ordered.length + 1}
            aria-colcount={header.length + 1}
            aria-activedescendant={cell === null ? undefined : cellId(cell.row, cell.col)}
            className={`w-max min-w-full border-collapse face-app type-caption text-code-foreground focus-visible:outline-(length:--focus-width) focus-visible:outline-accent-edge ${
              frameless ? '' : '[&>tbody>tr:last-child>td]:border-b-0'
            }`}
          >
            <TableHead {...{ header, aligns, sort, toggleSort, toggleAll }} hasSelection={selected.size > 0} />
            <tbody>
              {shown.map((row, offset) => {
                const picked = selected.has(row.key);
                return (
                  <tr
                    key={row.key}
                    aria-selected={picked}
                    aria-rowindex={range.first + offset + 1}
                    className={picked ? 'bg-panel-2' : 'mouse:hover:text-accent-ink'}
                  >
                    <td
                      className={`${BODY_CELL} sticky left-0 z-10 border-r border-edge ${picked ? 'bg-panel-2' : 'bg-panel'}`}
                    >
                      <Button
                        variant="plain"
                        nativeClick
                        // A row number and its selection mark share the same cell.
                        className="flex h-full w-full items-center justify-end px-(--layout-sm) type-badge figures-table text-dialog-hint"
                        tabIndex={-1}
                        aria-pressed={picked}
                        aria-label={`Select row ${range.first + offset}`}
                        onClick={() => toggleRow(row.key)}
                      >
                        {picked ? <CheckIcon className="size-(--icon-action)" /> : range.first + offset}
                      </Button>
                    </td>
                    {header.map((_, index) => {
                      const value = row.cells[index] ?? '';
                      const here = cell?.row === row.key && cell.col === index;
                      return (
                        <td
                          key={index}
                          id={cellId(row.key, index)}
                          data-cell-row={row.key}
                          data-cell-col={index}
                          className={`${BODY_CELL} ${index > 0 ? COLUMN_RULE : ''} ${
                            here ? 'bg-panel-2 ring-2 ring-accent ring-inset' : ''
                          }`}
                        >
                          <span
                            className={`block max-w-[34ch] truncate px-(--layout-sm) whitespace-nowrap ${
                              aligns[index] ? 'text-right figures-table' : 'text-left'
                            }`}
                          >
                            {value === '' ? <span className="text-muted slant-aside">NULL</span> : value}
                          </span>
                        </td>
                      );
                    })}
                  </tr>
                );
              })}
              {ordered.length === 0 && (
                <tr>
                  <td
                    colSpan={Math.max(1, header.length) + 1}
                    className="px-(--layout-sm) py-(--layout-sm) text-center type-caption text-muted"
                  >
                    No rows
                  </td>
                </tr>
              )}
            </tbody>
          </table>
        </div>
        {sheet.overflowX && (
          <div
            aria-hidden
            className="pointer-events-none absolute inset-y-0 right-0 w-6 border-r border-edge bg-gradient-to-l from-panel to-transparent"
          />
        )}
      </div>
    </div>
  );
});
