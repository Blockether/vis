import { memo } from 'react';
import { CopyButton } from '@/components/CopyButton/CopyButton';
import { keyed } from '@/lib/keyed';

type DiffLineKind = 'add' | 'del' | 'ctx';

type DiffLine =
  | { kind: 'meta'; text: string }
  | {
      kind: DiffLineKind;
      beforeLine: number | null;
      afterLine: number | null;
      marker: '+' | '-' | ' ';
      text: string;
    };

function unifiedDiff(value: string): DiffLine[] {
  const rows: DiffLine[] = [];
  let beforeLine: number | null = null;
  let afterLine: number | null = null;

  for (const line of value.split('\n')) {
    const hunk = /^@@ -(\d+)(?:,\d+)? \+(\d+)(?:,\d+)? @@/.exec(line);
    if (hunk) {
      beforeLine = Number(hunk[1]);
      afterLine = Number(hunk[2]);
      rows.push({ kind: 'meta', text: line });
    } else if (line.startsWith('---') || line.startsWith('+++')) {
      rows.push({ kind: 'meta', text: line });
    } else if (line.startsWith('-')) {
      rows.push({
        kind: 'del',
        beforeLine,
        afterLine: null,
        marker: '-',
        text: line.slice(1),
      });
      beforeLine = beforeLine === null ? null : beforeLine + 1;
    } else if (line.startsWith('+')) {
      rows.push({
        kind: 'add',
        beforeLine: null,
        afterLine,
        marker: '+',
        text: line.slice(1),
      });
      afterLine = afterLine === null ? null : afterLine + 1;
    } else if (line.startsWith(' ')) {
      rows.push({
        kind: 'ctx',
        beforeLine,
        afterLine,
        marker: ' ',
        text: line.slice(1),
      });
      beforeLine = beforeLine === null ? null : beforeLine + 1;
      afterLine = afterLine === null ? null : afterLine + 1;
    } else {
      rows.push({ kind: 'meta', text: line });
    }
  }

  return rows;
}

function diffLineClass(kind: DiffLineKind): string {
  if (kind === 'add') return 'bg-code-ok text-code-success';
  if (kind === 'del') return 'bg-code-err text-code-error';
  return 'bg-code text-code-foreground';
}

// A diff cell NEVER clips its own text: the block's horizontal scroller (below) is
// what reveals a long line, and `overflow-hidden`/`text-ellipsis` here silently ate
// the tail of every wide hunk with nothing left to scroll to.
// Unified diffs spend the narrow companion viewport on ONE content column. The
// two fixed gutters retain both source coordinates without halving every line.
function DiffLineView({
  line,
  className = '',
}: {
  line: Exclude<DiffLine, { kind: 'meta' }>;
  className?: string;
}) {
  const lineNumber = line.kind === 'add' ? line.afterLine : line.beforeLine;
  const label =
    `${line.kind === 'add' ? 'Added' : line.kind === 'del' ? 'Removed' : 'Unchanged'} line ${lineNumber ?? ''}`.trim();

  return (
    <span
      className={`flex w-max min-w-full whitespace-pre py-(--layout-pixel) ${diffLineClass(line.kind)} ${className}`}
      aria-label={label}
    >
      <span className="w-8 shrink-0 select-none pr-(--layout-xs) text-right text-code-duration">
        {line.beforeLine ?? ''}
      </span>
      <span className="w-8 shrink-0 select-none pr-(--layout-xs) text-right text-code-duration">
        {line.afterLine ?? ''}
      </span>
      <span className="w-4 shrink-0 select-none text-center" aria-hidden="true">
        {line.marker}
      </span>
      <span className="pr-(--layout-md)">{line.text || ' '}</span>
    </span>
  );
}

export const DiffBlock = memo(function DiffBlock({
  value,
  compact,
  frameless = false,
}: {
  value: string;
  compact: boolean;
  frameless?: boolean;
}) {
  const rows = unifiedDiff(value);
  return (
    <div
      className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} relative overflow-x-clip bg-code ${frameless ? '' : 'border border-edge-strong'}`}
      data-code-block=""
      aria-label="Unified diff"
    >
      {!frameless && (
        <div data-code-copy className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} absolute right-(--layout-md) top-(--layout-compact) z-10 box-content flex h-[1lh] items-center bg-code py-(--layout-pixel)`}>
          <CopyButton className="[&_svg]:size-(--icon-mark)" value={value} label="Copy code" />
        </div>
      )}
      <div
        className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} max-w-full overflow-x-auto overscroll-x-contain ${frameless ? '' : 'py-(--layout-compact)'} face-code`}
      >
        <div className="w-max min-w-full">
          {keyed(rows, (row) => `${row.kind}:${row.text}`).map(({ item: row, key }, index) => {
            // The copy chip floats over the top-right corner; only the first row keeps
            // its tail clear. Long lines remain available through this block's scroller.
            const clearance = !frameless && index === 0 ? ' pr-(--layout-panel)' : '';
            return row.kind === 'meta' ? (
              <span
                className={`flex w-max min-w-full whitespace-pre px-(--layout-sm) py-(--layout-pixel) text-code-syntax-keyword${clearance}`}
                key={key}
              >
                {row.text || ' '}
              </span>
            ) : (
              <DiffLineView
                line={row}
                className={clearance}
                key={key}
              />
            );
          })}
        </div>
      </div>
    </div>
  );
});
