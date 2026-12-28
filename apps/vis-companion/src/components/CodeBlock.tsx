import { Fragment, memo } from 'react';
import { CopyButton } from '@/components/ui/copy-button';
import { applyMarks, extractMarks } from '../lib/highlight-marks';
import { keyed } from '../lib/keyed';
import { CODE_DEFAULT_CLASS, highlightSegments, type SyntaxSegment } from '../lib/syntax';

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
      className={`${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} relative overflow-hidden bg-code ${frameless ? '' : 'border border-edge-strong'}`}
      data-code-block=""
      aria-label="Unified diff"
    >
      {!frameless && (
        <div data-code-copy className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} absolute right-(--layout-md) top-(--layout-compact) z-10 box-content flex h-[1lh] items-center bg-code py-(--layout-pixel)`}>
          <CopyButton className="[&_svg]:size-(--vis-icon-mark)" value={value} label="Copy code" />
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

// Split a flat segment stream into per-line segment arrays, preserving the
// class of tokens (e.g. block comments) that span multiple newlines.
//
// Adjacent segments that ask for the SAME class are merged as they land.
// Prism hands back long runs of them — the plain text either side of every
// token, and every token whose children all fall back to the default — and one
// element per run instead of one per piece is worth tens of thousands of spans
// in a transcript of tool output: measured 68,450 spans in a six-turn session,
// 34,282 of them carrying nothing but the default colour.
function segmentsToLines(segments: SyntaxSegment[]): SyntaxSegment[][] {
  const lines: SyntaxSegment[][] = [[]];
  const push = (text: string, className: string): void => {
    if (!text) return;
    const line = lines[lines.length - 1];
    const last = line[line.length - 1];
    if (last && last.className === className) last.text += text;
    else line.push({ text, className });
  };
  for (const segment of segments) {
    const parts = segment.text.split('\n');
    parts.forEach((part, index) => {
      if (index > 0) lines.push([]);
      push(part, segment.className);
    });
  }
  return lines;
}

const GUTTER_LINE = /^(\s*\d+) {2}(.*)$/;
const GUTTER_DIVIDER = /^(\s*\u{22ef})\s*$/u;

// `cat` bodies arrive as a numbered gutter (` 12 <code>`) fenced with the
// file language. Feeding those line numbers to Prism poisons the grammar, so
// peel the gutter off, highlight the code, and restore the gutter uncolored —
// exactly what the TUI does.
function splitGutter(value: string): { gutters: string[]; code: string } | null {
  const rawLines = value.split('\n');
  const gutters: string[] = [];
  const codeLines: string[] = [];
  let numbered = 0;
  for (const line of rawLines) {
    const match = GUTTER_LINE.exec(line);
    if (match) {
      numbered += 1;
      gutters.push(match[1]);
      codeLines.push(match[2]);
      continue;
    }
    const divider = GUTTER_DIVIDER.exec(line);
    if (divider) {
      gutters.push(divider[1]);
      codeLines.push('');
      continue;
    }
    if (line === '') {
      gutters.push('');
      codeLines.push('');
      continue;
    }
    return null;
  }
  if (numbered < 2) return null;
  return { gutters, code: codeLines.join('\n') };
}

/** The range on each of its lines, without the indent. */
function rangesByLine(source: string, [from, to]: [number, number]): [number, number][] {
  return [...source.slice(from, to).matchAll(/\S.*/g)].map((part) => [from + part.index, from + part.index + part[0].length]);
}

function codeLines(value: string, language: string, startLine?: number, lineMarks?: number[], failed?: [number, number]) {
  const hasLineDetail = startLine !== undefined || Boolean(lineMarks?.length);
  const gutter = hasLineDetail ? null : splitGutter(value);
  const marks = extractMarks(gutter ? gutter.code : value);
  const source = marks.text;
  const segments = applyMarks(highlightSegments(source, language), marks.ranges);
  const lines = segmentsToLines(failed ? applyMarks(segments, rangesByLine(source, failed), 'bg-err-surface') : segments);
  const lineWidth = startLine === undefined ? 0 : String(startLine + lines.length - 1).length;
  const marked = lineMarks?.length ? new Set(lineMarks) : undefined;
  const lineAt = (offset: number) => (startLine ?? 1) + source.slice(0, offset).split('\n').length - 1;
  const failedLines = failed && { first: lineAt(failed[0]), last: lineAt(failed[1]) };
  return { hasLineDetail, gutter, source, lines, lineWidth, marked, failedLines };
}

// memo: during a live stream the turn re-renders every ~150 ms flush; memoized
// leaves make every UNCHANGED block bail out instead of re-running Prism /
// ReactMarkdown over the whole accumulated body (that main-thread churn is
// what made typing during streaming lag).
export const SyntaxCodeBlock = memo(function SyntaxCodeBlock({
  value,
  language,
  compact,
  copyValue,
  bare = false,
  frameless = false,
  padded = true,
  startLine,
  lineMarks,
  failed,
  failure,
}: {
  value: string;
  language: string;
  compact: boolean;
  copyValue?: string;
  /** Drop this block's own frame + margin so a parent can own the chrome. */
  bare?: boolean;
  /** Keep the spacing but drop the frame: an enclosing card already draws one. */
  frameless?: boolean;
  /** Omit vertical code padding when the enclosing band owns its spacing. */
  padded?: boolean;
  startLine?: number;
  lineMarks?: number[];
  /** The characters of `value` that failed. Only they get a background. */
  failed?: [from: number, to: number];
  /** The error of `failed`. It stands at the right of its last line, or below when it does not fit. */
  failure?: string;
}) {
  const { hasLineDetail, gutter, source, lines, lineWidth, marked, failedLines } =
    codeLines(value, language, startLine, lineMarks, failed);

  return (
    <div
      data-code-block={bare ? undefined : ''}
      data-view-code={hasLineDetail || undefined}
      className={`relative overflow-hidden ${bare ? '' : `${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} ${frameless ? '' : 'border border-edge-strong bg-code'}`}`}
    >
      {/* An enclosing card (a tool result) owns ONE copy control for the whole
          body, so a frameless block does not add a second, third, … chip. */}
      {!frameless && (
        <div data-code-copy className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} absolute right-(--layout-md) top-(--layout-compact) z-10 box-content flex h-[1lh] items-center bg-code`}>
          <CopyButton className="[&_svg]:size-(--vis-icon-mark)" value={copyValue ?? source} label="Copy code" />
        </div>
      )}
      {/* Long lines wrap instead of scrolling sideways. Reported: scrolling a session with long
          code blocks was slow and painted white boxes. Each sideways scroller is its own compositor
          layer, and WebKit draws it only once it enters the screen. */}
      <pre
        className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} ${!padded ? '' : !frameless ? 'py-(--layout-compact)' : compact ? 'py-(--layout-sm)' : 'py-(--layout-control)'} m-0 max-w-full text-left face-app text-code-foreground`}
        role={frameless ? 'group' : 'region'}
        aria-label={language ? `${language} code` : 'Code'}
        tabIndex={0}
      >
        <code className="block [tab-size:2]">
          {lines.map((segments, index) => {
            const number = (startLine ?? 1) + index;
            const hasLineMark = marked?.has(number) ?? false;
            const isMarked = hasLineMark || Boolean(failedLines && number >= failedLines.first && number <= failedLines.last);
            const note = number === failedLines?.last ? failure : undefined;
            return (
              <div
                key={number}
                data-code-mark={isMarked ? number : undefined}
                className={`flex whitespace-pre-wrap ${frameless && !padded ? 'pr-(--layout-md)' : frameless ? 'px-(--layout-md)' : 'px-(--layout-md) first:pr-(--layout-panel)'}${hasLineMark ? ' bg-err-surface' : ''}`}
              >
                {startLine !== undefined && (
                  <span
                    data-code-number
                    aria-hidden="true"
                    className={`mr-(--layout-sm) shrink-0 select-none border-r pr-(--layout-sm) text-right figures-table ${isMarked ? 'border-err-edge text-err' : 'border-edge text-code-duration'}`}
                    style={{ width: `calc(${lineWidth}ch + 0.5rem + 1px)` }}
                  >
                    {number}
                  </span>
                )}
                {gutter && (
                  <span
                    className="mr-(--layout-md) shrink-0 select-none text-right text-code-duration"
                    aria-hidden="true"
                  >
                    {gutter.gutters[index] ?? ''}
                  </span>
                )}
                <span className={note ? 'flex min-w-0 flex-1 flex-wrap gap-x-(--layout-md)' : 'contents'}>
                <span className="min-w-0 [overflow-wrap:anywhere]">
                  {segments.length === 0
                    ? ' '
                    : segments.map((segment, segmentIndex) =>
                        // A default-coloured run inherits the `<pre>`'s own class:
                        // wrapping it in a span buys nothing and costs a box to
                        // style, lay out, and paint on every scroll frame.
                        segment.className === CODE_DEFAULT_CLASS ? (
                          <Fragment key={segmentIndex}>{segment.text}</Fragment>
                        ) : (
                          <span className={segment.className} key={segmentIndex}>
                            {segment.text}
                          </span>
                        ),
                      )}
                </span>
                {note && (
                  <span data-code-note className={`min-w-0 text-code-error-result [overflow-wrap:anywhere]${note.includes('\n') ? ' basis-full' : ''}`}>
                    {note}
                  </span>
                )}
                </span>
              </div>
            );
          })}
        </code>
      </pre>
    </div>
  );
});
