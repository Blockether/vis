import { Fragment, memo } from 'react';
import { CopyButton } from '@/components/CopyButton/CopyButton';
import { applyMarks, extractMarks } from '@/lib/highlight-marks';
import { CODE_DEFAULT_CLASS, highlightSegments, type SyntaxSegment } from '@/lib/syntax';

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
      className={`relative overflow-x-clip ${bare ? '' : `${compact ? 'my-(--layout-sm)' : 'my-(--layout-md)'} ${frameless ? '' : 'border border-edge-strong bg-code'}`}`}
    >
      {/* An enclosing card (a tool result) owns ONE copy control for the whole
          body, so a frameless block does not add a second, third, … chip. */}
      {!frameless && (
        <div data-code-copy className={`${compact ? 'type-trace-caption' : 'type-trace-detail'} absolute right-(--layout-md) top-(--layout-compact) z-10 box-content flex h-[1lh] items-center bg-code`}>
          <CopyButton className="[&_svg]:size-(--icon-mark)" value={copyValue ?? source} label="Copy code" />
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
