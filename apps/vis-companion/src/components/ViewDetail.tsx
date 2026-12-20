import { keyed } from '../lib/keyed';
import { Fragment } from 'react';
import type { LiveBadge, LiveStep, LiveTone } from '../lib/live-view';
import { CODE_DEFAULT_CLASS, highlightSegments } from '../lib/syntax';
import { tallySum, visibleTallySegments, type CodeLines, type CompareRow, type TallyDetail } from '../lib/view-detail';
import { InlineMarkdown, SyntaxCodeBlock } from './ChatContent';
import { BAR_INK, MARK_INK, TONE_WORD } from '../lib/view-ink';
import { LineMark } from './ViewTone';

function EmptyDetail({ children }: { children: string }) {
  return <p className="face-app type-detail slant-aside text-dialog-hint">{children}</p>;
}

/**
 * Steps on a RAIL. Each mark stands on the first line of its label (`LineMark`).
 * The rail runs from under one mark to the line box of the next, with the same
 * margin at both ends, so every gap on it is equal whether a step has a detail or
 * not. The step in flight, or the one that failed, is the loud one; a step not
 * reached yet steps back.
 */
export function StepsRows({ steps }: { steps: LiveStep[] }) {
  if (steps.length === 0) return <EmptyDetail>no steps yet</EmptyDetail>;
  return (
    <ol data-view-steps className="min-w-0 face-app type-copy">
      {steps.map((step, index) => {
        const isLast = index === steps.length - 1;
        const isCurrent = step.tone === 'running' || step.tone === 'error';
        const ink =
          step.tone === 'error'
            ? 'text-err'
            : step.tone === 'idle'
              ? 'text-dialog-hint'
              : 'text-white';
        return (
          <li key={step.id} className="grid grid-cols-[auto_minmax(0,1fr)_auto] gap-x-(--layout-control)">
            <span className="flex flex-col items-center">
              <LineMark tone={step.tone} className="size-3.5" />
              {!isLast && (
                <span aria-hidden="true" className="w-px flex-1 bg-edge-strong" />
              )}
            </span>
            <span className={`min-w-0 ${isLast ? '' : 'pb-(--layout-md)'}`}>
              <span
                className={`block [overflow-wrap:anywhere] ${ink} ${isCurrent ? 'emphasis-strong' : ''}`}
              >
                <InlineMarkdown>{step.label}</InlineMarkdown>
                <span className="sr-only">, {TONE_WORD[step.tone]}</span>
              </span>
              {step.detail && (
                <span className="mt-(--layout-hairline) block type-caption text-dialog-hint [overflow-wrap:anywhere]">
                  <InlineMarkdown>{step.detail}</InlineMarkdown>
                </span>
              )}
            </span>
            <span className="max-w-[16ch] figures-table text-dialog-hint [overflow-wrap:anywhere]">{step.value}</span>
          </li>
        );
      })}
    </ol>
  );
}

/** Short labels side by side (`badge`). The mark says the tone; only a failure colours its word. */
export function BadgeRow({ badges }: { badges: Array<Omit<LiveBadge, 'tone'> & { tone?: LiveTone }> }) {
  if (badges.length === 0) return <EmptyDetail>no badges yet</EmptyDetail>;
  return (
    <ul data-view-badges className="flex min-w-0 flex-wrap gap-(--layout-compact) face-app type-caption">
      {badges.map(({ tone = 'idle', ...badge }) => (
        <li
          key={badge.id}
          data-badge={badge.id}
          className={`inline-flex min-w-0 items-start gap-(--layout-compact) border px-(--layout-sm) py-(--layout-hairline) ${
            tone === 'error' ? 'border-err text-err' : 'border-edge-strong text-white'
          }`}
        >
          {tone !== 'idle' && <LineMark tone={tone} />}
          <span className="min-w-0 [overflow-wrap:anywhere]">
            <InlineMarkdown>{badge.label}</InlineMarkdown>
          </span>
          {tone !== 'idle' && <span className="sr-only">, {TONE_WORD[tone]}</span>}
        </li>
      ))}
    </ul>
  );
}

/**
 * The track shows the whole count, including work that has not started.
 * `inline` drops the count words when the head line already says them.
 */
export function TallyBar({ segments, total, inline = false }: TallyDetail & { inline?: boolean }) {
  const counts = visibleTallySegments(segments);
  const sum = tallySum(segments);
  const remainder = (total ?? sum) - sum;
  const filled = counts.filter(({ count }) => count > 0);
  const columns = [
    ...filled.map(({ count }) => `minmax(1px, ${count}fr)`),
    ...(remainder > 0 ? [`minmax(0px, ${remainder}fr)`] : []),
  ];
  return (
    <span data-view-tally className={inline ? 'flex w-[clamp(4rem,18vw,9rem)] min-w-0 items-center gap-(--layout-gap) self-center' : 'block min-w-0 space-y-(--layout-compact) face-app'}>
      <span
        data-tally-track
        aria-hidden="true"
        className="meter-track grid min-w-0 flex-1 h-1.5 overflow-hidden bg-edge-strong"
        style={{ gridTemplateColumns: columns.join(' ') }}
      >
        {keyed(filled, (part) => part.label).map(({ item: { label, tone }, key }) => (
          <span key={key} data-tally-segment={label} className={BAR_INK[tone]} />
        ))}
        {remainder > 0 && <span data-tally-remainder />}
      </span>
      {(!inline || total !== undefined) && (
        <span className="flex min-w-0 flex-wrap items-baseline gap-x-(--layout-md) gap-y-(--layout-xs) type-caption text-dialog-hint figures-table">
          {total !== undefined && <span className="text-code-result">{sum} / {total}</span>}
          {!inline &&
            keyed(counts, (part) => part.label).map(({ item: { label, count, tone }, key }) => (
              <span key={key} className="min-w-0 [overflow-wrap:anywhere]">
                <span className={MARK_INK[tone]}>{count}</span> {label}
              </span>
            ))}
        </span>
      )}
    </span>
  );
}

const COMPARE_TINT: Partial<Record<LiveTone, string>> = {
  ok: 'bg-ok/10',
  warn: 'bg-warn-surface',
  error: 'bg-err-surface',
};

export function CompareGrid({ rows }: { rows: CompareRow[] }) {
  return (
    <dl data-view-compare className="grid min-w-0 grid-cols-[fit-content(min(30%,6rem))_minmax(0,1fr)] overflow-hidden border border-edge bg-code face-app sm:grid-cols-[fit-content(30%)_minmax(0,1fr)]">
      {keyed(rows, (row) => row.label).map(({ item: { label, text, tone = 'idle', language }, key }) => (
        <div key={key} className="contents">
          <dt className="min-w-0 border-r border-edge px-(--layout-control) py-(--layout-xs) type-caption text-dialog-hint [overflow-wrap:anywhere]">
            {label}
          </dt>
          <dd className={`min-w-0 px-(--layout-control) py-(--layout-xs) type-caption whitespace-pre-wrap text-code-foreground [overflow-wrap:anywhere] ${COMPARE_TINT[tone] ?? ''}`} data-compare-tone={tone}>
            {language ? highlightSegments(text, language).map((token, part) =>
              token.className === CODE_DEFAULT_CLASS ? <Fragment key={part}>{token.text}</Fragment> :
                <span key={part} className={token.className}>{token.text}</span>) : text}
          </dd>
        </div>
      ))}
    </dl>
  );
}

export function NumberedCode({ text, language, start_line, marks }: CodeLines & { text: string; language?: string }) {
  return <SyntaxCodeBlock value={text} language={language ?? 'text'} startLine={start_line} lineMarks={marks} compact bare frameless />;
}
