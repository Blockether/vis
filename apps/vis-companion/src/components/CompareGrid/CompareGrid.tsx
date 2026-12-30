import { keyed } from '@/lib/keyed';
import { Fragment } from 'react';
import { CODE_DEFAULT_CLASS, highlightSegments } from '@/lib/syntax';
import type { ViewCompareRow, ViewTone } from '@/lib/wire.generated';

const COMPARE_TINT: Partial<Record<ViewTone, string>> = {
  ok: 'bg-ok/10',
  warn: 'bg-warn-surface',
  error: 'bg-err-surface',
};

export function CompareGrid({ rows }: { rows: ViewCompareRow[] }) {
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
