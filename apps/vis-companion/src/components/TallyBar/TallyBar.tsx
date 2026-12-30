import { keyed } from '@/lib/keyed';
import { tallySum, visibleTallySegments, type TallyDetail } from '@/lib/view-detail';
import { BAR_INK, MARK_INK } from '@/lib/view-ink';

/** The track includes work that has not started. */
export function TallyBar({ segments, total }: TallyDetail) {
  const counts = visibleTallySegments(segments);
  const sum = tallySum(segments);
  const remainder = (total ?? sum) - sum;
  const filled = counts.filter(({ count }) => count > 0);
  const columns = [
    ...filled.map(({ count }) => `minmax(1px, ${count}fr)`),
    ...(remainder > 0 ? [`minmax(0px, ${remainder}fr)`] : []),
  ];
  return (
    <span data-view-tally className="block min-w-0 space-y-(--layout-compact) face-app">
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
      <span className="flex min-w-0 flex-wrap items-baseline gap-x-(--layout-md) gap-y-(--layout-xs) type-caption text-dialog-hint figures-table">
        {total !== undefined && <span className="text-code-result">{sum} / {total}</span>}
        {keyed(counts, (part) => part.label).map(({ item: { label, count, tone }, key }) => (
          <span key={key} className="min-w-0 [overflow-wrap:anywhere]">
            <span className={MARK_INK[tone]}>{count}</span> {label}
          </span>
        ))}
      </span>
    </span>
  );
}
