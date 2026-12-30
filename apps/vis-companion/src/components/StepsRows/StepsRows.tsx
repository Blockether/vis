import { InlineMarkdown } from '@/components/Markdown/Markdown';
import { TONE_WORD } from '@/lib/view-ink';
import type { ViewStep } from '@/lib/wire.generated';
import { LineMark } from '@/components/ToneMark/ToneMark';
import { EmptyDetail } from '@/components/EmptyDetail/EmptyDetail';

/**
 * Steps on a RAIL. Each mark stands on the first line of its label (`LineMark`).
 * The rail runs from under one mark to the line box of the next, with the same
 * margin at both ends, so every gap on it is equal whether a step has a detail or
 * not. The step in flight, or the one that failed, is the loud one; a step not
 * reached yet steps back.
 */
export function StepsRows({ steps }: { steps: ViewStep[] }) {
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
              <LineMark tone={step.tone} className="size-(--icon-row)" />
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
