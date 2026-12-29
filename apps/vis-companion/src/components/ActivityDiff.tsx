import type { ActivityEvidence } from '@/lib/wire.generated';
import { keyed } from '../lib/keyed';

function diffLineInk(kind: Extract<ActivityEvidence, { kind: 'diff' }>['lines'][number]['kind']): string {
  if (kind === 'addition') return 'bg-code-ok text-code-success';
  if (kind === 'deletion') return 'bg-code-err text-code-error';
  if (kind === 'header' || kind === 'hunk') return 'text-code-syntax-keyword';
  return 'text-code-foreground';
}

function diffLineMarker(kind: Extract<ActivityEvidence, { kind: 'diff' }>['lines'][number]['kind']): string {
  if (kind === 'addition') return '+';
  if (kind === 'deletion') return '-';
  return ' ';
}

/** The patch a step left, in the transcript's own diff ink. */
export function ActivityDiff({ diff }: { diff: Extract<ActivityEvidence, { kind: 'diff' }> }) {
  return (
    <div
      className="max-w-full overflow-x-auto overscroll-x-contain bg-code py-(--layout-xs) face-app type-trace-caption"
      aria-label="Unified diff"
    >
      <div className="w-max min-w-full">
        {keyed(diff.lines.filter((line) => !line.is_redacted), (line) => `${line.kind}:${line.text}`)
          .map(({ item: line, key }) => (
            <span
              key={key}
              className={`flex w-max min-w-full whitespace-pre px-(--layout-sm) py-(--layout-pixel) ${diffLineInk(line.kind)}`}
            >
              <span className="w-3 shrink-0 select-none text-center" aria-hidden="true">
                {diffLineMarker(line.kind)}
              </span>
              <span className="pr-(--layout-md)">{line.text || ' '}</span>
            </span>
          ))}
      </div>
    </div>
  );
}
