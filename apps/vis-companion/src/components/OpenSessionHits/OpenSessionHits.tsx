import type { TranscriptHit } from '@/lib/transcript-hit';
import type { useOpenSessionHits } from './use-open-session-hits';
import { Marked, SearchHeading, SearchResultRow } from '@/components/SearchResultRows/SearchResultRows';
import { Button } from '@/components/Button/Button';
import { Text } from '@/components/Text/Text';

export function OpenSessionHits({
  hits, needle, activeKey, onOpen,
}: {
  hits: ReturnType<typeof useOpenSessionHits>;
  needle: string;
  activeKey: string | null;
  onOpen: (target: TranscriptHit) => void;
}) {
  const { shown, note, total, remaining, showAll, targetAt } = hits;
  if (!needle) return null;
  return (
    <section aria-label="This session">
      <SearchHeading label="This session" notes={total > 0 ? [String(total)] : []} />
      {note ? (
        <Text as="p" variant="description" aria-live="polite" className="px-(--layout-gutter) pb-(--layout-sm) pointer-fine:pl-(--layout-nested)">
          {note}
        </Text>
      ) : (
        <ol>
          {shown.map((hit, index) => (
            <li key={`${hit.turn_id}-${hit.side}-${hit.part ?? ''}-${hit.occurrence}`}>
              <SearchResultRow
                title={<Marked text={hit.snippet} snippet needle={needle} />}
                resultKey={`hit-${index}`}
                isActive={activeKey === `hit-${index}`}
                author={hit.side === 'request' ? 'You' : hit.side === 'thinking' ? 'Vis thinking' : 'Vis'}
                onPress={() => onOpen(targetAt(index))}
              />
            </li>
          ))}
        </ol>
      )}
      {remaining > 0 && (
        <div className="px-(--layout-gutter) pb-(--layout-xs) pointer-fine:pl-(--layout-nested)">
          <Button variant="plain" className="min-h-11 type-detail text-dialog-hint hover:text-dialog-foreground pointer-fine:min-h-7" onClick={showAll}>
            Show {remaining} more
          </Button>
        </div>
      )}
    </section>
  );
}
