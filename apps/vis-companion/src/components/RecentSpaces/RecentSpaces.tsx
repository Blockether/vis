import { useId, useState } from 'react';
import { CollapsibleContent, CollapsibleTrigger } from '@/components/Collapsible';
import { Button } from '@/components/Button';

export type SpaceEntry = {
  id: string;
  name: string;
  kind: 'Private' | 'Shared';
  unread: boolean;
  activeAt: number;
};

type LinkProps = { space: SpaceEntry; onOpen: (id: string) => void };
type ListProps = { spaces: SpaceEntry[]; onOpen: (id: string) => void };

export function SpaceShortcut({ space, onOpen }: LinkProps) {
  return (
    <Button variant="link" aria-label={`Open ${space.name} from session`} onClick={() => onOpen(space.id)}>
      <bdi className="truncate">{space.name}</bdi>
    </Button>
  );
}

function SpaceRow({ space, onOpen }: LinkProps) {
  const status = useId();
  return (
    <li>
      <Button
        variant="plain"
        className="flex min-h-(--layout-touch-target) w-full items-center gap-(--layout-gap) text-left hover:text-accent-ink"
        aria-label={`${space.kind} Space ${space.name}`}
        aria-describedby={space.unread ? status : undefined}
        onClick={() => onOpen(space.id)}
      >
        <bdi className="min-w-0 flex-1 truncate">{space.name}</bdi>
        <span className="text-muted type-control-caption">{space.kind}</span>
        {space.unread && <span id={status} className="text-accent-ink type-control-caption">Unread</span>}
      </Button>
    </li>
  );
}

export function RecentSpaces({ spaces, onOpen }: ListProps) {
  const [expanded, setExpanded] = useState(true);
  const [all, setAll] = useState(false);
  const list = useId();
  if (!spaces.length) return null;
  const latest = [...spaces].sort((a, b) => b.activeAt - a.activeAt);
  const visible = all ? latest : latest.slice(0, 2);
  return (
    <section aria-label="Recent spaces">
      <CollapsibleTrigger open={expanded} aria-controls={list} onOpenChange={setExpanded} className="emphasis-strong text-white">
        Spaces
      </CollapsibleTrigger>
      <CollapsibleContent id={list} open={expanded}>
        <ul>
          {visible.map(space => <SpaceRow key={space.id} space={space} onOpen={onOpen} />)}
        </ul>
        {spaces.length > 2 && (
          <Button variant="meta" className="px-0 pointer-coarse:min-h-(--layout-touch-target)" onClick={() => setAll(!all)}>{all ? 'Show less' : 'Show all'}</Button>
        )}
      </CollapsibleContent>
    </section>
  );
}
