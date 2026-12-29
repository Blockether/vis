import { useEffect, useState } from 'react';
import { Button } from '../../components/ui/button';
import { spaceHistory, type ChatParticipant, type SharedSpace } from '../../lib/identity-chat';
import { useSharedSpaces } from '../../lib/use-shared-spaces';

export function PeopleSpaces({ onOpen }: { onOpen?: () => void }) {
  const { spaces, refresh } = useSharedSpaces();
  return <section aria-label="Shared Spaces" className="grid gap-(--layout-gap)">
    <h2 className="type-navigation-title">Shared Spaces</h2>
    {!spaces ? <output>Loading Shared Spaces…</output> : spaces === 'failed' ? <div className="flex flex-wrap gap-(--layout-gap)">
      <output>Could not load Shared Spaces.</output>
      <Button variant="outline" onClick={refresh}>Retry loading Shared Spaces</Button>
    </div> : spaces.length ? <ul className="grid gap-(--layout-gap)">
      {spaces.map(space => <SpaceRow key={space.id} space={space} onOpen={onOpen} />)}
    </ul> : <p>No Shared Spaces.</p>}
  </section>;
}

function SpaceRow({ space, onOpen }: { space: SharedSpace; onOpen?: () => void }) {
  const [expanded, setExpanded] = useState(false);
  return <li className="grid gap-(--layout-gap)">
    <div className="flex flex-wrap items-center gap-(--layout-gap)">
      <a className="underline" href={`#/space/${encodeURIComponent(space.id)}`} onClick={event => {
        if (!event.metaKey && !event.ctrlKey && !event.altKey && !event.shiftKey) onOpen?.();
      }}><bdi>{space.name}</bdi></a>
      <Button variant="outline" aria-expanded={expanded} aria-label={`Collaborators in ${space.name}`}
        onClick={() => setExpanded(value => !value)}>Collaborators</Button>
    </div>
    {expanded && <Collaborators space={space} />}
  </li>;
}

function Collaborators({ space }: { space: SharedSpace }) {
  const [answer, setAnswer] = useState<{ space: SharedSpace; people: ChatParticipant[] | 'failed' }>();
  const people = answer?.space === space ? answer.people : undefined;
  useEffect(() => {
    const request = new AbortController();
    // Request the authorized audience without fetching a page of messages.
    spaceHistory(space.id, Number.MAX_SAFE_INTEGER, request.signal).then(
      result => { if (!request.signal.aborted) setAnswer({ space, people: result.people.filter(person => !person.mine) }); },
      () => { if (!request.signal.aborted) setAnswer({ space, people: 'failed' }); },
    );
    return () => request.abort();
  }, [space]);
  if (!people) return <output>Loading collaborators…</output>;
  if (people === 'failed') return <output>Could not load collaborators.</output>;
  return people.length ? <ul aria-label="Collaborators">
    {people.map(person => <li key={person.id}><bdi>{person.name}</bdi></li>)}
  </ul> : <p>No other collaborators in this Space.</p>;
}
