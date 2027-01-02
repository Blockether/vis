import { useState } from 'react';
import { Button } from '@/components/Button';
import { Example } from '@/design/Example';
import { useVariants } from '@/design/useVariants';
import { SessionArchivedBar } from './SessionArchivedBar';

export const group = 'Sessions';

const archivedAt = Date.UTC(2026, 10, 24, 9, 30);

export default function SessionArchivedBarExample() {
  const mode = useVariants('Archived', 'Busy', 'Error');
  const [archived, setArchived] = useState(true);
  return (
    <Example component="SessionArchivedBar" summary="Replaces the composer while a session is archived."
      variants={{ ...mode, onSelect: id => { mode.onSelect(id); setArchived(true); } }}>
      {archived ? (
        <div className="w-full min-w-0">
          <SessionArchivedBar archivedAt={archivedAt} isUnarchiving={mode.selected === 'Busy'}
            error={mode.selected === 'Error' ? 'The machine did not answer. Try again.' : undefined}
            onUnarchive={() => setArchived(false)} />
        </div>
      ) : <Button onClick={() => setArchived(true)}>Archive again</Button>}
    </Example>
  );
}
