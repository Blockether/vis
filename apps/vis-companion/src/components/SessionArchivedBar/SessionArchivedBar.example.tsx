import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { SessionArchivedBar } from './SessionArchivedBar';

export const group = 'Sessions';

const archivedAt = Date.UTC(2026, 10, 24, 9, 30);

export default function SessionArchivedBarExample() {
  const [isArchived, setArchived] = useState(true);
  const [error, setError] = useState<string | null>('The machine did not answer. Try again.');
  return (
    <Example component="SessionArchivedBar" summary="Stands in the place of the composer while a session is archived.">
      <Row label="default">
        {isArchived
          ? <div className="w-full"><SessionArchivedBar archivedAt={archivedAt} isUnarchiving={false} onUnarchive={() => setArchived(false)} /></div>
          : <Button onClick={() => setArchived(true)}>Archive again</Button>}
      </Row>
      <Row label="busy"><div className="w-full"><SessionArchivedBar archivedAt={archivedAt} isUnarchiving onUnarchive={() => {}} /></div></Row>
      <Row label="error">
        <div className="w-full">
          <SessionArchivedBar archivedAt={archivedAt} isUnarchiving={false} error={error} onUnarchive={() => setError(null)} />
        </div>
      </Row>
    </Example>
  );
}
