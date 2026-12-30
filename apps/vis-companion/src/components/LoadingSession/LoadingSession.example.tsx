import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { LoadingSession, SessionArriving } from './LoadingSession';

export const group = 'Feedback';

// The veil takes more than half of the window. This frame shows its middle.
const frame = 'flex h-24 w-full items-center justify-center overflow-hidden border border-edge bg-ink';

export default function LoadingSessionExample() {
  const [ready, setReady] = useState(3);
  const [isArriving, setArriving] = useState(false);
  return (
    <Example component="LoadingSession" summary="The place of a session while its turns load.">
      <Row label="loading"><div className={frame}><LoadingSession /></div></Row>
      <Row label="preparing">
        <div className={frame}><LoadingSession ready={ready} total={12} /></div>
        <Button onClick={() => setReady(ready % 12 + 1)}>Next turn</Button>
      </Row>
      <Row label="whole pane">
        <Button aria-expanded={isArriving} onClick={() => setArriving(!isArriving)}>{isArriving ? 'Close pane' : 'Open pane'}</Button>
        <span className="type-ui text-dialog-hint">A reload shows after ten seconds.</span>
        {isArriving && <div className="h-[70dvh] w-full overflow-hidden border border-edge"><SessionArriving /></div>}
      </Row>
    </Example>
  );
}
