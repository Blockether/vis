import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { SidebarIcon } from '@/components/Icons/Icons';
import { Example, Row } from '@/design/Example';
import { EmptyPane } from './EmptyPane';

export const group = 'Feedback';

const frame = 'flex h-48 w-full overflow-hidden border border-edge';

export default function EmptyPaneExample() {
  const [isListOpen, setListOpen] = useState(true);
  const toggle = (
    <div className="edge-start flex shrink-0 items-center">
      <Button size="icon" variant="plain" aria-label={isListOpen ? 'Hide sessions' : 'Show sessions'} aria-pressed={isListOpen}
        onClick={() => setListOpen(!isListOpen)}>
        <SidebarIcon className="size-(--icon-action)" />
      </Button>
    </div>
  );
  return (
    <Example component="EmptyPane" summary="The chat column while no session is open.">
      <Row label="with navigation">
        <div className={frame}>
          {isListOpen && <div className="w-24 shrink-0 border-r border-edge p-(--layout-sm) type-ui text-dialog-hint">Sessions</div>}
          <EmptyPane navigation={toggle} />
        </div>
      </Row>
      <Row label="alone"><div className={frame}><EmptyPane navigation={null} /></div></Row>
    </Example>
  );
}
