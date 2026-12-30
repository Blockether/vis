import { useState } from 'react';
import { DialogHeader, DialogPaneHeader } from '@/components/Dialog/Dialog';
import { Example, Row } from '@/design/Example';
import { APP_LOG } from '@/test-data/app-log';
import { AppBandMenu } from './AppBandMenu';

export const group = 'Feedback';

const frame = 'w-full min-w-0 border border-edge-strong';

export default function AppBandMenuExample() {
  const [isOpen, setOpen] = useState(false);
  const [isFull, setFull] = useState(false);
  return (
    <Example component="AppBandMenu" summary="The menu of an app. It opens the log and counts its errors.">
      <Row label="in a transcript">
        <div className={frame}>
          <DialogHeader title="Sales report" actions={<AppBandMenu variant="band" log={APP_LOG} title="Sales report" isLogOpen={isOpen}
            onToggleLog={() => setOpen(!isOpen)} onFullScreen={() => setFull(!isFull)} />} />
        </div>
      </Row>
      <Row label="in a pane">
        <div className={frame}>
          <DialogPaneHeader title="Release check" actions={<AppBandMenu variant="outline" log={APP_LOG} title="Release check" isLogOpen={isOpen}
            onToggleLog={() => setOpen(!isOpen)} onFullScreen={() => setFull(!isFull)} />} />
        </div>
      </Row>
      <Row label="last choice"><span className="type-ui text-dialog-hint">{isOpen ? 'Log open' : 'Log closed'}, {isFull ? 'full screen' : 'in its frame'}</span></Row>
    </Example>
  );
}
