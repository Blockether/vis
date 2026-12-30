import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { DialogHeader, DialogPaneHeader } from '@/components/Dialog/Dialog';
import { Text } from '@/components/Text/Text';
import { Example } from '@/design/Example';
import type { ViewLogEntry } from '@/lib/wire.generated';
import { AppBandMenu, AppLogPanel } from './AppLog';

export const group = 'Feedback';

const at = new Date(2027, 0, 12, 14, 3, 7, 42).getTime();
const log: ViewLogEntry[] = [
  { seq: 1, at, level: 'info', source: 'app', message: 'Loaded 240 rows.' },
  { seq: 2, at: at + 180, level: 'debug', source: 'app', message: 'The cache holds the last 7 days.' },
  { seq: 3, at: at + 950, level: 'warn', source: 'host', message: 'The refresh took 2.4 s. The limit is 5 s.' },
  { seq: 4, at: at + 1210, level: 'error', source: 'host', message: 'The callback "refresh" failed.',
    detail: 'TypeError: rows is undefined\n  at refresh (app.ts:41:12)\n  at run (host.ts:88:5)' },
];

/** An app in the transcript, or in a pane beside the chat. */
function AppFrame({ title, isPane = false }: { title: string; isPane?: boolean }) {
  const [isOpen, setOpen] = useState(true);
  const [isFull, setFull] = useState(false);
  const Header = isPane ? DialogPaneHeader : DialogHeader;
  return (
    <div className={`flex w-full min-w-0 flex-col border border-edge-strong ${isPane ? 'h-96' : ''}`}>
      <Header title={title} actions={
        <AppBandMenu variant={isPane ? 'outline' : 'band'} log={log} title={title} isLogOpen={isOpen}
          onToggleLog={() => setOpen(!isOpen)} onFullScreen={() => setFull(!isFull)} />
      } />
      {isOpen && <AppLogPanel log={log} title={title} isPane={isPane} />}
      <div className="flex flex-col items-start gap-(--layout-sm) p-(--layout-gutter)">
        <Text variant="description">{isFull ? 'The app fills the screen.' : 'The app is in its frame.'}</Text>
        {!isOpen && <Button variant="outline" onClick={() => setOpen(true)}>Show log</Button>}
      </div>
    </div>
  );
}

export default function AppLogExample() {
  return (
    <Example component="AppLog" summary="The debug log of an app. The menu of its band opens it and counts the errors.">
      <AppFrame title="Sales report" />
      <AppFrame title="Release check" isPane />
    </Example>
  );
}
