import { useState, type ComponentProps } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import { BrowserTools } from './BrowserTools';

export const group = 'Browser';

type Inspect = ComponentProps<typeof BrowserTools>['inspect'];

const inspect: Inspect = async kind => {
  switch (kind) {
    case 'snapshot': return '[e1] heading Monthly report\n[e2] link Overview\n[e3] textbox Search\n[e4] button Download';
    case 'console': return JSON.stringify({ errors: 1, unhandledRejections: 0, entries: [{ kind: 'error', atMs: 420, line: 18, column: 7 }] });
    case 'network.list': return JSON.stringify([
      { status: 200, type: 'script', extension: 'js', durationMs: 34, transferBytes: 18_204 },
      { status: 404, type: 'img', extension: 'png', durationMs: 12, transferBytes: 310 },
    ]);
    case 'trace.analyze': return JSON.stringify({
      elapsedMs: 5200, clicks: 3, inputs: 12, resources: 24, transferBytes: 90_112, slowestResourceMs: 340, failedRequests: 1,
    });
    case 'heap.snapshot': return JSON.stringify({ elements: 842, frames: 1, usedJSHeapSize: 9_437_184 });
    case 'trace.start': return 'Recording. Use the page, then stop.';
    case 'trace.stop': return '';
  }
};
const failing: Inspect = async () => { throw new Error('Open a visible page first.'); };

function Page({ inspect }: { inspect: Inspect }) {
  const [isOpen, setOpen] = useState(true);
  return (
    <div className="flex h-80 w-full flex-col overflow-hidden border border-edge">
      <div className="flex min-h-0 flex-1 items-center justify-center type-ui text-dialog-hint">
        {isOpen ? 'Page' : <Button variant="outline" onClick={() => setOpen(true)}>Page diagnostics</Button>}
      </div>
      {isOpen && <BrowserTools inspect={inspect} onClose={() => setOpen(false)} />}
    </div>
  );
}

export default function BrowserToolsExample() {
  return (
    <Example component="BrowserTools" summary="Diagnostics of the open page, in a dock below it.">
      <Row label="default"><Page inspect={inspect} /></Row>
      <Row label="error"><Page inspect={failing} /></Row>
    </Example>
  );
}
