import { useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example } from '@/design/Example';
import { DesktopPage, type PageHandle } from './DesktopPage';

export const group = 'Browser';

/** The desktop app answers these commands. Here nothing opens. */
const invoke = async () => null;

export default function DesktopPageExample() {
  const page = useRef<PageHandle>(null);
  const [status, setStatus] = useState('');
  async function run(action: () => Promise<unknown> | undefined) {
    try {
      await action();
      setStatus('Done');
    } catch (reason) {
      setStatus(reason instanceof Error ? reason.message : 'The page did not answer.');
    }
  }
  return (
    <Example component="DesktopPage" summary="Holds the place of a web page. Only the desktop app draws the page, above this box.">
      <div className="relative flex h-40 w-full overflow-hidden border border-edge">
        <span className="absolute inset-0 flex items-center justify-center p-(--layout-lg) text-center type-ui text-dialog-hint">
          The desktop app draws the web page here.
        </span>
        <DesktopPage ref={page} session="example" scope="example" invoke={invoke} active url="https://example.org/" userAgent={null}
          scale={1} onPage={() => {}} onError={() => setStatus('This window has no desktop app.')} />
      </div>
      <Button variant="outline" onClick={() => void run(() => page.current?.capture())}>Take a screenshot</Button>
      <Button variant="outline" onClick={() => void run(() => page.current?.perform({ kind: 'print' }))}>Print</Button>
      <span role="status" className="type-ui text-dialog-hint">{status}</span>
    </Example>
  );
}
