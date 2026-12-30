import { useRef, useState } from 'react';
import { Button } from '@/components/Button/Button';
import type { PageHandle } from '@/components/DesktopPage/DesktopPage';
import { Example, Row } from '@/design/Example';
import { BrowserFind } from './BrowserFind';

export const group = 'Browser';

const text = 'A session keeps its files. Open the session again to see the files and the log of each step.';

function finder() {
  let last = '';
  let at = 0;
  return async (query: string, backwards: boolean) => {
    const total = query ? text.toLowerCase().split(query.toLowerCase()).length - 1 : 0;
    if (!total) return 'No matches';
    at = query === last ? (at + (backwards ? -1 : 1) + total) % total : 0;
    last = query;
    return at + 1 + '/' + total;
  };
}

const failing = async () => { throw new Error('Open a visible page first.'); };

function Page({ searchFrame, children }: { searchFrame: (text: string, backwards: boolean) => Promise<string>; children: string }) {
  const native = useRef<PageHandle>(null);
  // The bar takes the focus when it opens, so it starts closed.
  const [isOpen, setOpen] = useState(false);
  return (
    <div className="w-full overflow-hidden border border-edge">
      {isOpen && <BrowserFind native={native} searchFrame={searchFrame} close={() => setOpen(false)} />}
      <div className="flex flex-col items-start gap-(--layout-md) p-(--layout-lg) type-ui">
        <p>{children}</p>
        {!isOpen && <Button variant="outline" onClick={() => setOpen(true)}>Find in page</Button>}
      </div>
    </div>
  );
}

export default function BrowserFindExample() {
  const [search] = useState(finder);
  return (
    <Example component="BrowserFind" summary="Finds words in the open page. Enter goes to the next match, Escape closes the bar.">
      <Row label="default"><Page searchFrame={search}>{text}</Page></Row>
      <Row label="error"><Page searchFrame={failing}>This page is not ready. Each search shows the reason.</Page></Row>
    </Example>
  );
}
