import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import type { BrowserVisit } from '@/lib/browser-history';
import { BrowserHistory } from './BrowserHistory';

export const group = 'Browser';

const hour = 3_600_000;
const icon = (fill: string) => 'data:image/svg+xml,' + encodeURIComponent(
  '<svg xmlns="http://www.w3.org/2000/svg" viewBox="0 0 16 16"><path fill="' + fill + '" d="M1 1H15V15H1Z"/></svg>');
const now = Date.now();
const visits: BrowserVisit[] = [
  { url: 'https://docs.example.org/guide/start', title: 'Get started', icon: icon('steelblue'), visitedAt: now },
  { url: 'https://docs.example.org/guide/sessions', title: 'Sessions, files and the log of each step in one long title',
    icon: icon('steelblue'), visitedAt: now - hour / 4 },
  { url: 'https://news.example.org/world', title: 'World news', icon: icon('indianred'), visitedAt: now - 24 * hour },
  { url: 'https://example.org/without-title', icon: icon('seagreen'), visitedAt: null },
];

function Panel({ pages: first, height }: { pages: BrowserVisit[]; height: string }) {
  const [pages, setPages] = useState(first);
  const [opened, setOpened] = useState('');
  const [isOpen, setOpen] = useState(true);
  const recent = {
    pages, visit: setOpened, describe() {},
    remove: (entries: BrowserVisit[]) => setPages(held => held.filter(page => !entries.includes(page))),
  };
  return <>
    <div className={'flex w-full overflow-hidden border border-edge ' + height}>
      {isOpen ? <BrowserHistory recent={recent} open={setOpened} close={() => setOpen(false)} />
        : <Button className="m-auto" variant="outline" onClick={() => setOpen(true)}>Show history</Button>}
    </div>
    {opened && <span role="status" className="type-ui text-dialog-hint wrap-anywhere">Opened {opened}</span>}
  </>;
}

export default function BrowserHistoryExample() {
  return (
    <Example component="BrowserHistory" summary="Visited pages by date or by site. Select rows to remove them.">
      <Row label="pages"><Panel pages={visits} height="h-72" /></Row>
      <Row label="empty"><Panel pages={[]} height="h-24" /></Row>
    </Example>
  );
}
