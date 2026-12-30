import { useState, type ComponentProps } from 'react';
import { Button } from '@/components/Button/Button';
import { Example, Row } from '@/design/Example';
import type { BrowserVisit } from '@/lib/browser-history';
import { ClearBrowsingData } from './ClearBrowsingData';

export const group = 'Browser';

type Props = ComponentProps<typeof ClearBrowsingData>;
const minute = 60_000;
const now = Date.now();
const visits: BrowserVisit[] = [5, 40, 600, 9000].map(age => ({ url: 'https://example.org/page-' + age, visitedAt: now - age * minute }));
const failing: Props['call'] = async () => { throw new Error('Close the pages of this Space first.'); };
const views: { label: string; host: Props['host']; call: Props['call'] }[] = [
  { label: 'Mac app', host: 'mac', call: async () => null },
  { label: 'web', host: 'web', call: async () => null },
  { label: 'error', host: 'mac', call: failing },
];

function Panel({ host, call }: Pick<Props, 'host' | 'call'>) {
  const [pages, setPages] = useState(visits);
  // The panel takes the focus when it opens, so it starts closed.
  const [isOpen, setOpen] = useState(false);
  const recent = {
    pages, visit() {}, describe() {},
    remove: (entries: BrowserVisit[]) => setPages(held => held.filter(page => !entries.includes(page))),
  };
  if (!isOpen) return <>
    <Button variant="outline" onClick={() => setOpen(true)}>Clear browsing data</Button>
    <span className="type-ui text-dialog-hint">{pages.length} pages in the history</span>
  </>;
  return (
    <div className="@container flex h-(--layout-dialog-height) w-full overflow-hidden border border-edge">
      <ClearBrowsingData host={host} call={call} recent={recent} close={() => setOpen(false)} />
    </div>
  );
}

export default function ClearBrowsingDataExample() {
  return (
    <Example component="ClearBrowsingData" summary="Deletes history, site data, cache or passwords for a period of time.">
      {views.map(({ label, ...view }) => <Row key={label} label={label}><Panel {...view} /></Row>)}
    </Example>
  );
}
