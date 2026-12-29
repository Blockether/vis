import { useState } from 'react';
import type { useBrowserHistory } from '../lib/browser-history';
import { TrashIcon, WebLinkIcon } from './icons';
import { Button, ButtonBase, CloseButton } from './ui/button';
import { Input } from './ui/input';
import { iconSize } from './ui/classes';

export function BrowserHistory({ recent, open, close }: {
  recent: ReturnType<typeof useBrowserHistory>;
  open: (url: string) => void;
  close?: () => void;
}) {
  const [filter, setFilter] = useState('');
  const matches = recent.pages.filter(page => page.toLowerCase().includes(filter.toLowerCase()));
  return (
    <div className="flex min-h-0 flex-col gap-(--layout-sm) overflow-auto edge-start edge-end py-(--layout-md) type-control-detail">
      <div className="flex items-center gap-(--layout-icon-gap)">
        <span className="flex-1 emphasis-heading">{close ? 'History' : 'Recent pages'}</span>
        {!!recent.pages.length && <Button variant="ghost" size="inline" onClick={() => recent.remove()}>Clear history</Button>}
        {close && <CloseButton aria-label="Close history" onClick={close} />}
      </div>
      {close && <Input aria-label="Search history" value={filter} onChange={event => setFilter(event.target.value)} placeholder="Search history" />}
      {!matches.length && <span className="text-dialog-hint">No recent pages</span>}
      {matches.map(page => (
        <div key={page} className="flex items-center gap-(--layout-icon-gap)">
          <ButtonBase type="button" className="flex min-w-0 flex-1 items-center gap-(--layout-sm) py-(--layout-sm) hover:text-accent-ink"
            title={page} onClick={() => open(page)}>
            <WebLinkIcon className={iconSize.row} />
            <span className="truncate">{page}</span>
          </ButtonBase>
          <Button variant="ghost" size="icon" aria-label={'Remove ' + page} title="Remove from history"
            onClick={() => recent.remove(page)}><TrashIcon /></Button>
        </div>
      ))}
    </div>
  );
}
