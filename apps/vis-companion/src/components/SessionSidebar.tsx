import { useState, type ReactNode } from 'react';
import type { GatewayClient } from '../lib/gateway';
import { cn } from '../lib/utils';
import { SidebarTabIcon } from './icons';
import { FileFinder } from './FileFinder';
import { CloseButton } from './ui/button';
import { sessionBarClass } from './SessionHeader';
import { BandActionsContext } from './ui/band-slot';
import { Tabs } from './ui/tabs';

type Props = {
  client: Pick<GatewayClient, 'suggestFiles'>;
  sid: string;
  selected: string;
  onSelect: (id: string) => void;
  onOpen: (path: string) => void;
  onClose: () => void;
  files: ReactNode;
  review: ReactNode;
  processes: ReactNode;
  live: ReactNode;
};

export function SessionSidebar({ client, sid, selected, onSelect, onOpen, onClose, files, review, processes, live }: Props) {
  const [actions, setActions] = useState<HTMLDivElement | null>(null);
  const choices = [{ id: 'files', label: 'Files', icon: <SidebarTabIcon tab="files" /> }];
  if (review) choices.push({ id: 'review', label: 'Review', icon: <SidebarTabIcon tab="review" /> });
  if (processes) choices.push({ id: 'processes', label: 'Processes', icon: <SidebarTabIcon tab="processes" /> });
  if (live) choices.push({ id: 'live', label: 'Live', icon: <SidebarTabIcon tab="live" /> });
  const active = choices.some((item) => item.id === selected) ? selected : 'files';
  return (
    <aside aria-label="Session sidebar" className="relative flex h-full min-h-0 min-w-0 flex-col bg-panel text-fg">
      <Tabs label="Session sidebar" choices={choices} selected={active} onSelect={onSelect}
        className="flex min-h-0 flex-1 flex-col space-y-0"
        bar={{ className: cn(sessionBarClass(), 'min-h-8'), tabClassName: 'px-1.5 gap-1 leading-3.5', actions: (
          <div className="flex shrink-0 items-center gap-1 pr-1">
            <div className="contents" ref={setActions} />
            <CloseButton className="after:size-8" aria-label="Close right sidebar" onClick={onClose} />
          </div>
        ) }}
        panelClassName="flex min-h-0 flex-1 flex-col">
        {active === 'processes' ? processes : active === 'live' ? live : active === 'review' ? <BandActionsContext value={actions}>{review}</BandActionsContext> : (
          <>
            <FileFinder key={sid} client={client} sid={sid} onOpen={onOpen} hasFiles={!!files} />
            {files && <div className="min-h-0 flex-1">{files}</div>}
          </>
        )}
      </Tabs>
    </aside>
  );
}
