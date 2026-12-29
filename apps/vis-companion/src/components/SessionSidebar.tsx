import { useLayoutEffect, useRef, useState, type ReactNode, type RefObject } from 'react';
import { EDGE_EASING, EDGE_PARALLAX, EDGE_SETTLE_MS } from '../lib/edge-back';
import type { GatewayClient } from '../lib/gateway';
import { cn } from '../lib/utils';
import { SidebarTabIcon } from './icons';
import { BrowserPanel } from './BrowserPanel';
import { FileFinder } from './FileFinder';
import { CloseButton } from './ui/button';
import { sessionBarClass } from './session-bar';
import { BandActionsContext } from './ui/band-slot';
import { Tabs } from './ui/tabs';

type Props = {
  under?: RefObject<HTMLElement | null>;
  client: Pick<GatewayClient, 'suggestFiles'> & Partial<Pick<GatewayClient, 'base'>>;
  sid: string;
  spaceIds?: readonly string[];
  selected: string;
  onSelect: (id: string) => void;
  onOpen: (path: string) => void;
  onClose: () => void;
  files: ReactNode;
  review: ReactNode;
  processes: ReactNode;
  live: ReactNode;
};

export function SessionSidebar({ under, client, sid, spaceIds, selected, onSelect, onOpen, onClose, files, review, processes, live }: Props) {
  const pane = useRef<HTMLElement>(null);
  useLayoutEffect(() => {
    if (!under || window.matchMedia?.('(prefers-reduced-motion: reduce)').matches) return;
    const timing = { duration: EDGE_SETTLE_MS, easing: EDGE_EASING };
    const slide = pane.current?.animate?.([{ transform: 'translateX(100%)' }, { transform: 'none' }], timing);
    const retreat = under.current?.animate?.([
      { transform: 'none' }, { transform: `translateX(-${EDGE_PARALLAX * 100}%)` },
    ], timing);
    return () => {
      slide?.cancel();
      retreat?.cancel();
    };
  }, [under]);
  const [openedBrowser, setOpenedBrowser] = useState(selected === 'browser');
  const [actions, setActions] = useState<HTMLDivElement | null>(null);
  const choices = [{ id: 'files', label: 'Files', icon: <SidebarTabIcon tab="files" /> }];
  if (review) choices.push({ id: 'review', label: 'Review', icon: <SidebarTabIcon tab="review" /> });
  choices.push({ id: 'browser', label: 'Browser', icon: <SidebarTabIcon tab="browser" /> });
  if (processes) choices.push({ id: 'processes', label: 'Tasks', icon: <SidebarTabIcon tab="processes" /> });
  if (live) choices.push({ id: 'live', label: 'Live', icon: <SidebarTabIcon tab="live" /> });
  const active = choices.some((item) => item.id === selected) ? selected : 'files';
  const scope = JSON.stringify([client.base, [...(spaceIds ?? [])].sort()]);
  const session = JSON.stringify(['browser', scope, sid]);
  return (
    <aside ref={pane} aria-label="Session sidebar" className={cn(
      'session-sidebar flex h-full min-h-0 min-w-0 flex-col bg-panel text-fg',
      under ? 'absolute inset-0 z-30' : 'relative',
    )}>
      <Tabs label="Session sidebar" choices={choices} selected={active} onSelect={id => {
        if (id === 'browser') setOpenedBrowser(true);
        onSelect(id);
      }}
        className="flex min-h-0 flex-1 flex-col space-y-0"
        bar={{ compact: true, className: cn(sessionBarClass(), 'sidebar-header @container relative border-b-0 after:pointer-events-none after:absolute after:inset-x-0 after:bottom-0 after:border-b after:border-edge'), tabClassName: 'picker-height px-(--layout-tab) first:pl-(--layout-edge) gap-(--layout-xs) rhythm-tab', actions: (
          <div className="flex shrink-0 items-center gap-(--layout-icon-gap) edge-end">
            <div className="contents" ref={setActions} />
            <CloseButton aria-label="Close right sidebar" onClick={onClose} />
          </div>
        ) }}
        panelClassName="flex min-h-0 flex-1 flex-col">
        {(openedBrowser || active === 'browser') &&
          <BrowserPanel key={session} session={session} scope={scope} active={active === 'browser'} />}
        {active === 'browser' ? null : active === 'processes' ? processes : active === 'live' ? live : active === 'review' ? <BandActionsContext value={actions}>{review}</BandActionsContext> : (
          <>
            <FileFinder key={sid} client={client} sid={sid} onOpen={onOpen} hasFiles={!!files} />
            {files && <div className="min-h-0 flex-1">{files}</div>}
          </>
        )}
      </Tabs>
    </aside>
  );
}
