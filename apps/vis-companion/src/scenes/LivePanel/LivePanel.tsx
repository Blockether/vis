/**
 * Live views outside the transcript: the side panel of a session. A panel view belongs
 * to an extension and stays while the session is open.
 */

import { TabList } from '@/components/Tabs/Tabs';
import { useState } from 'react';
import { Button } from '@/components/Button/Button';
import { CollapsibleTrigger, CollapsibleContent } from '@/components/Collapsible/Collapsible';
import { Toggle } from '@/components/Toggle/Toggle';
import { LiveView } from '@/scenes/LiveView/LiveView';
import { ToneMark } from '@/components/ToneMark/ToneMark';
import { runSummary, runTone } from './run-summary';
import type { GatewayClient } from '@/lib/gateway';
import type { LiveView as LiveViewModel } from '@/lib/live-view';
import { liveViewOwner } from '@/lib/ui/panel-width';

/** Views as fold rows. A folded view shows only its title and state. */
export function LiveViewList({
  views,
  client,
  sid,
}: {
  views: LiveViewModel[];
  client: GatewayClient;
  /** The session of the views. */
  sid: string;
}) {
  const [folded, setFolded] = useState<ReadonlySet<string>>(() => new Set());
  const toggle = (id: string) =>
    setFolded((held) => {
      const next = new Set(held);
      if (next.has(id)) next.delete(id);
      else next.add(id);
      return next;
    });
  return (
    <ul className="min-w-0">
      {views.map((view) => {
        const isOpen = !folded.has(view.id);
        const summary = isOpen ? '' : runSummary(view.nodes);
        return (
          <li key={view.id} className="min-w-0 border-b border-edge px-(--layout-md)" data-live-view={view.id}>
            <span className="flex min-w-0 items-center gap-(--layout-gap)">
              <ToneMark tone={runTone(view.nodes)} />
              <CollapsibleTrigger
                className="min-w-0 flex-1"
                open={isOpen}
                variant="branch"
                inlineChevron
                aria-label={view.title}
                tally={
                  summary ? (
                    <span className="min-w-0 truncate face-app type-caption text-dialog-hint">{summary}</span>
                  ) : undefined
                }
                onClick={() => toggle(view.id)}
              >
                <span className="min-w-0 truncate type-copy emphasis-heading text-white">{view.title}</span>
              </CollapsibleTrigger>
            </span>
            <div className="-mx-(--layout-md) min-w-0">
              <CollapsibleContent open={isOpen} className="pb-(--layout-sm)">
                <LiveView views={[view]} client={client} sid={sid} inPanel />
              </CollapsibleContent>
            </div>
          </li>
        );
      })}
    </ul>
  );
}

/**
 * The panel of live views. With views from two or more extensions, one tab for each
 * extension chooses the views it shows.
 */
export function LivePanel({
  views,
  client,
  sid,
  onClose,
  initialViewId,
}: {
  views: LiveViewModel[];
  client: GatewayClient;
  sid: string;
  onClose: () => void;
  initialViewId?: string;
}) {
  const owners = [...new Set(views.map(liveViewOwner))];
  const [tab, setTab] = useState<string | null>(() => {
    const initial = views.find((view) => view.id === initialViewId);
    return initial ? liveViewOwner(initial) : null;
  });
  const current = tab !== null && owners.includes(tab) ? tab : (owners[0] ?? '');
  const shown = owners.length > 1 ? views.filter((view) => liveViewOwner(view) === current) : views;
  return (
    <aside aria-label="Live views" className="flex h-full min-h-0 min-w-0 flex-col bg-panel">
      <div className="flex session-row-height shrink-0 items-center gap-(--layout-gap) border-b border-edge-strong edge-start edge-end">
        {owners.length > 1 ? (
          <TabList
            aria-label="Extensions"
            className="flex min-w-0 flex-1 items-center gap-(--layout-xs) overflow-x-auto"
            onActivate={(index) => setTab(owners[index])}
          >
            {owners.map((owner) => {
              const isSelected = owner === current;
              return (
                <Toggle
                  key={owner}
                  role="tab"
                  pressed={isSelected}
                  aria-pressed={undefined}
                  aria-selected={isSelected}
                  tabIndex={isSelected ? 0 : -1}
                  onClick={() => setTab(owner)}
                >
                  {owner}
                </Toggle>
              );
            })}
          </TabList>
        ) : (
          <h2 className="min-w-0 flex-1 truncate face-app type-copy emphasis-heading text-white">
            {current}
          </h2>
        )}
        <Button variant="close" aria-label="Close live views" onClick={onClose} />
      </div>
      <div className="sidebar-scroll min-h-0 flex-1" role={owners.length > 1 ? 'tabpanel' : undefined}>
        <LiveViewList views={shown} client={client} sid={sid} />
      </div>
    </aside>
  );
}
