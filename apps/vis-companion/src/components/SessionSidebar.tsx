import { useWorkspaceDrag } from './use-workspace-drag';
import { randomUuid } from '../lib/uuid';
import { change, dock, full, initial, position, groups, layout, remove, restore, titles, visible, type Edge, type Group, type Kind, type Tab, type Tree } from '../lib/workspace';
import { DropdownMenu } from './ui/dropdown-menu';
import { WorkspaceDivider } from './WorkspaceDivider';

import { BrowserContext } from '../lib/browser-control';
import { useContext, useLayoutEffect, useRef, useState, type ReactNode, type RefObject } from 'react';
import { EDGE_EASING, EDGE_PARALLAX, EDGE_SETTLE_MS } from '../lib/edge-back';
import type { GatewayClient } from '../lib/gateway';
import { cn } from '../lib/utils';
import { MoreIcon, PlusIcon, SidebarTabIcon } from './icons';
import { BrowserPanel } from './BrowserPanel';
import { FileFinder } from './FileFinder';
import { Button, CloseButton } from './ui/button';
import { sessionBarClass, workspaceTabClass } from './session-bar';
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
  fileGroup?: (id: string) => ReactNode;
  review: ReactNode;
  processes: ReactNode;
  live: ReactNode;
};

export function SessionSidebar({ under, client, sid, spaceIds, selected, onSelect, onOpen, onClose, files, fileGroup, review, processes, live }: Props) {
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
  const scope = JSON.stringify([client.base, [...(spaceIds ?? [])].sort()]);
  const storage = JSON.stringify(['workspace', scope, sid]);
  const kinds: Kind[] = ['files'];
  if (review) kinds.push('review');
  kinds.push('browser');
  if (processes) kinds.push('processes');
  if (live) kinds.push('live');
  return (
    <aside ref={pane} aria-label="Session sidebar" className={cn(
      'session-sidebar flex h-full min-h-0 min-w-0 flex-col bg-panel text-fg',
      under ? 'absolute inset-0 z-30' : 'relative',
    )}>
      <Workspace key={storage} {...{ fileGroup, storage, kinds, scope, selected, onSelect, onClose, sid }}
        panels={{ processes, review, live, files: <>
          <FileFinder key={sid} client={client} sid={sid} onOpen={onOpen} hasFiles={!!files} />
          {files && <div className="min-h-0 flex-1">{files}</div>}
        </> }} />
    </aside>
  );
}

type WorkspaceProps = Pick<Props, 'selected' | 'onSelect' | 'onClose' | 'sid' | 'fileGroup'> & {
  storage: string;
  scope: string;
  kinds: Kind[];
  panels: Record<Exclude<Kind, 'browser'>, ReactNode>;
};

function Workspace({ fileGroup, storage, scope, sid, kinds, selected, onSelect, onClose, panels }: WorkspaceProps) {
  const [saved] = useState(() => restore(storage, kinds, selected));
  const [tree, setTree] = useState(saved.tree);
  const [focus, setFocus] = useState(saved.focus);
  const [zoom, setZoom] = useState(false);
  const [actions, setActions] = useState<HTMLDivElement | null>(null);
  const available = kinds.join(',');
  const previous = useRef(saved.available);
  const shown = visible(tree, kinds) ?? initial(kinds, 'files');
  const list = groups(shown);
  const focused = list.find(group => group.id === focus) ?? list[0];

  useLayoutEffect(() => {
    try { localStorage.setItem(storage, JSON.stringify({ tree, focus, available })); } catch { /* In-memory only. */ }
  }, [storage, tree, focus, available]);

  // Session commands can reveal a panel even if its tab was closed.
  useLayoutEffect(() => {
    let next = tree;
    const requested = kinds.find(kind => kind === selected) ?? 'files';
    for (const kind of kinds) {
      if (kind === 'browser' || previous.current.split(',').includes(kind)) continue;
      if (!groups(next).some(group => group.tabs.some(tab => tab.kind === kind))) {
        const first = groups(next)[0];
        next = change(next, first.id, () => ({ ...first, tabs: [...first.tabs, { id: kind, kind }] }));
      }
    }
    previous.current = available;
    const all = groups(next);
    const target = [all.find(g => g.id === focus), ...all].find(g => g?.tabs.some(t => t.kind === requested));
    if (target) {
      const tab = target.tabs.find(t => t.kind === requested && t.id === target.active) ?? target.tabs.find(t => t.kind === requested)!;
      if (target.active !== tab.id) next = change(next, target.id, () => ({ ...target, active: tab.id }));
      setFocus(target.id);
    } else {
      const first = all[0];
      next = dock(next, { id: requested, kind: requested }, first);
      setFocus(first.id);
    }
    setTree(next);
  }, [selected, available]);

  function activate(next: Tree, id: string) {
    const rendered = visible(next, kinds);
    if (!rendered) return onClose();
    const all = groups(rendered);
    const group = all.find(g => g.tabs.some(t => t.id === id)) ?? all[0];
    const tab = group.tabs.find(t => t.id === id) ?? group.tabs.find(t => t.id === group.active) ?? group.tabs[0];
    setTree(group.active === tab.id ? next : change(next, group.id, node => ({ ...node, active: tab.id })));
    setFocus(group.id);
    onSelect(tab.kind);
  }

  function close(group: Group, id: string) {
    const next = remove(tree, id);
    const rendered = next && visible(next, kinds);
    if (!next || !rendered) {
      // Closing the sidebar can unmount us before the persistence effect runs.
      try { localStorage.removeItem(storage); } catch { /* In-memory only. */ }
      setTree(initial(kinds.filter(kind => kind !== 'browser'), 'files'));
      onSelect('files');
      onClose();
      return;
    }
    const remaining = groups(rendered).find(g => g.id === group.id);
    if (!remaining) setZoom(false);
    activate(next, remaining?.active ?? groups(rendered)[0].active);
  }

  function place(tab: Tab, group: Group, edge?: Edge, before?: string) {
    setZoom(false);
    activate(dock(tree, tab, group, edge, before), tab.id);
  }

  const control = useContext(BrowserContext);
  useLayoutEffect(() => {
    if (!control?.enabled) return;
    return control.tabs.bind({
      open: slot => place({ id: slot, kind: 'browser' }, focused),
      focus: slot => activate(tree, slot),
      close: slot => {
        const owner = list.find(group => group.tabs.some(tab => tab.id === slot && tab.kind === 'browser'));
        if (!owner) throw new Error('Browser tab closed.');
        if (owner !== focused || owner.active !== slot) {
          const next = remove(tree, slot);
          if (next) {
            setTree(next);
            return;
          }
        }
        close(owner, slot);
        if (!control.visible) onClose();
      },
    });
  });

  const root = useRef<HTMLDivElement>(null);
  useLayoutEffect(() => {
    const pane = Array.from(root.current?.querySelectorAll<HTMLElement>('[data-workspace-group]') ?? [])
      .find(node => node.dataset.workspaceGroup === focused.id);
    const strip = pane?.querySelector<HTMLElement>('[role=tablist]');
    const selectedTab = strip?.querySelector<HTMLElement>('[aria-selected=true]');
    if (!strip || !selectedTab) return;
    const rect = selectedTab.getBoundingClientRect();
    const bounds = strip.getBoundingClientRect();
    const end = selectedTab.nextElementSibling?.getBoundingClientRect().right ?? rect.right;
    if (rect.left < bounds.left) strip.scrollLeft += rect.left - bounds.left;
    else if (end > bounds.right) strip.scrollLeft += end - bounds.right;
  }, [focused.id, focused.active]);

  const { moving, preview, handlers } = useWorkspaceDrag(list, place);

  const cells = layout(shown);
  const browsers = cells.flatMap(({ node, box }) => 'tabs' in node
    ? node.tabs.filter(tab => tab.kind === 'browser').map(tab => ({ tab, group: node, box })) : []);
  const boxes = cells.flatMap(({ node, box }) => 'tabs' in node ? [box] : []);
  const minWidth = Math.max(...boxes.map(box => 100 / box.w));
  const minHeight = Math.max(...boxes.map(box => 100 / box.h));
  return <div ref={root} className="min-h-0 flex-1 overflow-auto">
    <div className="relative h-full" style={zoom || boxes.length === 1 ? undefined : {
      minWidth: 'calc(var(--vis-icon-action) * 14 * ' + minWidth + ')',
      minHeight: 'calc(var(--vis-header-height) * 4 * ' + minHeight + ')',
    }}>
    {cells.map(({ node, box }) => {
      if (!('tabs' in node)) return zoom ? null : <WorkspaceDivider key={node.id} split={node} box={box}
        resize={ratio => setTree(change(tree, node.id, () => ({ ...node, ratio: Math.max(0.1, Math.min(0.9, ratio)) })))} />;
      const group = node;
      const current = group.tabs.find(tab => tab.id === group.active) ?? group.tabs[0];
      const active = focused === group;
      function split(edge?: Edge) {
        if (edge && current.kind === 'files' && fileGroup) {
          return place({ id: randomUuid(), kind: 'files' }, group, edge);
        }
        const id = randomUuid();
        place({ id, kind: 'browser' }, group, edge);
      }
      const choices = group.tabs.map(tab => ({
        id: tab.id, label: titles[tab.kind], icon: <SidebarTabIcon tab={tab.kind} />,
        after: <span className={cn('flex shrink-0 items-center pr-(--layout-compact)', tab === current && 'bg-accent text-accent-foreground')}>
          <CloseButton aria-label={'Close ' + titles[tab.kind] + ' tab'} onClick={() => close(group, tab.id)} />
        </span>,
        events: {
          ...handlers(tab),
          onAuxClick(event: React.MouseEvent) {
            if (event.button === 1) close(group, tab.id);
          },
        },
      }));
      return <div key={group.id} data-workspace-group={group.id} style={position(zoom ? full : box)} hidden={zoom && !active}
        className={cn('absolute flex flex-col overflow-hidden hidden:hidden', list.length > 1 && active && 'before:absolute before:inset-x-0 before:top-0 before:z-10 before:border-t before:border-accent before:pointer-events-none')}
        onFocusCapture={() => { if (!active) activate(tree, current.id); }}
        onPointerDownCapture={() => { if (!active) activate(tree, current.id); }}
        onKeyDown={event => {
          if (event.key === 'Delete' && (event.target as Element).getAttribute('role') === 'tab') {
            event.preventDefault();
            close(group, current.id);
          }
          if ((event.ctrlKey || event.metaKey) && event.key === '\\') {
            event.preventDefault();
            split('right');
          }
        }}>
        <Tabs label="Session sidebar" choices={choices} selected={current.id} onSelect={id => activate(tree, id)}
          className="flex min-h-0 flex-1 flex-col space-y-0"
          bar={{ compact: true, className: cn(sessionBarClass(), 'sidebar-header @container relative border-b-0 after:pointer-events-none after:absolute after:inset-x-0 after:bottom-0 after:border-b after:border-edge'),
            tabClassName: workspaceTabClass,
            actions: <div className="flex shrink-0 items-center gap-(--layout-icon-gap) pl-(--layout-compact) edge-end">
              {current.kind === 'review' && <div className="contents" ref={setActions} />}
              <Button nativeClick size="icon" variant="ghost" aria-label="New browser" title="New browser"
                onKeyDown={event => {
                  if (event.repeat && event.key === 'Enter') event.preventDefault();
                }}
                onClick={event => { if (event.detail <= 1) split(); }}>
                <PlusIcon />
              </Button>
              <DropdownMenu label="Group actions" icon={<MoreIcon />} align="end" items={[
                ...kinds.map(kind => ({ id: kind, label: kind === 'browser' ? 'New browser' : kind === 'files' && fileGroup ? 'New files view' : titles[kind], icon: <SidebarTabIcon tab={kind} /> })),
                { id: 'right', label: 'Split right' },
                { id: 'down', label: 'Split down' },
                { id: 'zoom', label: zoom ? 'Restore groups' : 'Maximize group', disabled: list.length === 1 },
                { id: 'close', label: 'Close tab' },
              ]} onSelect={id => {
                if (id === 'right') return split('right');
                if (id === 'down') return split('bottom');
                if (id === 'zoom') { setFocus(group.id); return setZoom(!zoom); }
                if (id === 'close') return close(group, current.id);
                if (id === 'browser') return split();
                if (id === 'files' && fileGroup) return place({ id: randomUuid(), kind: 'files' }, group);
                const kind = kinds.find(k => k === id);
                if (kind) {
                  if (group.tabs.some(tab => tab.id === id)) activate(tree, id);
                  else place({ id, kind }, group);
                }
              }} />
              {((zoom && active) || (!zoom && box.y === 0 && box.x + box.w >= 99.999)) &&
                <CloseButton aria-label="Close right sidebar" onClick={onClose} />}
            </div> }}
          panelClassName="flex min-h-0 flex-1 flex-col">
          {current.kind === 'review' ? <BandActionsContext value={actions}>{panels.review}</BandActionsContext>
            : current.kind === 'files' && current.id !== 'files' && fileGroup ? fileGroup(current.id)
            : current.kind !== 'browser' && panels[current.kind]}
        </Tabs>
        {moving && preview?.group.id === group.id && <div className="pointer-events-none absolute inset-x-0 bottom-0 top-(--vis-header-height) z-20">
          <div className={cn('pointer-events-none absolute inset-0 bg-accent/20',
            preview.edge === 'left' && 'right-1/2', preview.edge === 'right' && 'left-1/2',
            preview.edge === 'top' && 'bottom-1/2', preview.edge === 'bottom' && 'top-1/2')} />
        </div>}
      </div>;
    })}
    {browsers.map(({ tab, group, box }) => {
      const active = (control?.visible ?? true) && group.active === tab.id && (!zoom || focused === group);
      return <div key={tab.id} style={position(zoom ? full : box)}
        className={cn('pointer-events-none absolute flex flex-col', !active && 'hidden')}
        onFocusCapture={() => { if (focused !== group) activate(tree, tab.id); }}
        onPointerDownCapture={() => { if (focused !== group) activate(tree, tab.id); }}>
        <div className="h-[var(--vis-session-header-height,var(--vis-header-height))] shrink-0" />
        <div className={cn('flex min-h-0 flex-1 flex-col overflow-auto', !moving && 'pointer-events-auto')}>
          <BrowserPanel slot={tab.id} session={JSON.stringify(['browser', scope, sid, tab.id])} scope={scope}
            active={active} focused={focused === group} />
        </div>
      </div>;
    })}
    </div>
  </div>;
}
