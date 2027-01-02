import { useWorkspaceDrag } from './use-workspace-drag';
import { randomUuid } from '@/lib/uuid';
import { change, dock, initial, position, groups, layout, isPanelTool, isPlugin, remove, restore, titles, visible, type Edge, type Group, type Kind, type Tab, type Tree } from '@/lib/workspace';
import { DropdownMenu } from '@/components/DropdownMenu';
import { WorkspaceDivider } from '@/components/WorkspaceDivider';

import { PluginNavigation } from '@/lib/open-settings';
import { BrowserContext } from '@/lib/browser-control';
import { browserSession, useBrowserReviewTarget, workspaceKey } from '@/lib/browser-review';
import { browserScope } from '@/lib/browser-profile';
import { lazy, Suspense, useContext, useLayoutEffect, useRef, useState, type ReactNode, type RefObject } from 'react';
import type { GatewayClient } from '@/lib/gateway';
import { cn } from '@/lib/utils';
import { CloseIcon, MoreIcon, PluginIcon, SettingsIcon, UploadIcon, SideBySideIcon, SidebarTabIcon, StackedIcon } from '@/components/Icons';
import { iconSize } from '@/lib/ui/classes';
import { BrowserPanel } from '@/scenes/BrowserPanel/BrowserPanel';
import { FileFinder } from '@/scenes/FileFinder/FileFinder';
import { PanelLoading } from '@/components/PanelLoading';
import { Button } from '@/components/Button';
import { ConversationSidebar } from '@/components/ConversationSidebar';
import { ConversationTabs } from '@/components/ConversationTabs';

import { usePluginCatalog } from '@/plugins/use-plugin-catalog';
import { PluginInstaller } from '@/components/PluginInstaller';

const PluginPanel = lazy(() => import('@/scenes/PluginPanel/PluginPanel').then(module => ({ default: module.PluginPanel })));

type Props = {
  under?: RefObject<HTMLElement | null>;
  client: Pick<GatewayClient, 'suggestFiles'> & Partial<Pick<GatewayClient, 'base'>>;
  sid: string;
  spaceIds?: readonly string[];
  selected: string;
  onSelect: (id: string) => void;
  onOpen: (path: string) => void;
  onClose: () => void;
  plugins?: GatewayClient;
  files: ReactNode;
  fileGroup?: (id: string) => ReactNode;
  review: ReactNode;
  processes: ReactNode;
  live: ReactNode;
};

export function SessionSidebar({ under, client, sid, spaceIds, selected, onSelect, onOpen, onClose, plugins, files, fileGroup, review, processes, live }: Props) {
  const scope = browserScope(client.base, sid, spaceIds);
  const storage = workspaceKey(scope ?? ['loading', client.base], sid);
  const kinds: Kind[] = ['files'];
  if (review) kinds.push('review');
  kinds.push('browser');
  if (processes) kinds.push('processes');
  if (live) kinds.push('live');
  return (
    <ConversationSidebar label="Session sidebar" under={under}>
      <Workspace key={storage} {...{ fileGroup, plugins, storage, kinds, scope, selected, onSelect, onClose, sid }}
        panels={{ processes, review, live, files: <>
          <FileFinder key={sid} client={client} sid={sid} onOpen={onOpen} hasFiles={!!files} />
          {files && <div className="min-h-0 flex-1">{files}</div>}
        </> }} />
    </ConversationSidebar>
  );
}

type WorkspaceProps = Pick<Props, 'selected' | 'onSelect' | 'onClose' | 'sid' | 'fileGroup' | 'plugins'> & {
  storage: string;
  scope: string | null;
  kinds: Kind[];
  panels: Record<Exclude<keyof typeof titles, 'browser'>, ReactNode>;
};

function Workspace({ fileGroup, plugins, storage, scope, sid, kinds: builtins, selected, onSelect, onClose, panels }: WorkspaceProps) {
  const control = useContext(BrowserContext);
  const catalog = usePluginCatalog(plugins, control?.visible ?? true, onSelect);
  const navigation = useContext(PluginNavigation);
  const kinds = [...builtins];
  for (const [id, item] of catalog.entries) if (!item.disabled) kinds.push(id);
  const catalogReady = catalog.loaded && !catalog.failure;
  const title = (kind: Kind) => isPlugin(kind) ? catalog.entries.get(kind)!.title : titles[kind];
  const icon = (kind: Kind) => isPlugin(kind)
    ? <PluginIcon name={catalog.entries.get(kind)!.icon} className={iconSize.row} />
    : <SidebarTabIcon tab={kind} />;
  const [saved] = useState(() => restore(storage, kinds, selected));
  const [tree, setTree] = useState(saved.tree);
  const [focus, setFocus] = useState(saved.focus);
  const [reviewSlot, setReviewSlot] = useBrowserReviewTarget(storage);
  const available = kinds.join(',');
  const previous = useRef(saved.available);
  const shown = visible(tree, kinds) ?? initial(kinds, 'files');
  const list = groups(shown);
  const hasBrowser = list.some(group => group.tabs.some(tab => tab.kind === 'browser'));
  const setBrowserOpen = control?.setBrowserOpen;
  useLayoutEffect(() => {
    if (!hasBrowser || !setBrowserOpen) return;
    setBrowserOpen(true);
    return () => setBrowserOpen(false);
  }, [hasBrowser, setBrowserOpen]);
  const focused = list.find(group => group.id === focus) ?? list[0];

  useLayoutEffect(() => {
    try { localStorage.setItem(storage, JSON.stringify({ tree, focus, available })); } catch { /* In-memory only. */ }
  }, [storage, tree, focus, available]);

  // Session commands can reveal a panel even if its tab was closed.
  useLayoutEffect(() => {
    let next = tree;
    const requested = kinds.find(kind => kind === selected) ?? 'files';
    if (catalogReady) {
      // Disabled and removed plugins must not reappear after an enable or reinstall.
      for (const group of groups(tree)) {
        for (const tab of group.tabs) {
          if (isPlugin(tab.kind) && !kinds.includes(tab.kind)) {
            next = remove(next, tab.id) ?? initial(builtins.filter(kind => !isPanelTool(kind)), 'files');
          }
        }
      }
      if (selected.startsWith('plugin:') && requested === 'files' && control?.visible !== false) onSelect('files');
    }
    for (const kind of kinds) {
      if (isPanelTool(kind) || previous.current.split(',').includes(kind)) continue;
      if (!groups(next).some(group => group.tabs.some(tab => tab.kind === kind))) {
        const first = groups(next)[0];
        next = change(next, first.id, () => ({ ...first, tabs: [...first.tabs, { id: kind, kind }] }));
      }
    }
    previous.current = available;
    const all = groups(next);
    const review = requested === 'browser' && reviewSlot
      ? all.find(group => group.tabs.some(tab => tab.kind === 'browser' && tab.id === reviewSlot)) : undefined;
    if (reviewSlot) setReviewSlot(null);
    const target = review ?? [all.find(g => g.id === focus), ...all].find(g => g?.tabs.some(t => t.kind === requested));
    if (target) {
      const tab = target.tabs.find(t => t.kind === requested && t.id === (review ? reviewSlot : target.active)) ?? target.tabs.find(t => t.kind === requested)!;
      if (target.active !== tab.id) next = change(next, target.id, () => ({ ...target, active: tab.id }));
      setFocus(target.id);
    } else {
      const first = all[0];
      next = dock(next, { id: requested, kind: requested }, first);
      setFocus(first.id);
    }
    setTree(next);
  }, [selected, available, catalogReady, reviewSlot, setReviewSlot]);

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
      setTree(initial(kinds.filter(kind => !isPanelTool(kind)), 'files'));
      onSelect('files');
      onClose();
      return;
    }
    const remaining = groups(rendered).find(g => g.id === group.id);
    activate(next, remaining?.active ?? groups(rendered)[0].active);
  }

  function place(tab: Tab, group: Group, edge?: Edge, before?: string) {
    activate(dock(tree, tab, group, edge, before), tab.id);
  }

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
  const tools = cells.flatMap(({ node, box }) => 'tabs' in node
    ? node.tabs.filter(tab => isPanelTool(tab.kind)).map(tab => ({ tab, group: node, box })) : []);
  const boxes = cells.flatMap(({ node, box }) => 'tabs' in node ? [box] : []);
  const minWidth = Math.max(...boxes.map(box => 100 / box.w));
  const minHeight = Math.max(...boxes.map(box => 100 / box.h));
  return <div ref={root} className="min-h-0 flex-1 overflow-auto">
    <div className="relative h-full" style={boxes.length === 1 ? undefined : {
      minWidth: 'calc(var(--icon-action) * 14 * ' + minWidth + ')',
      minHeight: 'calc(var(--height-lg) * 4 * ' + minHeight + ')',
    }}>
    {plugins && <PluginInstaller catalog={catalog} />}
    {cells.map(({ node, box }) => {
      if (!('tabs' in node)) return <WorkspaceDivider key={node.id} split={node} box={box}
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
        id: tab.id, label: title(tab.kind), icon: icon(tab.kind),
        trailingAction: { 'aria-label': 'Close ' + title(tab.kind) + ' tab', onClick: () => close(group, tab.id) },
        events: {
          ...handlers(tab),
          onAuxClick(event: React.MouseEvent) {
            if (event.button === 1) close(group, tab.id);
          },
        },
      }));
      return <div key={group.id} data-workspace-group={group.id} style={position(box)}
        className={cn('absolute flex flex-col overflow-hidden', list.length > 1 && active && 'before:absolute before:inset-x-0 before:top-0 before:z-10 before:border-t before:border-accent before:pointer-events-none')}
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
        <ConversationTabs label="Session sidebar" choices={choices} selected={current.id} onSelect={id => activate(tree, id)}
          draggable actions={<>
              <DropdownMenu label="Group actions" icon={<MoreIcon />} align="end" items={[
                ...kinds.map(kind => ({ id: kind, label: title(kind), icon: icon(kind) })),
                ...(plugins ? [{ id: 'install', label: 'Install plugin…', icon: <UploadIcon className={iconSize.row} /> }] : []),
                ...(plugins && navigation ? [{ id: 'manage', label: 'Manage plugins…', icon: <SettingsIcon className={iconSize.row} /> }] : []),
                { id: 'actions', label: '', isSeparator: true },
                { id: 'right', label: 'Split right', icon: <SideBySideIcon className={iconSize.row} /> },
                { id: 'down', label: 'Split down', icon: <StackedIcon className={iconSize.row} /> },
                { id: 'before-close', label: '', isSeparator: true },
                { id: 'close', label: 'Close tab', icon: <CloseIcon className={iconSize.row} /> },
              ]} onSelect={id => {
                if (id === 'install') return catalog.choose();
                if (id === 'manage') return navigation?.manage();
                if (id === 'right') return split('right');
                if (id === 'down') return split('bottom');
                if (id === 'close') return close(group, current.id);
                if (id === 'browser') return split();
                if (id === 'files' && fileGroup) return place({ id: randomUuid(), kind: 'files' }, group);
                const kind = kinds.find(k => k === id);
                if (kind) {
                  if (group.tabs.some(tab => tab.id === id)) activate(tree, id);
                  else place({ id, kind }, group);
                }
              }} />
              {box.y === 0 && box.x + box.w >= 99.999 &&
                <Button variant="close" aria-label="Close right sidebar" onClick={onClose} />}
          </>}>
          {current.kind === 'files' && current.id !== 'files' && fileGroup ? fileGroup(current.id)
            : !isPanelTool(current.kind) && panels[current.kind]}
        </ConversationTabs>
        {moving && preview?.group.id === group.id && <div className="pointer-events-none absolute inset-x-0 bottom-0 top-(--height-lg) z-20">
          <div className={cn('pointer-events-none absolute inset-0 bg-accent/20',
            preview.edge === 'left' && 'right-1/2', preview.edge === 'right' && 'left-1/2',
            preview.edge === 'top' && 'bottom-1/2', preview.edge === 'bottom' && 'top-1/2')} />
        </div>}
      </div>;
    })}
    {tools.map(({ tab, group, box }) => {
      const active = (control?.visible ?? true) && group.active === tab.id;
      return <div key={tab.id} hidden={!active} style={position(box)}
        className={cn('pointer-events-none absolute flex flex-col', !active && 'hidden')}
        onFocusCapture={() => { if (focused !== group) activate(tree, tab.id); }}
        onPointerDownCapture={() => { if (focused !== group) activate(tree, tab.id); }}>
        <div className="h-[var(--height-lg)] shrink-0" />
        <div className={cn('flex min-h-0 flex-1 flex-col overflow-auto', !moving && 'pointer-events-auto')}>
          {isPlugin(tab.kind) ? (
            <Suspense fallback={<PanelLoading label={'Loading ' + title(tab.kind) + '…'} />}>
              {plugins && <PluginPanel active={active} key={catalog.entries.get(tab.kind)!.digest} client={plugins} sid={sid}
                manifest={catalog.entries.get(tab.kind)!} onUninstalled={catalog.remove} />}
            </Suspense>
          )
            : scope === null ? <PanelLoading label="Loading Browser…" /> : (
            <BrowserPanel slot={tab.id} session={browserSession(scope, sid, tab.id)} scope={scope}
              active={active} focused={focused === group} />
          )}
        </div>
      </div>;
    })}
    </div>
  </div>;
}
