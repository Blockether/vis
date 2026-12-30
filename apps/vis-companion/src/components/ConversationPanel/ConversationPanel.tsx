import { useLayoutEffect, useRef, useState, type ComponentProps, type ReactNode, type RefObject } from 'react';
import { EDGE_EASING, EDGE_PARALLAX, EDGE_SETTLE_MS } from '@/lib/edge-back';
import { cn } from '@/lib/utils';
import { clampWidth, useChosenWidth } from '@/lib/chosen-width';
import { ResizeEdge } from '@/components/ResizeEdge/ResizeEdge';
import { LIVE_PANEL_WIDTH, initialPanelWidth } from '@/lib/ui/panel-width';
import { sessionBarClass, workspaceTabClass } from '@/lib/ui/session-bar';
import { Tabs } from '@/components/Tabs/Tabs';

export function ConversationSidebar({ under, label, children, overlay, onEscape }: {
  overlay?: boolean;
  onEscape?: () => void;
  under?: RefObject<HTMLElement | null>;
  label: string;
  children: ReactNode;
}) {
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
  return (
    <aside ref={pane} aria-label={label} onKeyDown={event => {
      if (onEscape && event.key === 'Escape' && !event.defaultPrevented && !event.nativeEvent.isComposing) {
        event.preventDefault();
        event.stopPropagation();
        onEscape();
      }
    }} className={cn(
      'session-sidebar flex h-full min-h-0 min-w-0 flex-col bg-panel text-fg',
      under || overlay ? 'absolute inset-0 z-30' : 'relative',
    )}>
      {children}
    </aside>
  );
}

export function ConversationTabs({ actions, draggable, ...props }: Pick<ComponentProps<typeof Tabs>,
  'label' | 'choices' | 'selected' | 'onSelect' | 'children' | 'ref'> & {
  actions: ReactNode;
  draggable?: boolean;
}) {
  return <Tabs {...props}
    className="flex min-h-0 flex-1 flex-col space-y-0"
    bar={{ compact: true,
      className: cn(sessionBarClass(), 'sidebar-header @container relative border-b-0 after:pointer-events-none after:absolute after:inset-x-0 after:bottom-0 after:border-b after:border-edge'),
      tabClassName: cn(workspaceTabClass, draggable && 'cursor-grab active:cursor-grabbing'),
      actions: <div className="flex shrink-0 items-center gap-(--layout-icon-gap) pl-(--layout-compact) edge-end">{actions}</div>,
    }}
    panelClassName="flex min-h-0 flex-1 flex-col" />;
}

/** Only a width that the person chose is kept. */
const WIDTH_KEY = 'vis.live-panel.chosen-width';

/**
 * The widest panel in a row `rowWidth` wide. A row that has no layout yet (0) sets no limit.
 */
function panelMaxWidth(rowWidth: number): number {
  const { min, max } = LIVE_PANEL_WIDTH;
  return rowWidth > 0 ? Math.max(min, Math.min(max, rowWidth)) : max;
}

/**
 * A panel over the right edge of the transcript. Drag its edge, or use the arrow keys on it,
 * to resize it. It takes no width from its row, so opening it never reflows the transcript.
 * It stays in its row, so it never hides the session list. The chosen width stays.
 */
export function ResizablePanel({ children, panelKey, docked = true, hidden = false, resizeLabel = 'Resize live views' }: {
  children: ReactNode; panelKey?: string; docked?: boolean; hidden?: boolean; resizeLabel?: string;
}) {
  const box = useRef<HTMLDivElement>(null);
  const [rowWidth, setRowWidth] = useState(0);
  useLayoutEffect(() => {
    const row = box.current?.parentElement;
    if (!row || !docked) return;
    const measure = () => setRowWidth(row.clientWidth);
    measure();
    const observer = new ResizeObserver(measure);
    observer.observe(row);
    return () => observer.disconnect();
  }, [docked]);
  const bounds = { ...LIVE_PANEL_WIDTH, max: panelMaxWidth(rowWidth) };
  const [chosen, choose] = useChosenWidth(panelKey ? `${WIDTH_KEY}:${panelKey}` : WIDTH_KEY, bounds);
  const [initial] = useState(() => initialPanelWidth(window.innerWidth));
  const width = Math.min(clampWidth(chosen ?? initial, bounds), rowWidth > 0 ? rowWidth : Infinity);
  return (
    <div ref={box} style={docked ? { width } : undefined} hidden={hidden}
      className={docked ? 'absolute inset-y-0 right-0 z-30 flex min-h-0 border-l border-edge-strong bg-panel shadow-float hidden:hidden' : 'contents hidden:hidden'}>
      {docked && <ResizeEdge label={resizeLabel} side="start" bounds={bounds} width={width} onWidth={choose} />}
      <div className={docked ? 'min-h-0 min-w-0 flex-1' : 'contents'}>{children}</div>
    </div>
  );
}
