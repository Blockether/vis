import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import { clampWidth, useChosenWidth } from '@/lib/chosen-width';
import { ResizeEdge } from '@/components/ResizeEdge/ResizeEdge';
import { LIVE_PANEL_WIDTH, initialPanelWidth } from '@/lib/ui/panel-width';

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
