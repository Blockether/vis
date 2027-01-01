import { useLayoutEffect, useRef, useState, type ReactNode } from 'react';
import type { PageLayout } from '@/lib/browser-proxy';
import { fitViewport, type BrowserViewport } from '@/lib/browser-viewport';
import { DeviceToolbar } from '@/components/DeviceToolbar/DeviceToolbar';

export type Viewport = BrowserViewport | 'width' | null;
type Size = { width: number; height: number };
type Fit = Size & { scale: number };

function layout(device: Viewport, available: Size, percent: number | null): Fit {
  if (!available.width || !available.height) return { ...available, scale: 1 };
  if (!device || device === 'width') {
    const fit = device === 'width' ? Math.min(1, available.width / 1280) : 1;
    if (percent === null) return { ...available, scale: fit };
    const scale = percent / 100;
    return { width: Math.round(available.width / fit) * scale, height: Math.round(available.height / fit) * scale, scale };
  }
  if (percent === null) return fitViewport(available.width, available.height, device);
  return { width: device.width * percent / 100, height: device.height * percent / 100, scale: percent / 100 };
}

type Props = {
  enabled: boolean;
  device: Viewport;
  choose: (next: Viewport) => void;
  native: boolean;
  onLayout: (layout: PageLayout) => void;
  zoom: number;
  children: (size: Fit | null) => ReactNode;
};

// Native child views scroll internally. CSS cannot clip them outside the panel.
export function PageSurface({ enabled, device, choose, native, onLayout, zoom, children }: Props) {
  const box = useRef<HTMLDivElement>(null);
  const [available, setAvailable] = useState({ width: 0, height: 0 });
  const [percent, setPercent] = useState<number | null>(null);
  const selected = enabled ? device : null;
  const fixed = selected && selected !== 'width' ? selected : null;
  useLayoutEffect(() => {
    if ((!enabled && native) || typeof ResizeObserver === 'undefined') return;
    const node = box.current!;
    const size = () => {
      const { clientWidth: width, clientHeight: height } = node;
      if (!width || !height) return;
      if (enabled) setAvailable({ width, height });
      if (!native) {
        const mobile = fixed && fixed.id !== 'responsive'
          ? fixed.agent !== 'desktop' : selected !== 'width' && (fixed?.width ?? width) / zoom < 992;
        onLayout(mobile ? 'mobile' : 'desktop');
      }
    };
    const observer = new ResizeObserver(size);
    observer.observe(node);
    size();
    return () => observer.disconnect();
  }, [enabled, native, fixed, selected, zoom, onLayout]);

  const fit = layout(selected, available, enabled ? percent : null);
  const sized = enabled && (selected !== null || percent !== null) && fit.width > 0;
  const fitPercent = layout(selected, available, null).scale * 100;
  const width = Math.round(fit.width / fit.scale);
  const height = Math.round(fit.height / fit.scale);
  return (
    <>
      {enabled && <DeviceToolbar width={width} height={height} selected={selected} choose={choose}
        native={native} fitPercent={fitPercent} percent={percent} setPercent={setPercent} />}
      <div ref={box} data-page-scroll className="flex min-h-0 min-w-0 flex-1 overflow-auto bg-panel-2">
        <div className={`relative m-auto flex h-full w-full shrink-0 overflow-hidden bg-panel ${native ? 'max-h-full max-w-full' : ''}`}
          style={sized ? { width: fit.width, height: fit.height } : undefined}>
          {children(sized ? fit : null)}
        </div>
      </div>
    </>
  );
}
